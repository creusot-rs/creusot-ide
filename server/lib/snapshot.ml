let cache_dir = Filename.concat "target" ".creusot-lsp"
let dir = Filename.concat cache_dir "snapshots"

let path hash = Filename.concat dir (hash ^ ".json")

let hash_text text = Digest.BLAKE256.(to_hex (string text))

let rec mkdir_parents dir =
  if not (Sys.file_exists dir) then (
    mkdir_parents (Filename.dirname dir);
    try Sys.mkdir dir 0o755 with Sys_error _ when Sys.file_exists dir -> ())

(* Patches: replace lines [start, start + length) of the disk text with [lines].
   Lines are split on '\n' as in {!Span_map}, so that patches round-trip exactly. *)

let patch ~snapshot ~disk =
  let s = Array.of_list (String.split_on_char '\n' snapshot) in
  Span_map.hunks (Span_map.diff ~old_text:snapshot ~new_text:disk)
  |> List.map (fun (s_start, s_len, d_start, d_len) ->
    (d_start, d_len, Array.to_list (Array.sub s s_start s_len)))

let apply ~disk patch =
  let d = Array.of_list (String.split_on_char '\n' disk) in
  let out = ref [] and pos = ref 0 in
  let copy_until i = while !pos < i do out := d.(!pos) :: !out; incr pos done in
  patch |> List.iter (fun (start, length, lines) ->
    copy_until start;
    out := List.rev_append lines !out;
    pos := start + length);
  copy_until (Array.length d);
  String.concat "\n" (List.rev !out)

type record = { base : string; patch : (int * int * string list) list }

let record_to_json r =
  `Assoc [
    "base", `String r.base;
    "patch", `List (List.map (fun (start, length, lines) ->
      `Assoc ["start", `Int start; "length", `Int length;
              "lines", `List (List.map (fun l -> `String l) lines)]) r.patch)]

let record_of_json json =
  let open Yojson.Safe.Util in
  { base = json |> member "base" |> to_string;
    patch = json |> member "patch" |> to_list |> List.map (fun h ->
      (h |> member "start" |> to_int, h |> member "length" |> to_int,
       h |> member "lines" |> to_list |> List.map to_string)) }

let write hash record =
  mkdir_parents dir;
  (* Write then rename, so that a concurrent reader never sees a partial file. *)
  let file = path hash in
  let tmp = Printf.sprintf "%s.%d.tmp" file (Unix.getpid ()) in
  Out_channel.with_open_bin tmp (fun oc -> Yojson.Safe.to_channel oc (record_to_json record));
  Sys.rename tmp file

let read_file file = In_channel.with_open_bin file In_channel.input_all

let save ~rust_file ~coma_file =
  try
    if (Unix.stat rust_file).st_mtime > (Unix.stat coma_file).st_mtime then ""
    else
      (* Nothing to store: the snapshot is the file on disk. *)
      hash_text (read_file rust_file)
  with
  | Unix.Unix_error (Unix.ENOENT, _, _) -> Log.debug "snapshot: %s not found" rust_file; ""
  | e -> Log.error "snapshot %s: %s" rust_file (Printexc.to_string e); ""

let loaded : (string, string) Hashtbl.t = Hashtbl.create 16

let load ~rust_file hash =
  if hash = "" then None
  else match Hashtbl.find_opt loaded hash with
    | Some text -> Some text
    | None ->
      try
        let record =
          if Sys.file_exists (path hash) then record_of_json (Yojson.Safe.from_file (path hash))
          else { base = hash; patch = [] } in
        let disk = read_file rust_file in
        if hash_text disk <> record.base then (
          Log.debug "snapshot %s of %s: the file changed" hash rust_file; None)
        else
          let text = apply ~disk record.patch in
          if hash_text text <> hash then (Log.error "snapshot %s of %s: bad patch" hash rust_file; None)
          else (Hashtbl.replace loaded hash text; Some text)
      with e -> Log.debug "snapshot %s of %s: %s" hash rust_file (Printexc.to_string e); None

let rebase ~rust_file ~disk_text hashes =
  let base = hash_text disk_text in
  List.sort_uniq String.compare hashes |> List.iter (fun hash ->
    match load ~rust_file hash with
    | None -> ()
    | Some snapshot ->
      try
        if base = hash then (if Sys.file_exists (path hash) then Sys.remove (path hash))
        else write hash { base; patch = patch ~snapshot ~disk:disk_text }
      with e -> Log.error "snapshot %s of %s: %s" hash rust_file (Printexc.to_string e))
