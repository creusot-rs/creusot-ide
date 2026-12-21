let cache_dir = Filename.concat "target" ".creusot-lsp"
let dir = Filename.concat cache_dir "snapshots"

let path hash = Filename.concat dir (hash ^ ".rs")

let rec mkdir_parents dir =
  if not (Sys.file_exists dir) then (
    mkdir_parents (Filename.dirname dir);
    try Sys.mkdir dir 0o755 with Sys_error _ when Sys.file_exists dir -> ())

let save_text text =
  let hash = Digest.BLAKE256.(to_hex (string text)) in
  let file = path hash in
  if not (Sys.file_exists file) then (
    mkdir_parents dir;
    (* Write then rename, so that a concurrent reader never sees a partial file. *)
    let tmp = Printf.sprintf "%s.%d.tmp" file (Unix.getpid ()) in
    Out_channel.with_open_bin tmp (fun oc -> Out_channel.output_string oc text);
    Sys.rename tmp file);
  hash

let save ~rust_file ~coma_file =
  try
    if (Unix.stat rust_file).st_mtime > (Unix.stat coma_file).st_mtime then ""
    else
      save_text (In_channel.with_open_bin rust_file In_channel.input_all)
  with
  | Unix.Unix_error (Unix.ENOENT, _, _) -> Log.debug "snapshot: %s not found" rust_file; ""
  | e -> Log.error "snapshot %s: %s" rust_file (Printexc.to_string e); ""

let loaded : (string, string) Hashtbl.t = Hashtbl.create 16

let load hash =
  if hash = "" then None
  else match Hashtbl.find_opt loaded hash with
    | Some text -> Some text
    | None ->
      match In_channel.with_open_bin (path hash) In_channel.input_all with
      | text -> Hashtbl.replace loaded hash text; Some text
      | exception Sys_error _ -> None
