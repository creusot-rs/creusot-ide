open Log

(* Coma files generated from each Rust file *)
let coma_files_of_rust : (string, (string, unit) Hashtbl.t) Hashtbl.t = Hashtbl.create 10
let rust_of_coma : (string, string) Hashtbl.t = Hashtbl.create 10

type stamp = float option * float option

type entry = { stamp : stamp; info : Proof_info.t option }

(* Latest proof info of each coma file *)
let entries : (string, entry) Hashtbl.t = Hashtbl.create 10

let add_dep ~coma_file ~rust_file =
  let coma_files = match Hashtbl.find_opt coma_files_of_rust rust_file with
    | Some files -> files
    | None -> let files = Hashtbl.create 10 in Hashtbl.replace coma_files_of_rust rust_file files; files in
  Hashtbl.replace coma_files coma_file ();
  (match Hashtbl.find_opt rust_of_coma coma_file with
   | Some old when old <> rust_file ->
     Option.iter (fun files -> Hashtbl.remove files coma_file) (Hashtbl.find_opt coma_files_of_rust old)
   | _ -> ());
  Hashtbl.replace rust_of_coma coma_file rust_file

let add_coma coma_file =
  try
    let rust_file, _ = Proof_files.rust_source_of_coma coma_file in
    add_dep ~coma_file ~rust_file
  with e -> log Error "Bad match %s: %s" coma_file (Printexc.to_string e)

let rust_file_of_coma = Hashtbl.find_opt rust_of_coma

let forget coma_file =
  Hashtbl.remove entries coma_file;
  Hashtbl.remove rust_of_coma coma_file

let coma_files ~rust_file =
  match Hashtbl.find_opt coma_files_of_rust rust_file with
  | None -> []
  | Some coma_files ->
    let gone, present = Hashtbl.fold (fun coma_file () (gone, present) ->
      if Sys.file_exists coma_file then (gone, coma_file :: present)
      else (coma_file :: gone, present)) coma_files ([], []) in
    List.iter (fun coma_file -> Hashtbl.remove coma_files coma_file; forget coma_file) gone;
    List.sort String.compare present

let mtime file = try Some (Unix.stat file).st_mtime with Unix.Unix_error _ -> None

let stamp ~coma_file =
  (mtime coma_file, mtime (Proof_files.proof_file_of_coma coma_file))

let is_stale ~coma_file =
  match Hashtbl.find_opt entries coma_file with
  | None -> true
  | Some entry -> entry.stamp <> stamp ~coma_file

let set_info ~coma_file stamp info =
  let old = Option.bind (Hashtbl.find_opt entries coma_file) (fun e -> e.info) in
  Hashtbl.replace entries coma_file { stamp; info };
  Option.iter (fun (info : Proof_info.t) -> add_dep ~coma_file ~rust_file:info.rust_file) info;
  old <> info

let infos ~rust_file =
  coma_files ~rust_file |> List.filter_map (fun coma_file ->
    match Hashtbl.find_opt entries coma_file with
    | Some { info = Some info; _ } when info.Proof_info.rust_file = rust_file -> Some info
    | Some { info = Some info; _ } -> log Debug "Outdated dependency %s for %s" info.coma_file rust_file; None
    | _ -> None)

let update_infos ~rust_file f =
  coma_files ~rust_file |> List.iter (fun coma_file ->
    match Hashtbl.find_opt entries coma_file with
    | Some ({ info = Some info; _ } as entry) when info.Proof_info.rust_file = rust_file ->
      Hashtbl.replace entries coma_file { entry with info = Some (f info) }
    | _ -> ())

let info ~coma_file = Option.bind (Hashtbl.find_opt entries coma_file) (fun e -> e.info)
