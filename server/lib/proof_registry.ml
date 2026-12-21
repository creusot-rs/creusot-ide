open Log

(* Coma files generated from each Rust file *)
let coma_files_of_rust : (string, (string, unit) Hashtbl.t) Hashtbl.t = Hashtbl.create 10

(* Proof info of each coma file *)
let infos : (string, Proof_info.t) Hashtbl.t = Hashtbl.create 10

let add_dep ~coma_file ~rust_file =
  let coma_files = match Hashtbl.find_opt coma_files_of_rust rust_file with
    | Some files -> files
    | None -> let files = Hashtbl.create 10 in Hashtbl.replace coma_files_of_rust rust_file files; files in
  Hashtbl.replace coma_files coma_file ()

let add_coma coma_file =
  try
    let rust_file, _ = Proof_files.rust_source_of_coma coma_file in
    add_dep ~coma_file ~rust_file
  with e -> log Error "Bad match %s: %s" coma_file (Printexc.to_string e)

let register ~coma_file = function
  | Some (info : Proof_info.t) ->
    Hashtbl.replace infos coma_file info;
    add_dep ~coma_file ~rust_file:info.rust_file
  | None -> Hashtbl.remove infos coma_file

let refresh ~get_proof_info ~rust_file =
  match Hashtbl.find_opt coma_files_of_rust rust_file with
  | None -> ()
  | Some coma_files ->
    let gone = ref [] in
    coma_files |> Hashtbl.iter (fun coma_file () ->
      if Sys.file_exists coma_file then
        register ~coma_file (get_proof_info ~proof_file:(Proof_files.proof_file_of_coma coma_file))
      else
        gone := coma_file :: !gone);
    List.iter (Hashtbl.remove coma_files) !gone

let concat_map ~rust_file f =
  match Hashtbl.find_opt coma_files_of_rust rust_file with
  | None -> log Debug "No proofs found for %s" rust_file; []
  | Some coma_files ->
    let result = ref [] in
    coma_files |> Hashtbl.iter (fun coma_file () ->
      match Hashtbl.find_opt infos coma_file with
      | Some info when info.Proof_info.rust_file = rust_file -> result := f info :: !result
      | Some info -> log Debug "Outdated dependency %s for %s" info.coma_file rust_file
      | None -> ());
    List.concat (List.rev !result)

let get_diagnostics ~rust_file = concat_map ~rust_file Proof_info.diagnostics
let get_lenses ~rust_file = concat_map ~rust_file Proof_info.code_lenses
let get_test_items ~rust_file = concat_map ~rust_file (fun info -> [Proof_info.test_item info])
