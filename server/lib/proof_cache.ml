open Lwt.Syntax

let info_path ~proof_file =
  let prefix = Sys.getcwd () ^ "/" in
  if String.starts_with ~prefix proof_file then
    Filename.concat Snapshot.cache_dir (Util.drop_prefix ~prefix proof_file)
  else
    failwith (Printf.sprintf "Expected the proof file %s to be in the current working directory %s" proof_file prefix)

let cached ~proof_file =
  match Proof_info.of_file (info_path ~proof_file) with
  | info when Proof_info.up_to_date info -> Some info
  | _ -> None
  | exception Sys_error _ -> None
  | exception e -> Log.debug "cached proof info for %s: %s" proof_file (Printexc.to_string e); None

(* Run this executable with [args], stdout captured, stderr passed through to our log. *)
let exec_self args =
  let self = Sys.executable_name in
  Lwt_process.with_process_in ~stdin:`Dev_null (self, Array.of_list (self :: args)) (fun p ->
    let* output = Lwt_io.read p#stdout in
    let+ status = p#status in
    (status, output))

let get ~proof_file =
  Lwt.catch (fun () ->
    match cached ~proof_file with
    | Some info -> Lwt.return_some info
    | None ->
      Log.debug "computing proof info for %s" proof_file;
      let+ status, output = exec_self ["why3"; proof_file] in
      match status with
      | Unix.WEXITED 0 -> Some (Proof_info.of_file (info_path ~proof_file))
      | Unix.WEXITED _ -> failwith output
      | _ -> failwith "interrupted")
    (fun e -> Log.error "proof info for %s: %s" proof_file (Printexc.to_string e); Lwt.return_none)

let rec mkdir_parents dir =
  if not (Sys.file_exists dir) then (
    mkdir_parents (Filename.dirname dir);
    try Sys.mkdir dir 0o755 with Sys_error _ when Sys.file_exists dir -> ())

(* Write then rename: another process may read the file concurrently. *)
let write_info output info =
  mkdir_parents (Filename.dirname output);
  let tmp = Printf.sprintf "%s.%d.tmp" output (Unix.getpid ()) in
  Proof_info.to_file tmp info;
  Sys.rename tmp output

let store (info : Proof_info.t) =
  try write_info (info_path ~proof_file:info.proof_file) info
  with e -> Log.error "store proof info for %s: %s" info.coma_file (Printexc.to_string e)

let show_task goal =
  Lwt.catch (fun () -> Lwt.map snd (exec_self ["showtask"; goal]))
    (fun e -> Lwt.return (Printexc.to_string e))

let main_why3 proof_file =
  let coma_file = Proof_files.coma_of_proof_file proof_file in
  if Sys.file_exists coma_file then (
    let info = Proof_info.compute (Why3_env.get_env ()) ~proof_file ~coma_file in
    write_info (info_path ~proof_file) info)

let main_show_task req =
  let output = match Proof_path.decode_subgoal req with
    | exception Failure _ -> "Invalid goal (please report to https://github.com/creusot-rs/creusot-ide/issues)\n" ^ req
    | goal ->
      match Why3_env.get_goal (Why3_env.get_env ()) goal with
      | None -> "No goal found (perhaps the proofs are out of date)"
      | Some goal -> goal
  in
  print_endline output
