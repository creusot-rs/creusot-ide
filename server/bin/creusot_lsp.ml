open Creusot_lsp

type command
  = Server of { jobs : int }
  | Why3 of string
  | ShowTask of string

let default_jobs = 2

let usage = "creusot-lsp [--debug] [--jobs N]\n\
  Language server for Creusot, speaking LSP on stdin/stdout.\n\
  (Internal: creusot-lsp why3 PROOF_FILE | creusot-lsp showtask GOAL)\n"

let parse_args () =
  match Array.to_list Sys.argv with
  | _ :: "why3" :: file :: _ -> Why3 file
  | _ :: "showtask" :: goal :: _ -> ShowTask goal
  | _ ->
    let jobs = ref default_jobs in
    let spec = [
      "--debug", Arg.Unit Log.set_debug, " Enable debug logs";
      "--jobs", Arg.Set_int jobs, Printf.sprintf "N Run at most N Why3 processes at a time (default: %d)" default_jobs;
      "-j", Arg.Set_int jobs, "N Same as --jobs";
      (* Passed by some clients (vscode-languageclient with the stdio transport) *)
      "--stdio", Arg.Unit ignore, " Use stdin/stdout (the default)";
    ] in
    Arg.parse (Arg.align spec) (fun arg -> raise (Arg.Bad ("unexpected argument " ^ arg))) usage;
    Server { jobs = max 1 !jobs }

let run_server ~jobs =
  Printexc.record_backtrace true;
  try Lwt_main.run (Server.run ~jobs)
  with e ->
    Printf.eprintf "error: %s\n%!" (Printexc.to_string e);
    exit 1

let () =
  (* Same lookup as cargo-creusot (Rust `directories` crate, ProjectDirs "creusot"/"creusot"):
     $CREUSOT_DATA_HOME, else $XDG_DATA_HOME/creusot or ~/.local/share/creusot on Linux,
     ~/Library/Application Support/creusot.creusot on macOS. *)
  let data_dir = match Sys.getenv_opt "CREUSOT_DATA_HOME" with
    | Some dir -> dir
    | None ->
      let (/) = Filename.concat in
      let home = Sys.getenv "HOME" in
      let candidates =
        (match Sys.getenv_opt "XDG_DATA_HOME" with Some d -> [d / "creusot"] | None -> []) @
        [ home / ".local/share/creusot";
          home / "Library/Application Support/creusot.creusot" ] in
      match List.find_opt (fun d -> Sys.file_exists (d / "share/why3find")) candidates with
      | Some dir -> dir
      | None -> List.hd candidates
  in
  (* dune-site reads DUNE_DIR_LOCATIONS in a module initializer, before this code runs,
     so setting it only affects child processes. Re-exec once so this process sees it too. *)
  if Sys.getenv_opt "DUNE_DIR_LOCATIONS" = None then (
    Unix.putenv "DUNE_DIR_LOCATIONS" ("why3find:lib:" ^ data_dir ^ "/share/why3find");
    Unix.execv Sys.executable_name Sys.argv
  );

  match parse_args () with
  | Server { jobs } -> run_server ~jobs
  | Why3 file -> Proof_cache.main_why3 file
  | ShowTask goal -> Proof_cache.main_show_task goal
