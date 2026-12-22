open Lsp.Types
open Lwt.Syntax

module Text_document = Lsp.Text_document

type progress = No_progress | Creating | Active of ProgressToken.t

type t = {
  rpc : Rpc.t;
  docs : (string, Text_document.t) Hashtbl.t;  (* open documents, by path *)
  mutable focused : string option;
  mutable sched : Scheduler.t;
  mutable shutdown : bool;
  mutable lens_refresh : bool;  (* the client supports [workspace/codeLens/refresh] *)
  mutable progress_support : bool;
  mutable progress : progress;
  (* Rust files whose diagnostics must be republished, with whether code lenses changed too *)
  dirty : (string, bool) Hashtbl.t;
  mutable flush_pending : bool;
  (* Span maps from a snapshot to the current text of a Rust file:
     (snapshot hash, rust file) -> (current text, map) *)
  span_maps : (string * string, string * Span_map.t) Hashtbl.t;
}

(* Talking to the client *)

let notify t n = Rpc.notify t.rpc (Lsp.Server_notification.to_jsonrpc n)

let server_request (type a) t (req : a Lsp.Server_request.t) : a Lwt.t =
  let r = Lsp.Server_request.to_jsonrpc_request req ~id:(`Int 0) in
  let+ json = Rpc.request t.rpc ~method_:r.method_ ?params:r.params () in
  Lsp.Server_request.response_of_json req json

(* Fire and forget: log errors. *)
let background what f =
  Lwt.async (fun () -> Lwt.catch f (fun e -> Log.error "%s: %s" what (Printexc.to_string e); Lwt.return_unit))

(* Files *)

type kind = Rust | Coma | Proof_json | Other

let kind path =
  if Filename.check_suffix path ".rs" then Rust
  else if Filename.check_suffix path ".coma" then Coma
  else if Proof_files.is_proof_file path then Proof_json
  else Other

let read_file path = try Some (In_channel.with_open_bin path In_channel.input_all) with Sys_error _ -> None

(* The text of a Rust file: in the editor if open, else on disk. *)
let current_text t path =
  match Hashtbl.find_opt t.docs path with
  | Some doc -> Some (Text_document.text doc)
  | None -> read_file path

(* Ranges in the Rust file of [info]: from the snapshot to the current text. *)
let shift t (info : Proof_info.t) : Range.t -> Range.t =
  match Snapshot.load ~rust_file:info.rust_file info.rust_snapshot with
  | None -> Fun.id
  | Some old_text ->
    match current_text t info.rust_file with
    | None -> Fun.id
    | Some new_text ->
      let key = (info.rust_snapshot, info.rust_file) in
      let map = match Hashtbl.find_opt t.span_maps key with
        | Some (text, map) when String.equal text new_text -> map
        | _ ->
          let map = Span_map.diff ~old_text ~new_text in
          Hashtbl.replace t.span_maps key (new_text, map);
          map in
      Span_map.range map

(* The file on disk changed (saved): recompute the patches of the snapshots of the Rust file
   against it. *)
let rebase t rust_file =
  match current_text t rust_file with
  | None -> ()
  | Some disk_text ->
    let hashes = List.filter_map (fun (info : Proof_info.t) ->
      if info.rust_snapshot = "" then None else Some info.rust_snapshot) (Proof_registry.infos ~rust_file) in
    Snapshot.rebase ~rust_file ~disk_text hashes

(* Snapshots are patches against the file on disk: load them before it changes. *)
let preload (info : Proof_info.t) = ignore (Snapshot.load ~rust_file:info.rust_file info.rust_snapshot)

let rust_views t ~rust_file f =
  List.concat_map (fun info -> f ~shift:(shift t info) info) (Proof_registry.infos ~rust_file)

let publish_rust t rust_file =
  let uri = DocumentUri.of_path rust_file in
  let diagnostics = rust_views t ~rust_file Proof_info.diagnostics in
  let items = rust_views t ~rust_file (fun ~shift info -> [Proof_info.test_item ~shift info]) in
  let* () = notify t (PublishDiagnostics (PublishDiagnosticsParams.create ~uri ~diagnostics ())) in
  Rpc.notify t.rpc (Jsonrpc.Notification.create ~method_:"creusot/testitems"
    ~params:(`List [DocumentUri.yojson_of_t uri; `List (List.map Test_api.yojson_of_test_item items)]) ())

(* Batch updates: publish at most every [delay] seconds. *)
let delay = 0.2

let flush t =
  t.flush_pending <- false;
  let files = Hashtbl.fold (fun file lenses acc -> (file, lenses) :: acc) t.dirty [] in
  Hashtbl.reset t.dirty;
  let* () = Lwt_list.iter_s (fun (file, _) -> publish_rust t file) files in
  if t.lens_refresh && List.exists snd files then
    background "codeLens/refresh" (fun () -> server_request t CodeLensRefresh);
  Lwt.return_unit

let mark_dirty t ~lenses rust_file =
  let lenses = lenses || Option.value ~default:false (Hashtbl.find_opt t.dirty rust_file) in
  Hashtbl.replace t.dirty rust_file lenses;
  if not t.flush_pending then (
    t.flush_pending <- true;
    background "publish" (fun () -> let* () = Lwt_unix.sleep delay in flush t))

(* Background proof info *)

let priority t coma_file =
  let focused file = t.focused = Some file in
  match Proof_registry.rust_file_of_coma coma_file with
  | _ when focused coma_file -> 0
  | Some rust_file when focused rust_file -> 0
  | Some rust_file when Hashtbl.mem t.docs rust_file -> 1
  | _ -> 2

let run_job t coma_file =
  let stamp = Proof_registry.stamp ~coma_file in
  let+ info = match Proof_registry.info ~coma_file with
    (* A build rewrites coma and proof files, often with the same contents. *)
    | Some info when Proof_info.up_to_date info -> Lwt.return_some info
    | _ -> Proof_cache.get ~proof_file:(Proof_files.proof_file_of_coma coma_file) in
  Option.iter preload info;
  if Proof_registry.set_info ~coma_file stamp info then
    Option.iter (mark_dirty t ~lenses:true) (Proof_registry.rust_file_of_coma coma_file)

(* Compute the stale proof info of a Rust file. *)
let refresh_rust t rust_file =
  Proof_registry.coma_files ~rust_file |> List.iter (fun coma_file ->
    if Proof_registry.is_stale ~coma_file && not (Scheduler.mem t.sched coma_file) then
      Scheduler.submit t.sched coma_file)

let update_progress t =
  let pending = Scheduler.queued t.sched + Scheduler.running t.sched in
  let message = Printf.sprintf "%d file%s" pending (if pending = 1 then "" else "s") in
  let send token value = notify t (WorkDoneProgress (ProgressParams.create ~token ~value)) in
  match t.progress with
  | No_progress when pending > 0 && t.progress_support ->
    t.progress <- Creating;
    let token = `String "creusot-proofs" in
    background "progress" (fun () ->
      let* () = server_request t (WorkDoneProgressCreate (WorkDoneProgressCreateParams.create ~token)) in
      t.progress <- Active token;
      send token (Begin (WorkDoneProgressBegin.create ~title:"Loading proofs" ~message ())))
  | Active token when pending = 0 ->
    t.progress <- No_progress;
    background "progress" (fun () -> send token (End (WorkDoneProgressEnd.create ())))
  | Active token -> background "progress" (fun () -> send token (Report (WorkDoneProgressReport.create ~message ())))
  | No_progress | Creating -> ()

(* Notifications *)

let file_watchers =
  let watcher glob = `Assoc ["globPattern", `String glob] in
  Registration.create ~id:"fileWatcher" ~method_:"workspace/didChangeWatchedFiles"
    ~registerOptions:(`Assoc ["watchers", `List [
      watcher "**/{why3session.xml,proof.json,*.coma,*.rs}";
      watcher "**/why3find.proofs/*.json"]]) ()

let set_focus t path =
  t.focused <- path;
  match path with
  | Some path when kind path = Rust -> refresh_rust t path
  | _ -> ()

let did_open t (params : DidOpenTextDocumentParams.t) =
  let path = DocumentUri.to_path params.textDocument.uri in
  let doc = Text_document.make ~position_encoding:`UTF16 params in
  Hashtbl.replace t.docs path doc;
  Creusot_manager.add_file (String (path, Text_document.text doc));
  set_focus t (Some path)

let did_change t (params : DidChangeTextDocumentParams.t) =
  let path = DocumentUri.to_path params.textDocument.uri in
  match Hashtbl.find_opt t.docs path with
  | None -> Log.warn "didChange: %s is not open" path
  | Some doc ->
    Hashtbl.replace t.docs path
      (Text_document.apply_content_changes ~version:params.textDocument.version doc params.contentChanges);
    if kind path = Rust then mark_dirty t ~lenses:false path

let did_save t (params : DidSaveTextDocumentParams.t) =
  let path = DocumentUri.to_path params.textDocument.uri in
  if kind path = Rust then rebase t path

let did_close t (params : DidCloseTextDocumentParams.t) =
  let path = DocumentUri.to_path params.textDocument.uri in
  Hashtbl.remove t.docs path;
  if t.focused = Some path then t.focused <- None;
  (* Ranges are now relative to the file on disk. *)
  if kind path = Rust then mark_dirty t ~lenses:false path

let watched_file_changed t (change : FileEvent.t) =
  let path = DocumentUri.to_path change.uri in
  if List.mem ".creusot-lsp" (String.split_on_char '/' path) then () else
  let coma_file = match kind path with
    | Coma -> Some path
    | Proof_json -> Some (Proof_files.coma_of_proof_file path)
    | Rust | Other -> None in
  match change.type_ with
  | Created | Changed ->
    Creusot_manager.add_file (File path);
    (match coma_file with
     | Some coma_file ->
       (* Only compute proof info for open files; for others it is computed when opened. *)
       (match Proof_registry.rust_file_of_coma coma_file with
        | Some rust_file when Hashtbl.mem t.docs rust_file -> Scheduler.submit t.sched coma_file
        | _ -> ())
     | None ->
       (* A Rust file saved outside of the editor *)
       if kind path = Rust && not (Hashtbl.mem t.docs path) then (
         rebase t path;
         mark_dirty t ~lenses:false path))
  | Deleted ->
    Option.iter (fun coma_file ->
      Option.iter (mark_dirty t ~lenses:true) (Proof_registry.rust_file_of_coma coma_file)) coma_file

let focus_params = function
  | Some (`Assoc fields) ->
    (match List.assoc_opt "uri" fields with
     | Some (`String uri) -> Some (DocumentUri.to_path (DocumentUri.t_of_yojson (`String uri)))
     | _ -> None)
  | _ -> None

let on_notification t (n : Jsonrpc.Notification.t) =
  match Lsp.Client_notification.of_jsonrpc n with
  | Error e -> Log.warn "notification %s: %s" n.method_ e; Lwt.return_unit
  | Ok n ->
    match n with
    | Initialized ->
      background "registerCapability" (fun () ->
        server_request t (ClientRegisterCapability (RegistrationParams.create ~registrations:[file_watchers])));
      Lwt.return_unit
    | TextDocumentDidOpen p -> did_open t p; Lwt.return_unit
    | TextDocumentDidChange p -> did_change t p; Lwt.return_unit
    | TextDocumentDidClose p -> did_close t p; Lwt.return_unit
    | DidSaveTextDocument p -> did_save t p; Lwt.return_unit
    | DidChangeWatchedFiles { changes } -> List.iter (watched_file_changed t) changes; Lwt.return_unit
    | UnknownNotification { method_ = "creusot/didFocus"; params } -> set_focus t (focus_params params); Lwt.return_unit
    | Exit -> exit (if t.shutdown then 0 else 1)
    | _ -> Lwt.return_unit

(* Requests *)

let server_info = InitializeResult.create_serverInfo ~name:"Creusot" ~version:"0.1" ()

let capabilities = ServerCapabilities.create
  ~textDocumentSync:(`TextDocumentSyncOptions (TextDocumentSyncOptions.create
    ~openClose:true ~change:TextDocumentSyncKind.Incremental ~save:(`Bool true) ()))
  ~codeLensProvider:(CodeLensOptions.create ~resolveProvider:false ())
  ~documentLinkProvider:(DocumentLinkOptions.create ~resolveProvider:false ())
  ()

let initialize t (params : InitializeParams.t) =
  let caps = params.capabilities in
  t.lens_refresh <- Option.(value ~default:false
    (bind caps.workspace (fun w -> bind w.codeLens (fun c -> c.refreshSupport))));
  t.progress_support <- Option.(value ~default:false (bind caps.window (fun w -> w.workDoneProgress)));
  (match params.initializationOptions with
   | Some (`Assoc opts) ->
     (match List.assoc_opt "jobs" opts with
      | Some (`Int n) when n > 0 -> Scheduler.set_jobs t.sched n
      | _ -> ())
   | _ -> ());
  (match params.workspaceFolders with
   | Some (Some folders) -> folders |> List.iter (fun (folder : WorkspaceFolder.t) ->
       let root = DocumentUri.to_path folder.uri in
       Creusot_manager.read_cargo ~root;
       Creusot_manager.initialize root)
   | _ -> ());
  InitializeResult.create ~capabilities ~serverInfo:server_info ()

let code_lens t (params : CodeLensParams.t) =
  let uri = params.textDocument.uri in
  let path = DocumentUri.to_path uri in
  match kind path with
  | Rust ->
    refresh_rust t path;
    let+ () = publish_rust t path in
    rust_views t ~rust_file:path Proof_info.code_lenses
  | Coma -> Lwt.return (Creusot_manager.get_coma_lenses uri)
  | Proof_json ->
    let diagnostics = Creusot_manager.get_proof_json_diagnostics path in
    let+ () = notify t (PublishDiagnostics (PublishDiagnosticsParams.create ~uri ~diagnostics ())) in
    []
  | Other -> Lwt.return []

let show_task params =
  match params with
  | Some (`List [`String goal]) -> Proof_cache.show_task goal
  | _ ->
    let params = match params with None -> "" | Some p -> Yojson.Safe.to_string (Jsonrpc.Structured.yojson_of_t p) in
    Lwt.return ("Bad request (please report to https://github.com/creusot-rs/creusot-ide/issues)\n" ^ params)

let handle_request : type a. t -> a Lsp.Client_request.t -> a Lwt.t = fun t req ->
  match req with
  | Initialize params -> Lwt.return (initialize t params)
  | Shutdown -> t.shutdown <- true; Lwt.return_unit
  | TextDocumentCodeLens params -> code_lens t params
  | TextDocumentLink { textDocument = { uri }; _ } ->
    Lwt.return (if kind (DocumentUri.to_path uri) = Coma then Some (Creusot_manager.get_coma_links uri) else None)
  | InlayHint { textDocument = { uri }; _ } ->
    let path = DocumentUri.to_path uri in
    Lwt.return (if kind path = Proof_json then Some (Creusot_manager.get_proof_json_inlay_hints path) else None)
  | UnknownRequest { meth = "creusot/showTask"; params } -> Lwt.map (fun s -> `String s) (show_task params)
  | _ -> Jsonrpc.Response.Error.(raise (make ~code:MethodNotFound ~message:"method not found" ()))

let on_request t (r : Jsonrpc.Request.t) =
  match Lsp.Client_request.of_jsonrpc r with
  | Error message -> Jsonrpc.Response.Error.(raise (make ~code:InvalidParams ~message ()))
  | Ok (E req) -> Lwt.map (Lsp.Client_request.yojson_of_result req) (handle_request t req)

let run ~jobs =
  let rpc = Rpc.create Lwt_io.stdin Lwt_io.stdout in
  let placeholder = Scheduler.create ~jobs ~priority:(fun _ -> 0) ~run:(fun _ -> Lwt.return_unit) in
  let t = {
    rpc; docs = Hashtbl.create 16; focused = None; sched = placeholder;
    shutdown = false; lens_refresh = false; progress_support = false; progress = No_progress;
    dirty = Hashtbl.create 16; flush_pending = false; span_maps = Hashtbl.create 16;
  } in
  t.sched <- Scheduler.create ~jobs ~priority:(priority t) ~run:(run_job t);
  Scheduler.on_change t.sched (fun () -> update_progress t);
  Rpc.run rpc ~on_request:(on_request t) ~on_notification:(on_notification t)
