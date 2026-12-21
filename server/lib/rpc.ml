open Jsonrpc

module Io = Lsp.Io.Make
  (struct
    type 'a t = 'a Lwt.t
    let return = Lwt.return
    let raise = Lwt.fail
    module O = struct
      let ( let+ ) x f = Lwt.map f x
      let ( let* ) = Lwt.bind
    end
  end)
  (struct
    type input = unit  (* unused: see [read] below *)
    type output = Lwt_io.output_channel
    let read_line () = Lwt.return_none
    let read_exactly () _ = Lwt.return_none
    let write oc strings = Lwt_list.iter_s (Lwt_io.write oc) strings
  end)

module Id_table = Hashtbl.Make (Id)

type t = {
  ic : Lwt_io.input_channel;
  oc : Lwt_io.output_channel;
  write_lock : Lwt_mutex.t;
  mutable next_id : int;
  pending : Response.t Lwt.u Id_table.t;  (* our requests, awaiting a response *)
  running : unit Lwt.t Id_table.t;  (* the client's requests, being handled *)
}

let create ic oc = {
  ic; oc;
  write_lock = Lwt_mutex.create ();
  next_id = 0;
  pending = Id_table.create 16;
  running = Id_table.create 16;
}

let send t packet =
  Lwt_mutex.with_lock t.write_lock (fun () ->
    Lwt.bind (Io.write t.oc packet) (fun () -> Lwt_io.flush t.oc))

let notify t n = send t (Packet.Notification n)

let request t ~method_ ?params () =
  let id = `String (Printf.sprintf "creusot-%d" t.next_id) in
  t.next_id <- t.next_id + 1;
  let promise, resolver = Lwt.wait () in
  Id_table.replace t.pending id resolver;
  Lwt.bind (send t (Packet.Request (Request.create ?params ~id ~method_ ()))) (fun () ->
    Lwt.map (fun (r : Response.t) ->
      match r.result with
      | Ok json -> json
      | Error e -> raise (Response.Error.E e)) promise)

let respond t id result = send t (Packet.Response { id; result })

let log_exn what e = Log.error "%s: %s" what (Printexc.to_string e)

let handle_request t ~on_request (r : Request.t) =
  let handler =
    Lwt.try_bind (fun () -> on_request r)
      (fun json -> respond t r.id (Ok json))
      (fun e ->
        let error = match e with
          | Response.Error.E e -> e
          | Lwt.Canceled -> Response.Error.make ~code:RequestCancelled ~message:"cancelled" ()
          | e ->
            log_exn r.method_ e;
            Response.Error.make ~code:InternalError ~message:(Printexc.to_string e) () in
        respond t r.id (Error error)) in
  (* [handler] may already be resolved if [on_request] did not block. *)
  if Lwt.state handler = Lwt.Sleep then (
    Id_table.replace t.running r.id handler;
    Lwt.on_termination handler (fun () -> Id_table.remove t.running r.id));
  Lwt.async (fun () -> Lwt.catch (fun () -> handler) (fun e -> log_exn "respond" e; Lwt.return_unit))

let handle_response t (r : Response.t) =
  match Id_table.find_opt t.pending r.id with
  | None -> Log.warn "response to unknown request %s" (Yojson.Safe.to_string (Id.yojson_of_t r.id))
  | Some resolver -> Id_table.remove t.pending r.id; Lwt.wakeup_later resolver r

let cancel t (n : Notification.t) =
  match n.params with
  | Some (`Assoc fields) ->
    (match List.assoc_opt "id" fields with
     | Some id ->
       (match Id_table.find_opt t.running (Id.t_of_yojson id) with
        | Some handler -> Lwt.cancel handler
        | None -> ())
     | None -> ())
  | _ -> ()

let handle_notification ~on_notification (n : Notification.t) =
  Lwt.catch (fun () -> on_notification n) (fun e -> log_exn n.method_ e; Lwt.return_unit)

(* Reading messages. [Io.read] is not used, as it gives up on the whole stream on malformed
   JSON, and rejects ["params": null], which some clients send. *)

exception Skip of string

let rec read_headers ic content_length =
  let open Lwt.Syntax in
  let* line = Lwt_io.read_line_opt ic in
  match line with
  | None -> Lwt.return_none
  | Some line ->
    let line = String.trim line in
    if line = "" then Lwt.return_some content_length
    else match String.index_opt line ':' with
      | Some i when String.lowercase_ascii (String.sub line 0 i) = "content-length" ->
        read_headers ic (int_of_string_opt (String.trim (String.sub line (i + 1) (String.length line - i - 1))))
      | _ -> read_headers ic content_length

let parse body =
  let json = try Yojson.Safe.from_string body with Yojson.Json_error e -> raise (Skip e) in
  let json = match json with
    | `Assoc fields -> `Assoc (List.filter (fun (k, v) -> not (k = "params" && v = `Null)) fields)
    | json -> json in
  try Packet.t_of_yojson json with e -> raise (Skip (Printexc.to_string e))

(* [None] at end of input. *)
let rec read t =
  let open Lwt.Syntax in
  let* headers = read_headers t.ic None in
  match headers with
  | None -> Lwt.return_none
  | Some None -> Log.error "message without Content-Length"; read t
  | Some (Some n) ->
    let buf = Bytes.create n in
    let* () = Lwt_io.read_into_exactly t.ic buf 0 n in
    match parse (Bytes.unsafe_to_string buf) with
    | packet -> Lwt.return_some packet
    | exception Skip e -> Log.error "malformed message: %s" e; read t

let run t ~on_request ~on_notification =
  let open Lwt.Syntax in
  let rec loop () =
    let* packet =
      Lwt.catch (fun () -> read t) (function
        | End_of_file -> Lwt.return_none
        | e -> log_exn "read" e; Lwt.return_none) in
    match packet with
    | None -> Lwt.return_unit
    | Some packet ->
      let* () = match packet with
        | Packet.Notification n when n.method_ = "$/cancelRequest" -> cancel t n; Lwt.return_unit
        | Notification n -> handle_notification ~on_notification n
        | Request r -> handle_request t ~on_request r; Lwt.return_unit
        | Response r -> handle_response t r; Lwt.return_unit
        | Batch_response rs -> List.iter (handle_response t) rs; Lwt.return_unit
        | Batch_call calls ->
          Lwt_list.iter_s (function
            | `Request r -> handle_request t ~on_request r; Lwt.return_unit
            | `Notification n -> handle_notification ~on_notification n) calls in
      loop ()
  in
  loop ()
