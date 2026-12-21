(** A JSON-RPC 2.0 connection over Lwt channels, with LSP framing ([Content-Length] headers).

    - Incoming notifications are handled one at a time, in order, so handlers see document
      changes in the order the client sent them. Handlers should not block for long.
    - Incoming requests are handled concurrently: each one starts as soon as it is read, and
      its response is sent when its handler returns. [$/cancelRequest] cancels the handler's
      promise and answers with [RequestCancelled].
    - Outgoing requests return a promise of the client's response. *)

type t

val create : Lwt_io.input_channel -> Lwt_io.output_channel -> t

val notify : t -> Jsonrpc.Notification.t -> unit Lwt.t

(** Raises [Jsonrpc.Response.Error.E] if the client answers with an error. *)
val request : t -> method_:string -> ?params:Jsonrpc.Structured.t -> unit -> Jsonrpc.Json.t Lwt.t

(** Read and dispatch messages until end of input. A request handler may raise
    [Jsonrpc.Response.Error.E] to answer with that error; other exceptions are answered as
    internal errors. Exceptions in notification handlers are logged. *)
val run :
  t ->
  on_request:(Jsonrpc.Request.t -> Jsonrpc.Json.t Lwt.t) ->
  on_notification:(Jsonrpc.Notification.t -> unit Lwt.t) ->
  unit Lwt.t
