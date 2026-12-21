(** The Creusot language server.

    Proof info ({!Proof_info.t}) is computed in the background by child processes, at most
    [jobs] at a time (see {!Scheduler}), only for coma files of open Rust files. Coma files
    of the focused Rust file go first, then those of other open files. Requests are answered
    immediately with the proof info available so far; when more becomes available, the server
    publishes diagnostics and test items, and asks the client to refresh code lenses.

    Custom protocol:
    - [creusot/didFocus] (client to server notification), params [{ "uri": string | null }]:
      the document the user is looking at.
    - [creusot/testitems] (server to client notification), params [[uri, items]].
    - [creusot/showTask] (client to server request), params [[goal]]: the goal's sequent.
    - [initializationOptions]: [{ "jobs": int }]. *)

(** Serve LSP on stdin/stdout until the client exits. *)
val run : jobs:int -> unit Lwt.t
