(** A pool of jobs, keyed by strings, run at most [jobs] at a time.

    The next job to start is the one with the smallest [priority key], then the oldest.
    Priorities are computed when a job is picked, so they can depend on state that changes
    while jobs wait (such as the file the user is looking at).

    A key is queued at most once. Submitting a key whose job is running reruns it once the
    current run finishes (its inputs may have changed after the run read them). *)

type t

val create : jobs:int -> priority:(string -> int) -> run:(string -> unit Lwt.t) -> t

(** Change the parallelism limit (at least 1). *)
val set_jobs : t -> int -> unit

val submit : t -> string -> unit

(** Whether a job is queued or running. *)
val mem : t -> string -> bool

(** Number of jobs queued and running. *)
val queued : t -> int
val running : t -> int

(** Called whenever [queued] or [running] changes. *)
val on_change : t -> (unit -> unit) -> unit
