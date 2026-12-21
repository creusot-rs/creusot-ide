(** Computing {!Proof_info.t} in child processes, with a cache in [target/.creusot-lsp/].

    Loading a coma file in Why3 is slow and not thread-safe, so the server runs it in a child
    process: the same executable, run as [creusot-lsp why3 PROOF_FILE], which writes the result
    to the cache, where the server reads it. *)

(** Cached proof info that is up to date with the coma and proof files. Does not block for
    long (it hashes two files). *)
val cached : proof_file:string -> Proof_info.t option

(** Cached proof info if up to date, else computed in a child process. [None] on error
    (logged). *)
val get : proof_file:string -> Proof_info.t option Lwt.t

(** Overwrite the cached proof info (e.g., after {!Proof_info.rebase}). *)
val store : Proof_info.t -> unit

(** The sequent of a goal (encoded with {!Proof_path.encode_subgoal}), from a child process. *)
val show_task : string -> string Lwt.t

(** {2 Child process entry points} *)

(** [creusot-lsp why3 PROOF_FILE] *)
val main_why3 : string -> unit

(** [creusot-lsp showtask GOAL] *)
val main_show_task : string -> unit
