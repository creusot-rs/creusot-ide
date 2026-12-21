(** The server's proof info: which coma files come from each Rust file, and the latest
    {!Proof_info.t} of each coma file, with the state of the files it was computed from. *)

(** Record which Rust file a coma file comes from (read from its header). *)
val add_coma : string -> unit

(** The known coma files of a Rust file that still exist (forgets the others). *)
val coma_files : rust_file:string -> string list

(** The Rust file of a known coma file. *)
val rust_file_of_coma : string -> string option

(** Modification times of a coma file and its proof file. *)
type stamp

(** Take the stamp before computing the info, so that changes during the computation make
    the result stale. *)
val stamp : coma_file:string -> stamp

(** Whether the coma file has no info, or its files changed since the info's stamp. *)
val is_stale : coma_file:string -> bool

(** Record the result of a computation, [None] if it failed (then the coma file is not stale
    until its files change: failures are not retried in a loop). Returns whether the info
    changed. *)
val set_info : coma_file:string -> stamp -> Proof_info.t option -> bool

(** Replace the proof info of the coma files of a Rust file (keeping their stamps). *)
val update_infos : rust_file:string -> (Proof_info.t -> Proof_info.t) -> unit

(** The latest info of a coma file, whether it is stale or not. *)
val info : coma_file:string -> Proof_info.t option

(** Proof info of the coma files of a Rust file. *)
val infos : rust_file:string -> Proof_info.t list
