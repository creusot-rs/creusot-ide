(** Where things are: proof files, coma files, and the Rust sources they come from.

    Proofs for [<root>/a/b/c.coma] are in [<root>/why3find.proofs/a.b.c.json]
    (why3find for Creusot >= 0.16), or in the legacy [<root>/a/b/c/proof.json]. *)

(** ["why3find.proofs"] *)
val proofs_dir : string

val is_proof_file : string -> bool

(** The proof file for a coma file, in either layout (the legacy one only if it exists and the
    new one does not). Relative paths are resolved against the current directory. *)
val proof_file_of_coma : string -> string

(** Inverse of [proof_file_of_coma]. *)
val coma_of_proof_file : string -> string

(** The Rust file and item range recorded in the header of a Creusot-generated coma file.
    Raises [Failure] if the header is missing, [Sys_error] if the file can't be read. *)
val rust_source_of_coma : string -> string * Linol.Lsp.Types.Range.t

(** Like [rust_source_of_coma], without the range and without exceptions. *)
val rust_file_of_coma : coma_file:string -> string option
