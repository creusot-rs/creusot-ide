(** The server's proof info: which coma files come from each Rust file, and the
    {!Proof_info.t} of each coma file. *)

open Linol.Lsp.Types

(** Record which Rust file a coma file comes from (read from its header). *)
val add_coma : string -> unit

(** Recompute the proof info of every known coma file of a Rust file, and forget
    the coma files that no longer exist. *)
val refresh : get_proof_info:(proof_file:string -> Proof_info.t option) -> rust_file:string -> unit

val get_diagnostics : rust_file:string -> Diagnostic.t list
val get_lenses : rust_file:string -> CodeLens.t list
val get_test_items : rust_file:string -> Test_api.test_item list
