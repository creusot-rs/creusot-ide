(** The unproved goals of one coma file, computed from its Why3 goals and its proof file.

    Computing this is slow (it loads the coma file in Why3), so the server does it in a child
    process, which saves the result with [to_file] for the server to [of_file]. *)

open Lsp.Types

type goal = {
  range: Range.t option;  (** In the Rust source, when known *)
  expl: string;
  unproved_subgoals: Proof_path.qualified_goal list;
}

type t = {
  coma_file: string;
  proof_file: string;
  rust_file: string;

  (** BLAKE256 hashes in hex, [""] if the file did not exist *)
  coma_file_hash: string;
  proof_file_hash: string;

  (** Typically, location of the function declaration *)
  entity_range: Range.t;

  (** {!Snapshot} of the Rust file that [entity_range] and goal ranges refer to,
      [""] if unknown *)
  rust_snapshot: string;

  unproved_goals: goal list;
}

(** Raises if the coma file can't be read or loaded. Errors in the proof file are logged.
    Saves a {!Snapshot} of the Rust file. *)
val compute : Why3find.Project.t -> proof_file:string -> coma_file:string -> t

val pp_info : Format.formatter -> t -> unit
val to_file : string -> t -> unit

(** Raises if the file can't be read, or was written by an incompatible version. *)
val of_file : string -> t

(** Whether the coma and proof files are unchanged since [t] was computed. *)
val up_to_date : t -> bool

(** [rebase shift ~rust_snapshot info]: map the Rust ranges of [info] with [shift], to make
    them relative to the snapshot [rust_snapshot]. *)
val rebase : (Range.t -> Range.t) -> rust_snapshot:string -> t -> t

(** {2 LSP views} (for the Rust file)

    [shift] maps ranges in the Rust file from the [rust_snapshot] to the current text. *)

val diagnostics : shift:(Range.t -> Range.t) -> t -> Diagnostic.t list
val code_lenses : shift:(Range.t -> Range.t) -> t -> CodeLens.t list
val test_item : shift:(Range.t -> Range.t) -> t -> Test_api.test_item
