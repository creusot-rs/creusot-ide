(** Mapping positions from an old version of a text to a new version.

    Locations reported by Creusot and Why3 refer to the Rust source as it was when Creusot
    ran. When the source has changed since (unsaved edits, or saved edits without re-running
    Creusot), they are mapped through a line diff between the two versions.

    Positions on unchanged lines keep their column. Positions on changed or deleted lines
    are moved to the boundary of the change: a range that overlaps a change is stretched
    to cover the new text of that change. *)

open Lsp.Types

type t

val identity : t
val is_identity : t -> bool

(** Line diff of two texts. Linear in the common prefix and suffix, so editing one place in
    a large file is cheap. *)
val diff : old_text:string -> new_text:string -> t

val position : t -> Position.t -> Position.t
val range : t -> Range.t -> Range.t

(** For tests and debugging: hunks as [(old_start, old_len, new_start, new_len)] in lines. *)
val hunks : t -> (int * int * int * int) list
