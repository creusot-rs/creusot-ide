(** Copies of Rust sources as Creusot saw them, so that locations in coma files can be mapped
    to the current text of the source (see {!Span_map}), even after a server restart with
    unsaved edits in the editor.

    Snapshots are stored by content hash in [target/.creusot-lsp/snapshots/] (relative to the
    current directory, the workspace root). *)

(** ["target/.creusot-lsp"] *)
val cache_dir : string

(** Save the Rust file [rust_file] if it is older than [coma_file]: then it is presumably what
    Creusot read to produce [coma_file]. Return its hash, or [""] if it was not saved
    (the Rust file was modified after [coma_file] was written, or can't be read). *)
val save : rust_file:string -> coma_file:string -> string

(** Save a text unconditionally; return its hash. *)
val save_text : string -> string

(** The snapshot with that hash. *)
val load : string -> string option
