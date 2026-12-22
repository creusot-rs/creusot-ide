(** The Rust sources that locations in coma files refer to (as Creusot saw them), so that
    those locations can be mapped to the current text of the source (see {!Span_map}), even
    after a server restart with unsaved edits in the editor.

    A snapshot is identified by the hash of its text. Usually it is the file on disk (Creusot
    reads the file on disk), and nothing is stored. Once the file on disk changes (it is saved
    without re-running Creusot), the snapshot is stored as a patch against it, in
    [target/.creusot-lsp/snapshots/HASH.json] (relative to the current directory, the workspace
    root): the hash of the disk version it applies to, and the lines of the snapshot that
    differ from it. The patch is recomputed with {!rebase} from the snapshot kept in memory;
    if the file changes while the server is not running, the snapshot is lost (locations are
    then not mapped). *)

(** ["target/.creusot-lsp"] *)
val cache_dir : string

(** The Rust file [rust_file] as a snapshot if it is older than [coma_file]: then it
    is presumably what Creusot read to produce [coma_file]. Return its hash, or [""] if it is
    not a snapshot (the Rust file was modified after [coma_file] was written, or can't be
    read). *)
val save : rust_file:string -> coma_file:string -> string

(** The text of a snapshot of [rust_file]. Kept in memory once loaded. *)
val load : rust_file:string -> string -> string option

(** The file on disk now has text [disk_text]: recompute the patches of these snapshots of
    [rust_file] (removing them when they are empty). Snapshots that can't be loaded are
    skipped. *)
val rebase : rust_file:string -> disk_text:string -> string list -> unit

(** For tests: the patch that rebuilds [snapshot] from [disk], and back. *)
val patch : snapshot:string -> disk:string -> (int * int * string list) list
val apply : disk:string -> (int * int * string list) list -> string
