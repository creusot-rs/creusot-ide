(** Streaming parser for why3find proof files ([proof.json] or [why3find.proofs/*.json]).
    Unlike {!Proof_info}, it records the source range of every goal in the proof file. *)

exception Bad_json of string

(** [read ~coma source]: the theories in [source], each listing its goals in pre-order.
    [coma] is the coma file these proofs are for (stored in each theory's [file]). *)
val read : coma:string -> Util.source -> Proof_path.theory list
