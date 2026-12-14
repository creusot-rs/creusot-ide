open Linol.Lsp.Types
open Util

module ProofPath : sig
  type lazy_tactic_path = (string option ref * int) list  (* tactic names might not have been resolved yet *)
  type tactic_path = (string * int) list  (* tactic * goalindex *)
  type 'a _goal = {
    vc: string;
    tactics: 'a;
    }
  type goal = tactic_path _goal
  type lazy_goal = lazy_tactic_path _goal
  type 'a with_theory = {
    file: string;  (* The source coma file *)
    theory: string;
    goal_info: 'a;
  }
  type 'a goal_info = {
    goal: 'a;
    goal_range: Range.t;
    is_null: bool;
  }
  type info_goal = goal goal_info
  type theory = info_goal list with_theory
  type qualified_goal = goal with_theory

  val pp_theory : Format.formatter -> theory -> unit
  val pp_goal : Format.formatter -> goal -> unit
  val string_of_goal : goal -> string
  val short_string_of_goal : goal -> string  (* Only subgoal numbers, no tactic names *)
  val string_of_qualified_goal : qualified_goal -> string
  val qualified_goal_to_json : qualified_goal -> Yojson.Safe.t
  val qualified_goal_of_json : Yojson.Safe.t -> qualified_goal option
end

open ProofPath

val parse_json : coma:string -> (theory -> unit) -> Jsonm.decoder -> unit
val read_proof_json : coma:string -> source -> theory list

(** Proof files: [<root>/why3find.proofs/<dotted.path>.json] (why3find >= Creusot 0.16),
    or legacy [<coma stem>/proof.json]. *)
val is_proof_file : string -> bool
val proof_file_of_coma : string -> string
val coma_of_proof_file : string -> string
val proofs_dir : string

val get_env : unit -> Why3find.Project.t
val get_test_env : unit -> Why3find.Project.t
val get_goal : Why3find.Project.t -> ProofPath.qualified_goal -> string option
val get_goal_loc : Why3find.Project.t -> ProofPath.qualified_goal -> Why3.Loc.position option

val loc_to_range : Why3.Loc.position -> Range.t

(* Exposed for testing *)
module ProofInfo : sig
  type goal = {
    range: Range.t option;
    expl: string;
    unproved_subgoals: ProofPath.goal ProofPath.with_theory list;
  }
  type t = {
    coma_file: string;
    proof_file: string;
    rust_file: string;

    (** BLAKE256 hashes in hex *)
    coma_file_hash: string;
    proof_file_hash: string;

    (* Typically, location of the function declaration *)
    entity_range: Range.t;

    unproved_goals: goal list;
  }
  val pp_info : Format.formatter -> t -> unit
  val to_file : string -> t -> unit
  val of_file : string -> t
  val up_to_date : t -> bool
end

val get_proof_info : Why3find.Project.t -> proof_file:string -> coma_file:string -> ProofInfo.t
val create_proof_info : Why3find.Project.t -> proof_file:string -> coma_file:string -> unit
val register_proof_info : coma_file:string -> ProofInfo.t option -> unit
val get_diagnostics : rust_file:string -> Diagnostic.t list
val get_lenses : rust_file:string -> CodeLens.t list
val get_test_items : rust_file:string -> Test_api.test_item list
val refresh_info : get_proof_info:(proof_file:string -> ProofInfo.t option) -> rust_file:string -> unit
val add_coma2 : string -> unit
val get_rust_source : coma_file:string -> string option

(** [decode_subgoal (uri_to_string (DocumentUri.of_string (encode_subgoal x))) = x]
   where [uri_to_string] happens in typescript via the [toString()] method
   (does not percent-decode, so we have to do it in [decode_subgoal]) *)
val encode_subgoal : ProofPath.qualified_goal -> string
(** Throws Failure *)
val decode_subgoal : string -> ProofPath.qualified_goal
