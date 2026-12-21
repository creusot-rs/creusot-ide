(** Paths to goals in a proof tree: a theory in a coma file, a VC in that theory,
    and a sequence of (tactic, subgoal index) steps from that VC. *)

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
  goal_range: Linol.Lsp.Types.Range.t;
  is_null: bool;
}
type info_goal = goal goal_info
type theory = info_goal list with_theory
type qualified_goal = goal with_theory

(** Unresolved tactic names become ["_"]. *)
val force_tactic_path : lazy_tactic_path -> tactic_path

val pp_tactic_path : Format.formatter -> tactic_path -> unit
val pp_theory : Format.formatter -> theory -> unit
val pp_goal : Format.formatter -> goal -> unit
val string_of_goal : goal -> string
val short_string_of_goal : goal -> string  (* Only subgoal numbers, no tactic names *)
val string_of_qualified_goal : qualified_goal -> string

val qualified_goal_to_json : qualified_goal -> Yojson.Safe.t
val qualified_goal_of_json : Yojson.Safe.t -> qualified_goal option

(** [decode_subgoal (uri_to_string (DocumentUri.of_string (encode_subgoal x))) = x]
   where [uri_to_string] happens in typescript via the [toString()] method
   (does not percent-decode, so we have to do it in [decode_subgoal]) *)
val encode_subgoal : qualified_goal -> string
(** Throws Failure *)
val decode_subgoal : string -> qualified_goal
