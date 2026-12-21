(** The why3find project, and the Why3 goals of a coma file. *)

(** Loads [why3find.json] from the current directory. *)
val get_env : unit -> Why3find.Project.t

(** Hack for the test suite: loads [../testdata/why3find.json]. [get_env] must not have been called. *)
val get_test_env : unit -> Why3find.Project.t

val loc_to_range : Why3.Loc.position -> Linol.Lsp.Types.Range.t

(** {2 Goal trees} *)

(** [children tactic] applies [tactic] to [goal].
    Raises [Not_found] if the tactic is unknown, [Bad_tactic] if it does not apply. *)
type goal = { goal : Why3find.Session.goal; children : string -> goal list }
type theory = { theory : Why3find.Session.theory; goals : unit -> goal list }

exception Bad_tactic

val session : Why3find.Project.t -> string -> theory list
val goal_expl : Why3find.Session.goal -> string
val goal_term_loc : Why3find.Session.goal -> Why3.Loc.position option

(** {2 Single goals} (errors are logged) *)

(** The goal, as a sequent. *)
val get_goal : Why3find.Project.t -> Proof_path.qualified_goal -> string option
val get_goal_loc : Why3find.Project.t -> Proof_path.qualified_goal -> Why3.Loc.position option
