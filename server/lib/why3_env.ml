open Why3find
open Log

let required_warnoff = [ "unused_variable"; "axiom_abstract" ]

let load_config ~root ~warn =
  let config = Config.load_config ~root in
  if warn then (
    if config.packages = [] then
      log Warning "No package found in config \"why3find.json\", at least \"creusot\" is needed";
    required_warnoff |> List.iter (fun w ->
      if not (List.mem w config.warnoff) then
        log Warning "Disable warning \"%s\" in why3config.json, otherwise Why3 may produce lots of warnings on Creusot-generated code" w)
  );
  (required_warnoff @ config.warnoff) |> List.iter (fun w ->
    Why3.Loc.disable_warning @@ Why3.Loc.register_warning w Why3.Pp.empty_formatted);
  config

let get_env () =
  Project.create ~config:(load_config ~root:"." ~warn:true) ()

let get_test_env () =
  let root = "../testdata" in
  Project.create ~root ~config:(load_config ~root ~warn:false) ()

let loc_to_range loc =
  let (_, l1, c1, l2, c2) = Why3.Loc.get loc in
  Util.range_of_loc l1 c1 l2 c2

(* Goal trees *)

type goal = { goal : Session.goal; children : string -> goal list }
type theory = { theory : Session.theory; goals : unit -> goal list }

exception Bad_tactic

let rec goal_node env (goal : Session.goal) =
  { goal; children = fun tactic ->
    match Tactic.lookup env tactic with
    | None -> raise Not_found
    | Some tactic' ->
      match Session.apply env tactic' goal with
      | None -> raise Bad_tactic
      | Some goals -> List.map (goal_node env) goals
  }

let load_session (env : Project.t) coma_file =
  let theories, format = Wutil.load_theories env.env coma_file in
  Session.create ~file:coma_file ~format theories

let session (env : Project.t) coma_file : theory list =
  Session.theories (load_session env coma_file) |> List.map (fun theory ->
    { theory; goals = fun () -> Session.split theory |> List.map (goal_node env.env) })

let goal_expl goal = (Vc.task_descr (Session.task goal)).expl

let goal_term_loc goal =
  Why3.(Term.t_loc (Task.task_goal_fmla (Session.task goal)))

(* Looking up a single goal *)

let warn_if_none msg = function
  | None -> log Warning "%s" msg; None
  | some -> some

(* Follow a tactic path from a VC goal. *)
let follow_path ~theory env goal (path : Proof_path.tactic_path) =
  let rec go goal path breadcrumbs =
    match path with
    | [] -> Some goal
    | (tactic, i) :: path ->
      let where () = Format.asprintf "%s:%a" theory Proof_path.pp_tactic_path (List.rev breadcrumbs) in
      Option.bind (Tactic.lookup env tactic) @@ fun tactic' ->
      match Session.apply env tactic' goal with
      | None -> log Error "%s: Could not apply tactic %s" (where ()) tactic; None
      | Some goals ->
        match List.nth_opt goals i with
        | None -> log Error "%s: Index %d out of bounds, tactic %s gave only %d goals" (where ()) i tactic (List.length goals); None
        | Some goal -> go goal path ((tactic, i) :: breadcrumbs)
  in go goal path []

let with_goal (env : Project.t) (q : Proof_path.qualified_goal) f =
  let (let*) = Option.bind in
  try
    let session = load_session env q.file in
    let* theory = List.find_opt (fun t -> Session.thy_name t = q.theory) (Session.theories session)
      |> warn_if_none (Printf.sprintf "theory %s not found" q.theory) in
    let* goal = List.find_opt (fun g -> Session.name g = q.goal_info.vc) (Session.split theory)
      |> warn_if_none (Printf.sprintf "vc %s not found" q.goal_info.vc) in
    let* goal = follow_path ~theory:q.theory env.env goal q.goal_info.tactics in
    f goal
  with e -> log Error "get_goal: Failed to load why3: %s" (Printexc.to_string e); None

let get_goal env q = with_goal env q (fun goal ->
  Some (Format.asprintf "%a" Why3.Pretty.print_sequent (Session.task goal)))

let get_goal_loc env q = with_goal env q goal_term_loc
