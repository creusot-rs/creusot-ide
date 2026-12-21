open Lsp.Types
open Log

type goal = {
  range: Range.t option;
  expl: string;
  unproved_subgoals: Proof_path.qualified_goal list;
}

type t = {
  coma_file: string;
  proof_file: string;
  rust_file: string;
  coma_file_hash: string;
  proof_file_hash: string;
  entity_range: Range.t;
  rust_snapshot: string;
  unproved_goals: goal list;
}

let pp_info h info =
  Format.fprintf h "%s: %d goals" info.coma_file (List.length info.unproved_goals)

(* Serialization. Bump [format_version] when the format or the meaning of a field changes,
   to invalidate the cache. *)

let format_version = 2

let to_json info =
  let goal_to_json goal =
    `Assoc ([
      "expl", `String goal.expl;
      "unproved_subgoals", `List (List.map Proof_path.qualified_goal_to_json goal.unproved_subgoals);
    ] @ (match goal.range with None -> [] | Some r -> ["range", Range.yojson_of_t r])) in
  `Assoc [
    "version", `Int format_version;
    "coma_file", `String info.coma_file;
    "proof_file", `String info.proof_file;
    "rust_file", `String info.rust_file;
    "coma_file_hash", `String info.coma_file_hash;
    "proof_file_hash", `String info.proof_file_hash;
    "entity_range", Range.yojson_of_t info.entity_range;
    "rust_snapshot", `String info.rust_snapshot;
    "unproved_goals", `List (List.map goal_to_json info.unproved_goals);
  ]

let of_json json =
  let open Yojson.Safe.Util in
  if member "version" json <> `Int format_version then failwith "incompatible proof info version";
  let string field = json |> member field |> to_string in
  let goal_of_json goal = {
    expl = goal |> member "expl" |> to_string;
    unproved_subgoals = goal |> member "unproved_subgoals" |> to_list |> List.filter_map Proof_path.qualified_goal_of_json;
    range = (try Some (goal |> member "range" |> Range.t_of_yojson) with _ -> None);
  } in
  { coma_file = string "coma_file";
    proof_file = string "proof_file";
    rust_file = string "rust_file";
    coma_file_hash = string "coma_file_hash";
    proof_file_hash = string "proof_file_hash";
    entity_range = json |> member "entity_range" |> Range.t_of_yojson;
    rust_snapshot = string "rust_snapshot";
    unproved_goals = json |> member "unproved_goals" |> to_list |> List.map goal_of_json;
  }

let to_file file info =
  try
    Out_channel.with_open_text file (fun oc -> Yojson.Safe.pretty_to_channel oc (to_json info))
  with e -> log Error "to_file: Failed to write proof info to %s: %s" file (Printexc.to_string e)

let of_file file = of_json (Yojson.Safe.from_file file)

let hash_file f = Digest.BLAKE256.(to_hex (file f))

let up_to_date info =
  let unchanged file hash = (try hash_file file with _ -> "") = hash in
  unchanged info.coma_file info.coma_file_hash && unchanged info.proof_file info.proof_file_hash

(* Computing the unproved goals of a coma file *)

let rec string_contains needle haystack =
  String.length needle <= String.length haystack &&
  (String.starts_with ~prefix:needle haystack || string_contains needle (String.sub haystack 1 (String.length haystack - 1)))

(* Goals whose term location is meaningful in the Rust source. *)
let known_goal_type expl =
  String.starts_with ~prefix:"loop invariant" expl ||
  String.starts_with ~prefix:"for invariant" expl ||
  "assertion" = expl ||
  string_contains "ensures" expl

let unproved_goal (node : Why3_env.goal) unproved_subgoals =
  let expl = Why3_env.goal_expl node.goal in
  let range =
    if known_goal_type expl then Option.map Why3_env.loc_to_range (Why3_env.goal_term_loc node.goal)
    else None in
  { range; expl; unproved_subgoals }

(* Remove the first element satisfying [f]. *)
let find_remove f l =
  let rec loop acc = function
    | [] -> None
    | x :: xs -> if f x then Some (x, List.rev_append acc xs) else loop (x :: acc) xs
  in loop [] l

(* Pair Why3 subgoals with proofs; missing proofs are [`Null] (unproved). *)
let rec pair_with_proofs goals proofs = match goals, proofs with
  | [], _ -> []
  | goals, [] -> List.map (fun g -> g, `Null) goals
  | goal :: goals, proof :: proofs -> (goal, proof) :: pair_with_proofs goals proofs

(* No proof file: every subgoal of [split_vc] is unproved. *)
let goals_without_proofs ~coma_file emit (theories : Why3_env.theory list) =
  theories |> List.iter (fun (th : Why3_env.theory) ->
    let theory = Why3find.Session.thy_name th.theory in
    th.goals () |> List.iter (fun (vc : Why3_env.goal) ->
      let vc_name = Why3find.Session.name vc.goal in
      vc.children "split_vc" |> List.iteri (fun i child ->
        let subgoal = Proof_path.{ file = coma_file; theory; goal_info = { vc = vc_name; tactics = [("split_vc", i)] } } in
        emit (unproved_goal child [subgoal]))))

(* Proof file present: report each child of the top-level tactic of each VC that has unproved
   leaves (null nodes), with the paths to those leaves. A VC whose proof is null is split with
   [split_vc]. *)
let goals_from_proofs ~coma_file emit (theories : Why3_env.theory list) json =
  let open Yojson.Basic.Util in
  let tactic_and_children json = match member "tactic" json, member "children" json with
    | `Null, _ -> None (* completed goal *)
    | `String tactic, `List children -> Some (tactic, children)
    | `String _, _ -> failwith "bad \"children\" field (must be a list)"
    | _ -> failwith "bad \"tactic\" field (must be a string)" in
  let rec unproved_leaves ~theory ~vc rev_tactics acc json = match json with
    | `Null -> Proof_path.{ file = coma_file; theory; goal_info = { vc; tactics = List.rev rev_tactics } } :: acc
    | `Assoc _ ->
      (match tactic_and_children json with
      | None -> acc
      | Some (tactic, children) ->
        let acc = ref acc in
        children |> List.iteri (fun i child ->
          acc := unproved_leaves ~theory ~vc ((tactic, i) :: rev_tactics) !acc child);
        !acc)
    | _ -> failwith "Bad goal object" in
  let theories_left = ref theories in
  member "proofs" json |> to_assoc |> List.iter (fun (theory, json) ->
    match find_remove (fun (th : Why3_env.theory) -> Why3find.Session.thy_name th.theory = theory) !theories_left with
    | None -> failwith (Printf.sprintf "theory %s not found" theory)
    | Some (th, rest) ->
      theories_left := rest;
      let vcs_left = ref (th.goals ()) in
      to_assoc json |> List.iter (fun (vc, json) ->
        match find_remove (fun (g : Why3_env.goal) -> Why3find.Session.name g.goal = vc) !vcs_left with
        | None -> Log.error "vc %s.%s not found" theory vc
        | Some (node, rest) ->
          vcs_left := rest;
          let tactic, children = match json with
            | `Null -> "split_vc", List.map (fun child -> child, `Null) (node.children "split_vc")
            | `Assoc _ ->
              (match tactic_and_children json with
              | None -> "", []
              | Some (tactic, proofs) -> tactic, pair_with_proofs (node.children tactic) proofs)
            | _ -> failwith "Bad goal object" in
          children |> List.iteri (fun i (child, json) ->
            match List.rev (unproved_leaves ~theory ~vc [(tactic, i)] [] json) with
            | [] -> ()
            | subgoals -> emit (unproved_goal child subgoals))))

let compute env ~proof_file ~coma_file =
  let rust_file, entity_range = Proof_files.rust_source_of_coma coma_file in
  let theories = Why3_env.session env coma_file in
  (* On error, keep the goals found so far. *)
  let goals = ref [] in
  let emit goal = goals := goal :: !goals in
  (try match Yojson.Basic.from_file proof_file with
    | exception Sys_error _ -> goals_without_proofs ~coma_file emit theories
    | json -> goals_from_proofs ~coma_file emit theories json
  with _ -> Log.error "get_proof_info failed for %s" coma_file);
  { coma_file; coma_file_hash = hash_file coma_file;
    proof_file; proof_file_hash = (try hash_file proof_file with _ -> "");
    rust_file; entity_range;
    rust_snapshot = Snapshot.save ~rust_file ~coma_file;
    unproved_goals = List.rev !goals }

let rebase shift ~rust_snapshot info =
  { info with
    rust_snapshot;
    entity_range = shift info.entity_range;
    unproved_goals = List.map (fun goal -> { goal with range = Option.map shift goal.range }) info.unproved_goals }

(* LSP views *)

let subgoal_location subgoal =
  let dummy_range = Range.create
    ~start:(Position.create ~line:0 ~character:0)
    ~end_:(Position.create ~line:0 ~character:1) in
  Location.create ~uri:(DocumentUri.t_of_yojson (`String (Proof_path.encode_subgoal subgoal))) ~range:dummy_range

let diagnostics ~shift info : Diagnostic.t list =
  info.unproved_goals |> List.map (fun goal ->
    let range = shift (Option.value ~default:info.entity_range goal.range) in
    let expl = if goal.expl = "" then "(no description)" else goal.expl in
    let message = `String (Printf.sprintf "Unproved goal: %s" expl) in
    let relatedInformation = goal.unproved_subgoals |> List.map (fun subgoal ->
      DiagnosticRelatedInformation.create ~message:"Show task" ~location:(subgoal_location subgoal)) in
    Diagnostic.create ~source:"Creusot" ~range ~severity:DiagnosticSeverity.Error ~message ~relatedInformation ())

let code_lenses ~shift info : CodeLens.t list =
  let range : Range.t = shift info.entity_range in
  let rust_uri = DocumentUri.(yojson_of_t (of_path info.rust_file)) in
  let start = Position.yojson_of_t range.start in
  let show_tasks =
    if List.is_empty info.unproved_goals then
      Command.create ~title:"QED" ~command:"" ()
    else
      let title = Printf.sprintf "%d unproved goals" (List.length info.unproved_goals) in
      let locations = info.unproved_goals |> List.concat_map (fun goal ->
        List.map (fun g -> Location.yojson_of_t (subgoal_location g)) goal.unproved_subgoals) in
      Command.create ~title ~command:"creusot.peekLocations" ~arguments:[rust_uri; start; `List locations] ()
  in
  let goto_coma =
    let zero = Position.create ~line:0 ~character:0 in
    let coma_location = Location.create ~uri:(DocumentUri.of_path info.coma_file) ~range:(Range.create ~start:zero ~end_:zero) in
    Command.create ~title:"Inspect output Coma" ~command:"creusot.peekLocations"
      ~arguments:[rust_uri; start; `List [Location.yojson_of_t coma_location]; `String "gotoAndPeek"] ()
  in
  [ CodeLens.create ~range ~command:show_tasks ();
    CodeLens.create ~range ~command:goto_coma ();
  ]

let test_item ~shift info : Test_api.test_item =
  let label = Util.drop_prefix ~prefix:"M_" Filename.(chop_suffix (basename info.coma_file) ".coma") in
  { id = info.coma_file; label; range = shift info.entity_range }
