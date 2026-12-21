open Util

type lazy_tactic_path = (string option ref * int) list
type tactic_path = (string * int) list
type 'a _goal = {
  vc: string;
  tactics: 'a;
}
type goal = tactic_path _goal
type lazy_goal = lazy_tactic_path _goal
type 'a with_theory = {
  file: string;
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

let force_tactic_path : lazy_tactic_path -> tactic_path =
  List.map @@ fun (tac, i) -> (match !tac with None -> "_" | Some tac -> tac), i

(* Printing *)

let pp_tactic_path =
  Format.pp_print_list ~pp_sep:Format.pp_print_nothing
    (fun h (tac, i) -> Format.fprintf h ".%s.%d" tac i)

let pp_short_tactic =
  Format.pp_print_list ~pp_sep:Format.pp_print_nothing
    (fun h (_, i) -> Format.fprintf h ".%d" i)

let pp_goal_ pp_tactic h t =
  Format.fprintf h "%s%a" t.vc pp_tactic t.tactics

let pp_goal = pp_goal_ pp_tactic_path
let pp_short_goal = pp_goal_ pp_short_tactic

let pp_info_goals h = Format.pp_print_list (fun h goal -> pp_goal h goal.goal) h

let pp_theory h (t : theory) = Format.fprintf h "%s:%s:@[%a@]" t.file t.theory pp_info_goals t.goal_info

let pp_qualified_goal h (t : qualified_goal) = Format.fprintf h "%s:%s:%a" t.file t.theory pp_goal t.goal_info

let string_of_goal = Format.asprintf "%a" pp_goal
let short_string_of_goal = Format.asprintf "%a" pp_short_goal
let string_of_qualified_goal = Format.asprintf "%a" pp_qualified_goal

(* JSON *)

let tactic_path_to_json (p : tactic_path) : Yojson.Safe.t =
  `List (List.map (fun (tactic, i) -> `List [`String tactic; `Int i]) p)

let qualified_goal_to_json (p : qualified_goal) : Yojson.Safe.t =
  `Assoc [
    "file", `String p.file;
    "theory", `String p.theory;
    "vc", `String p.goal_info.vc;
    "tactics", tactic_path_to_json p.goal_info.tactics;
  ]

let rec map_option f = function
  | [] -> Some []
  | x :: xs -> match f x with
    | Some y -> map_option f xs |> Option.map (fun ys -> y :: ys)
    | None -> None

let tactic_path_of_json (j : Yojson.Safe.t) : tactic_path option =
  match j with
  | `List l -> map_option (function
    | `List [`String tactic; `Int i] -> Some (tactic, i)
    | _ -> None) l
  | _ -> None

let qualified_goal_of_json (j : Yojson.Safe.t) : qualified_goal option =
  let (let+) = Option.bind in
  let open Yojson.Safe.Util in
  match j with
  | `Assoc _ ->
    let+ file = to_string_option @@ member "file" j in
    let+ theory = to_string_option @@ member "theory" j in
    let+ vc = to_string_option @@ member "vc" j in
    let+ tactics = member "tactics" j |> tactic_path_of_json in
    Some { file; theory; goal_info = { vc; tactics } }
  | _ -> None

(* URIs *)

(* Hack: the ":why3" suffix is a custom file type to enable syntax highlighting in VSCode
   (ideally we would be able to tell VSCode to set a language for all virtual documents in the
   "why3:" scheme) *)
let encode_subgoal subgoal = Format.asprintf "why3:%s/%s/%a:why3" subgoal.file subgoal.theory pp_goal subgoal.goal_info

let decode_subgoal str =
  try
    let str = drop_suffix ~suffix:"%3Awhy3" str in
    let str = drop_prefix ~prefix:"why3:" str in
    let str = Uri.pct_decode str in
    let str, subgoal = split_last '/' str in
    let file, theory = split_last '/' str in
    match split_first '.' subgoal with
    | exception Not_found ->
      { file; theory; goal_info = { vc = subgoal; tactics = [] } }
    | vc, tactics ->
      let tactics =
        let rec loop acc str =
          let tactic, str = split_first '.' str in
          match split_first '.' str with
          | exception Not_found -> List.rev ((tactic, int_of_string str) :: acc)
          | index, str -> loop ((tactic, int_of_string index) :: acc) str
        in loop [] tactics in
      { file; theory; goal_info = { vc; tactics } }
  with _ -> failwith "decode_subgoal: expected syntax .*/[^/]*/[^/]*(\\.[^/]*\\.[0-9]*)*"
