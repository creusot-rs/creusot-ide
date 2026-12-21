(* Streaming parser for why3find proof files, keeping the source range of every goal
   (for inlay hints and diagnostics in the proof file itself). *)

open Linol.Lsp.Types
open Proof_path

exception Bad_json of string

let throw e decoder =
  let (lnum, cnum), _ = Jsonm.decoded_range decoder in
  let msg f x = Format.asprintf "JSON error at %d:%d, %a" lnum cnum f x in
  match e with
  | `Error e -> raise (Bad_json (msg Jsonm.pp_error e))
  | `Lexeme x -> raise (Bad_json (msg (fun h -> Format.fprintf h "unexpected %a" Jsonm.pp_lexeme) x))
  | _ -> raise (Bad_json (msg (fun h () -> Format.fprintf h "unexpected EOF") ()))

let expect lexeme decoder = match Jsonm.decode decoder with
  | `Lexeme l when l = lexeme -> ()
  | e -> throw e decoder

let eat_string decoder = match Jsonm.decode decoder with
  | `Lexeme (`String str) -> str
  | e -> throw e decoder

let range_of_jsonm ((start_l, start_c), end_) =
  let position_of (line, character) = Position.create ~line:(line - 1) ~character in
  Range.create ~start:(position_of (start_l, start_c - 1)) ~end_:(position_of end_)

(* Skip one JSON value. Returns [true] if it hit the end of the enclosing array instead. *)
let rec skip_value decoder : bool = match Jsonm.decode decoder with
  | `Lexeme `As -> while not (skip_value decoder) do () done; false
  | `Lexeme `Os ->
    let rec skip_members () = match Jsonm.decode decoder with
      | `Lexeme `Oe -> ()
      | `Lexeme (`Name _) -> skip decoder; skip_members ()
      | e -> throw e decoder
    in skip_members (); false
  | `Lexeme (`Null | `String _ | `Float _ | `Bool _) -> false
  | `Lexeme `Ae -> true
  | e -> throw e decoder

and skip decoder = if skip_value decoder then throw (`Lexeme `Ae) decoder

(* Parse one proof node (an object or null) at [tactic_path], calling [visit] on it and on its
   descendants in pre-order. Returns [false] if it hit the end of the enclosing array instead. *)
let rec parse_node vc visit decoder tactic_path : bool =
  match Jsonm.decode decoder with
  | `Lexeme ((`Os | `Null) as l) ->
    (* For non-null goals (non-leaf or proved), this is the location of the opening brace *)
    let goal_range = range_of_jsonm (Jsonm.decoded_range decoder) in
    let is_null = (l = `Null) in
    visit { goal = { vc; tactics = List.rev tactic_path }; goal_range; is_null };
    if not is_null then parse_node_fields vc visit decoder tactic_path;
    true
  | `Lexeme `Ae -> false
  | e -> throw e decoder

and parse_node_fields vc visit decoder tactic_path =
  (* The tactic name may come after the children: it is filled in through this ref. *)
  let tactic = ref None in
  let rec loop () = match Jsonm.decode decoder with
    | `Lexeme (`Name "tactic") -> tactic := Some (eat_string decoder); loop ()
    | `Lexeme (`Name "children") ->
      expect `As decoder;
      let rec children i =
        if parse_node vc visit decoder ((tactic, i) :: tactic_path) then children (i + 1) in
      children 0; loop ()
    | `Lexeme (`Name ("prover" | "time" | "size")) ->
      (match Jsonm.decode decoder with
      | `Lexeme (`String _ | `Float _) -> loop ()
      | e -> throw e decoder)
    | `Lexeme `Oe -> ()
    | e -> throw e decoder
  in loop ()

(* Iterate over the members of an object, whose opening brace has not been consumed yet. *)
let iter_members f decoder =
  expect `Os decoder;
  let rec loop () = match Jsonm.decode decoder with
    | `Lexeme (`Name name) -> f name; loop ()
    | `Lexeme `Oe -> ()
    | e -> throw e decoder
  in loop ()

let parse_theory decoder : info_goal list =
  let goals = ref [] in
  decoder |> iter_members (fun vc ->
    let visit goal = goals := goal :: !goals in
    if not (parse_node vc visit decoder []) then throw (`Lexeme `Ae) decoder);
  (* After traversing the vc the tactic names should be known *)
  List.rev_map (fun g -> { g with goal = { g.goal with tactics = force_tactic_path g.goal.tactics } }) !goals

let parse ~coma decoder : theory list =
  let theories = ref [] in
  let parse_theories () =
    decoder |> iter_members (fun theory ->
      let goal_info = parse_theory decoder in
      theories := { file = coma; theory; goal_info } :: !theories) in
  decoder |> iter_members (function
    | "proofs" -> parse_theories ()
    | _ -> skip decoder);
  List.rev !theories

let read ~coma (source : Util.source) : theory list =
  match source with
  | String (_, contents) -> parse ~coma (Jsonm.decoder (`String contents))
  | File file ->
    let ic = open_in file in
    Fun.protect ~finally:(fun () -> close_in ic) (fun () -> parse ~coma (Jsonm.decoder (`Channel ic)))
