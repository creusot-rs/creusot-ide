open Lsp.Types

(* Lines [old_start, old_start + old_len) of the old text were replaced by
   lines [new_start, new_start + new_len) of the new text. Sorted and disjoint. *)
type hunk = { old_start : int; old_len : int; new_start : int; new_len : int }

type t = hunk list

let identity = []
let is_identity t = t = []

let hunks t = List.map (fun h -> (h.old_start, h.old_len, h.new_start, h.new_len)) t

let lines s = Array.of_list (String.split_on_char '\n' s)

let count_newlines s =
  let n = ref 0 in
  String.iter (fun c -> if c = '\n' then incr n) s;
  !n

(* Hunks between [a.(lo_a .. hi_a)] and [b.(lo_b .. hi_b)] (exclusive upper bounds). *)
let middle_hunks a lo_a hi_a b lo_b hi_b =
  if lo_a = hi_a || lo_b = hi_b then
    [ { old_start = lo_a; old_len = hi_a - lo_a; new_start = lo_b; new_len = hi_b - lo_b } ]
  else
    (* Every line ends with '\n' so that the last line compares like the others. *)
    let join arr lo hi =
      let buf = Buffer.create 1024 in
      for i = lo to hi - 1 do Buffer.add_string buf arr.(i); Buffer.add_char buf '\n' done;
      Buffer.contents buf in
    let edits = Lsp.Diff.edit ~from:(join a lo_a hi_a) ~to_:(join b lo_b hi_b) in
    (* Edits are sorted, with ranges in old (middle) coordinates, spanning whole lines. *)
    let delta = ref (lo_b - lo_a) in
    edits |> List.map (fun (e : TextEdit.t) ->
      let old_start = lo_a + e.range.start.line in
      let old_len = e.range.end_.line - e.range.start.line in
      let new_len = count_newlines e.newText in
      let h = { old_start; old_len; new_start = old_start + !delta; new_len } in
      delta := !delta + new_len - old_len;
      h)

let diff ~old_text ~new_text =
  if String.equal old_text new_text then identity
  else
    let a = lines old_text and b = lines new_text in
    let na = Array.length a and nb = Array.length b in
    let prefix = ref 0 in
    while !prefix < na && !prefix < nb && String.equal a.(!prefix) b.(!prefix) do incr prefix done;
    let suffix = ref 0 in
    while !suffix < na - !prefix && !suffix < nb - !prefix
          && String.equal a.(na - 1 - !suffix) b.(nb - 1 - !suffix) do incr suffix done;
    middle_hunks a !prefix (na - !suffix) b !prefix (nb - !suffix)

type located = Before of int (* new line number *) | Inside of hunk

let locate t line =
  let rec go delta = function
    | [] -> Before (line + delta)
    | h :: hs ->
      if line < h.old_start then Before (line + delta)
      else if line < h.old_start + h.old_len then Inside h
      else go (delta + h.new_len - h.old_len) hs
  in go 0 t

let position t (p : Position.t) =
  match locate t p.line with
  | Before line -> Position.create ~line ~character:p.character
  | Inside h -> Position.create ~line:h.new_start ~character:0

let range t (r : Range.t) =
  if is_identity t then r
  else
    let start = position t r.start in
    let end_ = match locate t r.end_.line with
      | Before line -> Position.create ~line ~character:r.end_.character
      | Inside h -> Position.create ~line:(h.new_start + h.new_len) ~character:0 in
    let end_ = if (end_.line, end_.character) < (start.line, start.character) then start else end_ in
    Range.create ~start ~end_
