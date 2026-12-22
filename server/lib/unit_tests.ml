(* Fast unit tests for the pure parts of the server: string utilities, demanglers,
   Rust and Coma parsers, goal paths and proof file handling.
   Run with [dune runtest]; update expectations with [dune promote] after checking them. *)

open Lsp.Types

let pp_range h (r : Range.t) =
  Format.fprintf h "%d:%d-%d:%d" r.start.line r.start.character r.end_.line r.end_.character

let pp_lexing_span h ((start, stop) : Lexing.position * Lexing.position) =
  let open Lexing in
  Format.fprintf h "%d:%d-%d:%d"
    start.pos_lnum (start.pos_cnum - start.pos_bol)
    stop.pos_lnum (stop.pos_cnum - stop.pos_bol)

(* Util *)

let%expect_test "split_first, split_last" =
  let show (a, b) = Printf.printf "%S %S\n" a b in
  show (Util.split_first '.' "a.b.c");
  show (Util.split_last '.' "a.b.c");
  show (Util.split_first '.' ".a");
  show (Util.split_last '.' "a.");
  (match Util.split_first '.' "abc" with
   | _ -> print_endline "no exception"
   | exception Not_found -> print_endline "Not_found");
  [%expect {|
    "a" "b.c"
    "a.b" "c"
    "" "a"
    "a" ""
    Not_found
    |}]

let%expect_test "drop_prefix, drop_suffix" =
  print_endline (Util.drop_prefix ~prefix:"why3:" "why3:a/b");
  print_endline (Util.drop_prefix ~prefix:"why3:" "file:a/b");
  print_endline (Util.drop_suffix ~suffix:".coma" "a/b.coma");
  print_endline (Util.drop_suffix ~suffix:".coma" "a/b.rs");
  print_endline (Util.drop_prefix ~prefix:"abc" "ab");
  [%expect {|
    a/b
    file:a/b
    a/b
    a/b.rs
    ab
    |}]

let%expect_test "range_of_loc converts 1-based lines to 0-based" =
  Format.printf "%a\n" pp_range (Util.range_of_loc 1 0 3 7);
  [%expect {| 0:0-2:7 |}]

let%expect_test "walk_dir" =
  Util.walk_dir ~exclude:["sum"] "../testdata" |> List.sort compare |> List.iter print_endline;
  print_endline "--";
  Util.walk_dir "../testdata/does-not-exist" |> List.iter print_endline;
  [%expect {|
    prelude/prelude.coma
    sum.coma
    why3find.json
    --
    |}]

let%expect_test "file_name_of_source" =
  print_endline (Util.file_name_of_source (File "a.rs"));
  print_endline (Util.file_name_of_source (String ("b.rs", "fn main() {}")));
  [%expect {|
    a.rs
    b.rs
    |}]

(* Creusot_demangler *)

let print_demangled s = function
  | Some segs ->
    Format.printf "%s: %a@." s
      (Format.pp_print_list ~pp_sep:(fun _ () -> ()) Creusot_demangler.fprint_segment) segs
  | None -> Format.printf "%s: None@." s

let%expect_test "demangle_ident" =
  let show s = print_demangled s (Creusot_demangler.demangle_ident s) in
  show "M_f";
  show "M_m__f";
  show "T_m__T";
  show "M_qyi12__f";
  show "M_f__qyClosure0";
  show "M_a__qy95zb";  (* escaped '_' *)
  show "f";             (* missing namespace *)
  show "M_qyx";         (* bad escape *)
  [%expect {|
    M_f: ::f::M
    M_m__f: ::m::f::M
    T_m__T: ::m::T::T
    M_qyi12__f: ::impl{12}::f::M
    M_f__qyClosure0: ::f::closure{0}::M
    M_a__qy95zb: ::a::_b::M
    f: None
    M_qyx: None
    |}]

let%expect_test "demangle_path: Creusot >= 0.7 layout" =
  let show s = print_demangled s (Creusot_demangler.demangle_path s) in
  (* Paths relative to verif/<crate>_<kind>, see creusot/src/naming.rs *)
  show "add_one.coma";
  show "f.coma";
  show "clause/impl_Clause/calc_lbd.coma";
  show "impl_Debug_for_E/fmt.coma";
  show "ptr/impl_DisjointOrEqual_T/right_mut_ghost.coma";
  show "assignments/impl_Assignments_0/new.coma";
  show "lit/impl_PartialEq_for_Lit__refines.coma";
  show "impl_helpers/impl_S/f.coma";  (* only the innermost impl_ segment is the impl *)
  show "impl_like_name.coma";         (* an item whose name starts with impl_ *)
  show "trait_Tr/default_method.coma";
  show "noext";
  show "a//b.coma";
  [%expect {|
    add_one.coma: ::add_one::M
    f.coma: ::f::M
    clause/impl_Clause/calc_lbd.coma: ::clause::impl{impl_Clause}::calc_lbd::M
    impl_Debug_for_E/fmt.coma: ::impl{impl_Debug_for_E}::fmt::M
    ptr/impl_DisjointOrEqual_T/right_mut_ghost.coma: ::ptr::impl{impl_DisjointOrEqual_T}::right_mut_ghost::M
    assignments/impl_Assignments_0/new.coma: ::assignments::impl{impl_Assignments_0}::new::M
    lit/impl_PartialEq_for_Lit__refines.coma: ::lit::impl{impl_PartialEq_for_Lit}::refines::M
    impl_helpers/impl_S/f.coma: ::impl_helpers::impl{impl_S}::f::M
    impl_like_name.coma: ::impl_like_name::M
    trait_Tr/default_method.coma: ::trait_Tr::default_method::M
    noext: None
    a//b.coma: None
    |}]

let%expect_test "demangle_path: legacy layout" =
  let show s = print_demangled s (Creusot_demangler.demangle_path s) in
  show "m/M_f.coma";
  show "a/qyi3/M_g.coma";
  show "CreuSAT/clause/qyi10025808759940095806/M_clone__refines.coma";
  [%expect {|
    m/M_f.coma: ::m::f::M
    a/qyi3/M_g.coma: ::a::impl{3}::g::M
    CreuSAT/clause/qyi10025808759940095806/M_clone__refines.coma: ::CreuSAT::clause::impl{10025808759940095806}::clone::M
    |}]

let%expect_test "coma file in verif/: impl subject from the header comment" =
  let open Hacky_coma_parser in
  let show file contents =
    let state = new_state () in
    let uri = DocumentUri.of_path ("/r/verif/c_rlib/" ^ file) in
    top_coma uri file None state (Lexing.from_string contents);
    match state.State.modules with
    | [] -> Printf.printf "%s: no module\n" file
    | ms -> List.iter (fun m -> Printf.printf "%s: %s\n" file (Rust_syntax.string_of_def_path m.demangled)) ms in
  show "impl_Debug_for_E/fmt.coma" "(* #\"/r/src/lib.rs\" 4 9 4 14 *)\n\n(* <E as std::fmt::Debug> *)\n";
  show "ptr/impl_DisjointOrEqual_T/right_mut_ghost.coma"
    "(* #\"/r/src/ptr/mod.rs\" 343 4 343 60 *)\n\n(* ptr::DisjointOrEqual<'a, T> *)\n";
  show "add_one.coma" "(* #\"/r/src/lib.rs\" 5 0 5 29 *)\n\nlet%span slib = \"/r/src/lib.rs\" 6 8 6 9\n";
  [%expect {|
    impl_Debug_for_E/fmt.coma: impl{<E as std::fmt::Debug>}::fmt::M
    ptr/impl_DisjointOrEqual_T/right_mut_ghost.coma: ptr::impl{ptr::DisjointOrEqual<'a, T>}::right_mut_ghost::M
    add_one.coma: add_one::M
    |}]

(* Rust_syntax *)

let%expect_test "print def paths" =
  let open Rust_syntax in
  let q ?(qualifier = []) unqual = { unqual; qualifier } in
  let vec_t = App (q "Vec", [TypeArg (Const (q "T"))]) in
  let paths = [
    [Other "m"; Other "f"];
    [Impl (Inherent vec_t); Other "push"];
    [Impl (Trait (Const (q ~qualifier:["ops"; "std"] "Add"), Tup [Unit; Ref (Some "'a", Const (q "u8"))])); Other "add"];
    [Impl (Inherent (QualifiedPath (QualifiedPathType (Const (q "T"), Some (Const (q "Iterator"))), ["Item"])))];
    [Other "f"; Closure "0"];
    [Unknown "impl"; Other "g"];
    [Impl (Inherent (Fn (q "FnMut", [Const (q "A"); Ref (None, Const (q "B"))], Unit)))];
  ] in
  List.iter (fun p -> print_endline (string_of_def_path p)) paths;
  [%expect {|
    m::f
    impl{Vec<T>}::push
    impl{<((),&'a u8) as std::ops::Add>}::add
    impl{<T as Iterator>::Item}
    f::closure{0}
    unknown{impl}::g
    impl{FnMut(A, &B) -> ()}
    |}]

(* Hacky_rs_parser *)

let print_rust_names src =
  let lexbuf = Lexing.from_string src in
  Lexing.set_filename lexbuf "test.rs";
  Hacky_rs_parser.list_names lexbuf
  |> List.rev
  |> List.iter (fun (def, attrs, span) ->
    Format.printf "%s [%s] %a\n" (Rust_syntax.string_of_def_path def) (String.concat "; " attrs) pp_lexing_span span)

let%expect_test "rust: modules, traits, impls" =
  print_rust_names {rust|
mod a {
    fn f() {}
    mod b { fn g() {} }
}
trait Tr { fn h(&self); }
impl<T> Tr for Vec<T> { fn h(&self) {} }
impl Foo { pub fn new() -> Self { Foo } }
fn top() {}
|rust};
  [%expect {|
    a::f::M [] 3:7-3:8
    a::b::g::M [] 4:15-4:16
    unknown{trait}::h::M [] 6:14-6:15
    impl{<Vec<T> as Tr>}::h::M [] 7:27-7:28
    impl{Foo}::new::M [] 8:18-8:21
    top::M [] 9:3-9:6
    |}]

let%expect_test "rust: impl headers" =
  print_rust_names {rust|
impl<T: Clone + ?Sized, 'a, const N: usize> Tr<'a> for S<T> where T: Copy { fn a() {} }
impl<T> S<T> { fn b() {} }
impl <T as Iterator>::Item { fn c() {} }
impl<T> Tr for <T as Iterator>::Item { fn d() {} }
|rust};
  [%expect {|
    impl{<S<T> as Tr<'a>>}::a::M [] 2:79-2:80
    impl{S<T>}::b::M [] 3:18-3:19
    impl{<T as Iterator>::Item}::c::M [] 4:32-4:33
    impl{<<T as Iterator>::Item as Tr>}::d::M [] 5:42-5:43
    |}]

let%expect_test "rust: attributes" =
  print_rust_names {rust|
#[requires(x > 0)]
#[ensures(result == x)]
fn f(x: u32) -> u32 { x }

#[logic]
fn g() {}

fn h() {}
|rust};
  [%expect {|
    f::M [ensures(result == x); requires(x > 0)] 4:3-4:4
    g::M [logic] 7:3-7:4
    h::M [] 9:3-9:4
    |}]

let%expect_test "rust: comments and strings are skipped" =
  print_rust_names {rust|
// fn in_line_comment() {}
/* fn in_block_comment() {}
   fn also_in_comment() {} */
fn real() { let s = "fn in_string() { \" }"; }
fn after() {}
|rust};
  (* BUG: in_string should not be listed. In [rust], the catch-all [_] rule comes before
     ['"'] and both match one character, so string literals are never skipped. *)
  [%expect {|
    real::M [] 5:3-5:7
    in_string::M [] 5:24-5:33
    after::M [] 6:3-6:8
    |}]

(* Hacky_coma_parser *)

let print_coma src =
  let open Hacky_coma_parser in
  let state = parse_coma_string src in
  state.State.modules |> List.iter (fun { name; demangled; loc } ->
    Format.printf "module %s = %s at %a%s\n" name.ident (Rust_syntax.string_of_def_path demangled)
      pp_range name.loc.range
      (match loc with
       | None -> ""
       | Some loc -> Format.asprintf " -> %s#%a" (DocumentUri.to_path loc.uri) pp_range loc.range));
  state.State.locations |> List.iter (fun (range, (loc : Location.t)) ->
    Format.printf "link %a -> %s#%a\n" pp_range range (DocumentUri.to_path loc.uri) pp_range loc.range)

let%expect_test "coma: modules with source locations" =
  print_coma {coma|module M_f [#"/src/lib.rs" 3 4 3 9]
  let%span s0 = "/src/lib.rs" 5 0 5 10
  let%span s1 = "" 1 1 1 1
module M_qyi2__g [#"/src/lib.rs" 8 0 10 1] (* <T as Tr> *)
module M_qyi3__h (* Vec<T> *)
module M_qyi4__k (* <Vec<T> as Tr> *)
module notmangled
|coma};
  (* Note: [parse_coma_string] numbers lines from 1, unlike [Creusot_manager] which starts at 0. *)
  [%expect {|
    module M_f = f::M at 1:7-1:10 -> /src/lib.rs#2:4-2:9
    module M_qyi2__g = impl{<T as Tr>}::g::M at 4:7-4:16 -> /src/lib.rs#7:0-9:1
    module M_qyi3__h = impl{Vec<T>}::h::M at 5:7-5:16
    module M_qyi4__k = impl{<Vec<T> as Tr>}::k::M at 6:7-6:16
    link 1:11-1:35 -> /src/lib.rs#2:4-2:9
    link 2:16-2:38 -> /src/lib.rs#4:0-4:10
    link 4:17-4:42 -> /src/lib.rs#7:0-9:1
    |}]

let%expect_test "coma: unparsable impl comment" =
  print_coma "module M_qyi1__f (* ??? *)\nmodule M_g\n";
  (* BUG: M_g should be listed. After a lexing error in the comment, [coma_module_meta_end]
     expects "*)" immediately, fails, and the rest of the file is skipped. *)
  [%expect {| |}]

(* Proof_path *)

let goal ?(file = "/r/verif/a_rlib/f.coma") ?(theory = "Coma") vc tactics =
  Proof_path.{ file; theory; goal_info = { vc; tactics } }

let%expect_test "goal printing" =
  let open Proof_path in
  let g = goal "vc_f'0" [("split_vc", 2); ("split_vc", 0)] in
  print_endline (string_of_goal g.goal_info);
  print_endline (short_string_of_goal g.goal_info);
  print_endline (string_of_qualified_goal g);
  print_endline (string_of_goal (goal "vc_g" []).goal_info);
  print_endline (string_of_goal { vc = "vc"; tactics = force_tactic_path [(ref (Some "t"), 1); (ref None, 3)] });
  [%expect {|
    vc_f'0.split_vc.2.split_vc.0
    vc_f'0.2.0
    /r/verif/a_rlib/f.coma:Coma:vc_f'0.split_vc.2.split_vc.0
    vc_g
    vc.t.1._.3
    |}]

let%expect_test "subgoal URIs round-trip" =
  let open Proof_path in
  let check g =
    let encoded = encode_subgoal g in
    (* What VS Code's Uri.toString() gives back *)
    let via_vscode = DocumentUri.to_string (DocumentUri.of_string encoded) in
    let decoded = decode_subgoal via_vscode in
    Printf.printf "%s\n  %s\n  %b\n" encoded via_vscode (decoded = g) in
  check (goal "vc_f'0" []);
  check (goal "vc_f'0" [("split_vc", 2); ("split_vc", 0)]);
  check (goal ~file:"/dir with space/f.coma" "vc_g" [("split_vc", 1)]);
  [%expect {|
    why3:/r/verif/a_rlib/f.coma/Coma/vc_f'0:why3
      why3:/r/verif/a_rlib/f.coma/Coma/vc_f%270%3Awhy3
      true
    why3:/r/verif/a_rlib/f.coma/Coma/vc_f'0.split_vc.2.split_vc.0:why3
      why3:/r/verif/a_rlib/f.coma/Coma/vc_f%270.split_vc.2.split_vc.0%3Awhy3
      true
    why3:/dir with space/f.coma/Coma/vc_g.split_vc.1:why3
      why3:/dir%20with%20space/f.coma/Coma/vc_g.split_vc.1%3Awhy3
      true
    |}]

let%expect_test "decode_subgoal rejects malformed input" =
  (match Proof_path.decode_subgoal "why3:nonsense" with
   | g -> print_endline (Proof_path.string_of_qualified_goal g)
   | exception Failure msg -> print_endline msg);
  [%expect {| decode_subgoal: expected syntax .*/[^/]*/[^/]*(\.[^/]*\.[0-9]*)* |}]

let%expect_test "qualified goal JSON round-trip" =
  let open Proof_path in
  let g = goal "vc_f" [("split_vc", 1)] in
  let j = qualified_goal_to_json g in
  print_endline (Yojson.Safe.to_string j);
  Printf.printf "%b\n" (qualified_goal_of_json j = Some g);
  let bad = [ `Null; `Assoc ["file", `String "f"]; `Assoc ["file", `String "f"; "theory", `String "T"; "vc", `String "v"; "tactics", `List [`String "x"]] ] in
  List.iter (fun j -> Printf.printf "%b\n" (qualified_goal_of_json j = None)) bad;
  [%expect {|
    {"file":"/r/verif/a_rlib/f.coma","theory":"Coma","vc":"vc_f","tactics":[["split_vc",1]]}
    true
    true
    true
    true
    |}]

(* Proof_json *)

let%expect_test "proof json: errors" =
  let read s =
    match Proof_json.read ~coma:"a.coma" (String ("proof.json", s)) with
    | theories -> Printf.printf "%d theories\n" (List.length theories)
    | exception Proof_json.Bad_json msg -> Printf.printf "Bad_json: %s\n" msg in
  read {|{"proofs": {}}|};
  read {|{"proofs": {"T": {}}}|};
  read {|{"proofs": |};
  read {|[1, 2]|};
  [%expect {|
    0 theories
    1 theories
    Bad_json: JSON error at 1:11, expected JSON value
    Bad_json: JSON error at 1:1, unexpected `As
    |}]

let%expect_test "proof json: goal ranges point into the proof file" =
  let src = {|{ "proofs": {
  "T": {
    "vc": { "tactic": "split_vc", "children": [
      null,
      { "prover": "z3", "time": 0.1 }
    ] }
  }
} }|} in
  Proof_json.read ~coma:"a.coma" (String ("proof.json", src))
  |> List.iter (fun (theory : Proof_path.theory) ->
    theory.goal_info |> List.iter (fun (g : Proof_path.info_goal) ->
      Format.printf "%s %a null=%b\n" (Proof_path.string_of_goal g.goal) pp_range g.goal_range g.is_null));
  [%expect {|
    vc 2:10-2:11 null=false
    vc.split_vc.0 3:6-3:10 null=true
    vc.split_vc.1 4:6-4:7 null=false
    |}]

(* Proof_files *)

let%expect_test "rust source of coma file" =
  let open Proof_files in
  let file, range = rust_source_of_coma "../testdata/sum.coma" in
  Format.printf "%s %a\n" file pp_range range;
  Format.printf "%s\n" (Option.value ~default:"None" (rust_file_of_coma ~coma_file:"../testdata/prelude/prelude.coma"));
  Format.printf "%s\n" (Option.value ~default:"None" (rust_file_of_coma ~coma_file:"../testdata/missing.coma"));
  [%expect {|
    sum.rs 5:0-5:33
    None
    None
    |}]

let%expect_test "proof file layouts" =
  let open Proof_files in
  List.iter (fun p -> Printf.printf "%s -> %s\n" p (coma_of_proof_file p)) [
    "/r/why3find.proofs/verif.c_rlib.f.json";
    "/r/why3find.proofs/verif.c_rlib.m.n.f.json";
    "/r/verif/c_rlib/m/f/proof.json";
  ];
  Printf.printf "%b %b\n" (is_proof_file "/r/other/f.json") (is_proof_file "/r/why3find.json");
  [%expect {|
    /r/why3find.proofs/verif.c_rlib.f.json -> /r/verif/c_rlib/f.coma
    /r/why3find.proofs/verif.c_rlib.m.n.f.json -> /r/verif/c_rlib/m/n/f.coma
    /r/verif/c_rlib/m/f/proof.json -> /r/verif/c_rlib/m/f.coma
    false false
    |}]

(* Cargo *)

let%expect_test "find_rust_crate" =
  let dir = Filename.temp_dir "creusot_test" "" in
  let write contents =
    Out_channel.with_open_text (Filename.concat dir "Cargo.toml") (fun oc -> output_string oc contents) in
  let show () = print_endline (Option.value ~default:"None" (Cargo.find_rust_crate dir)) in
  show ();
  write "[package]\nname = \"my-crate\"\nversion = \"0.1.0\"\n";
  show ();
  write "[workspace]\nmembers = [\"a\"]\n";
  show ();
  write "not toml [";
  show ();
  [%expect {|
    None
    my-crate
    None
    None
    |}]

(* Span_map *)

let show_map ~old_text ~new_text ranges =
  let map = Span_map.diff ~old_text ~new_text in
  Span_map.hunks map |> List.iter (fun (os, ol, ns, nl) -> Format.printf "hunk %d+%d -> %d+%d@." os ol ns nl);
  ranges |> List.iter (fun (l1, c1, l2, c2) ->
    let r = Range.create ~start:(Position.create ~line:l1 ~character:c1) ~end_:(Position.create ~line:l2 ~character:c2) in
    Format.printf "%a -> %a@." pp_range r pp_range (Span_map.range map r))

let%expect_test "span map: identical texts" =
  show_map ~old_text:"a\nb\n" ~new_text:"a\nb\n" [(1, 0, 1, 1)];
  [%expect {| 1:0-1:1 -> 1:0-1:1 |}]

let%expect_test "span map: inserted lines shift what follows" =
  (* fn f is moved down by two lines; the range before the insertion stays. *)
  let old_text = "use x;\nfn f() {\n  body\n}\n" in
  let new_text = "use x;\n// one\n// two\nfn f() {\n  body\n}\n" in
  show_map ~old_text ~new_text [(0, 0, 0, 6); (1, 0, 3, 1); (2, 2, 2, 6)];
  [%expect {|
    hunk 1+0 -> 1+2
    0:0-0:6 -> 0:0-0:6
    1:0-3:1 -> 3:0-5:1
    2:2-2:6 -> 4:2-4:6
    |}]

let%expect_test "span map: deleted lines" =
  let old_text = "a\nb\nc\nd\n" in
  let new_text = "a\nd\n" in
  show_map ~old_text ~new_text [(3, 0, 3, 1); (1, 0, 2, 1)];
  [%expect {|
    hunk 1+2 -> 1+0
    3:0-3:1 -> 1:0-1:1
    1:0-2:1 -> 1:0-1:0
    |}]

let%expect_test "span map: a range on an edited line covers the new line" =
  let old_text = "fn f() {\n  assert!(x);\n}\n" in
  let new_text = "fn f() {\n  assert!(x + 1);\n}\n" in
  show_map ~old_text ~new_text [(1, 2, 1, 12); (0, 0, 2, 1)];
  [%expect {|
    hunk 1+1 -> 1+1
    1:2-1:12 -> 1:0-2:0
    0:0-2:1 -> 0:0-2:1
    |}]

let%expect_test "span map: several hunks" =
  let old_text = "1\n2\n3\n4\n5\n6\n7\n" in
  let new_text = "0\n1\n2\n4\n5\nX\n7\n" in
  show_map ~old_text ~new_text [(0, 0, 0, 1); (3, 0, 3, 1); (5, 0, 5, 1); (6, 0, 6, 1)];
  [%expect {|
    hunk 0+0 -> 0+1
    hunk 2+1 -> 3+0
    hunk 5+1 -> 5+1
    0:0-0:1 -> 1:0-1:1
    3:0-3:1 -> 3:0-3:1
    5:0-5:1 -> 5:0-6:0
    6:0-6:1 -> 6:0-6:1
    |}]

(* Scheduler *)

let%expect_test "scheduler: parallelism limit and dynamic priorities" =
  let focused = ref "" in
  let wakers = Hashtbl.create 8 in
  let running = ref 0 and max_running = ref 0 in
  let run key =
    incr running; max_running := max !max_running !running;
    Printf.printf "start %s\n" key;
    let p, u = Lwt.wait () in
    Hashtbl.replace wakers key u;
    Lwt.map (fun () -> decr running; Printf.printf "done %s\n" key) p in
  let priority key = if String.starts_with ~prefix:!focused key then 0 else 1 in
  let s = Scheduler.create ~jobs:2 ~priority ~run in
  let finish key = Lwt.wakeup (Hashtbl.find wakers key) () in
  let settle () = Lwt_main.run (Lwt.pause ()) in
  List.iter (Scheduler.submit s) ["a1"; "a2"; "b1"; "b2"; "c1"];
  settle ();
  (* The user focuses on "b" while a1 and a2 run: b1, b2 go next. *)
  focused := "b";
  Scheduler.submit s "a1";  (* a1 is running: rerun it after *)
  finish "a1"; settle ();
  finish "a2"; settle ();
  finish "b1"; settle ();
  finish "b2"; settle ();
  finish "a1"; settle ();
  finish "c1"; settle ();
  Printf.printf "max running: %d, queued: %d, running: %d\n" !max_running (Scheduler.queued s) (Scheduler.running s);
  [%expect {|
    start a1
    start a2
    done a1
    start b1
    done a2
    start b2
    done b1
    start c1
    done b2
    start a1
    done a1
    done c1
    max running: 2, queued: 0, running: 0
    |}]

(* Snapshot *)

let%expect_test "snapshot patches round-trip" =
  let check snapshot disk =
    let patch = Snapshot.patch ~snapshot ~disk in
    Printf.printf "%d hunks, %d lines stored, round-trip: %b\n" (List.length patch)
      (List.fold_left (fun n (_, _, lines) -> n + List.length lines) 0 patch)
      (Snapshot.apply ~disk patch = snapshot) in
  check "a\nb\nc\n" "a\nb\nc\n";
  check "a\nb\nc\n" "x\na\nb\nc\n";
  check "a\nb\nc\nd" "a\nB\nc\n";
  check "" "a\n";
  check "a\n" "";
  [%expect {|
    0 hunks, 0 lines stored, round-trip: true
    1 hunks, 0 lines stored, round-trip: true
    2 hunks, 2 lines stored, round-trip: true
    1 hunks, 0 lines stored, round-trip: true
    1 hunks, 1 lines stored, round-trip: true
    |}]

let%expect_test "snapshot: stored as a patch against the file on disk" =
  let dir = Filename.temp_dir "creusot_snapshot" "" in
  let cwd = Sys.getcwd () in
  Sys.chdir dir;
  let write file text = Out_channel.with_open_bin file (fun oc -> output_string oc text) in
  let record hash =
    let file = Filename.concat "target/.creusot-lsp/snapshots" (hash ^ ".json") in
    if Sys.file_exists file then In_channel.with_open_bin file In_channel.input_all else "(none)" in
  let v1 = "fn f() {}\nfn g() {}\n" and v2 = "// new\nfn f() {}\nfn g() {}\n" in
  write "lib.rs" v1;
  Unix.sleepf 0.01;
  write "f.coma" "";
  let hash = Snapshot.save ~rust_file:"lib.rs" ~coma_file:"f.coma" in
  Printf.printf "stored: %s; loaded: %b\n" (record hash) (Snapshot.load ~rust_file:"lib.rs" hash = Some v1);
  (* Saved in the editor: the patch is computed against the new file. *)
  write "lib.rs" v2;
  Snapshot.rebase ~rust_file:"lib.rs" ~disk_text:v2 [hash];
  print_endline (record hash);
  (* Saved back: nothing to store. *)
  write "lib.rs" v1;
  Snapshot.rebase ~rust_file:"lib.rs" ~disk_text:v1 [hash];
  print_endline (record hash);
  (* A Rust file newer than the coma file is not a snapshot. *)
  Printf.printf "newer: %S\n" (Snapshot.save ~rust_file:"lib.rs" ~coma_file:"f.coma");
  Sys.chdir cwd;
  [%expect {|
    stored: (none); loaded: true
    {"base":"3e28d084f8c2aa8eda041fa14fe49f5de8b37506d5b97c677b5d8ad4299b444c","patch":[{"start":0,"length":1,"lines":[]}]}
    (none)
    newer: ""
    |}]
