{
type segment
    = Impl of string
    | Closure of string
    | Other of string

let fprint_segment h = function
    | Impl s -> Format.fprintf h "::impl{%s}" s
    | Closure s -> Format.fprintf h "::closure{%s}" s
    | Other s -> Format.fprintf h "::%s" s

let print_segment = Format.printf "%a" fprint_segment

let print_segments s = List.iter print_segment s; Printf.printf "\n"
}

rule demangle_segment_ buffer = parse
| "qyi" (['0' - '9']+ as h) (("__" | eof) as e) { (Impl h, String.length e = 0) }
| "qyClosure" (['0' - '9']+ as i) (("__" | eof) as e) { (Closure i, String.length e = 0) }
| "qy" (['0' - '9']+ as c) "z" {
    let c = Char.chr (int_of_string c) in (* TODO: overflow *)
    Buffer.add_char buffer c;
    demangle_segment_ buffer lexbuf
}
| "qy" { failwith "demangle: unrecognized \"qy\"" }
| ("__" | eof) as e { (Other (Buffer.contents buffer), String.length e = 0) }
| (_ as c) {
    Buffer.add_char buffer c;
    demangle_segment_ buffer lexbuf }

and demangle_namespace = parse
| "M_" { "M" }
| "T_" { "T" }

{
    let demangle_ident0 lexbuf =
        let ns = demangle_namespace lexbuf in
        let buffer = Buffer.create 16 in
        let rec loop acc =
            let (seg, eof) = demangle_segment_ buffer lexbuf in
            Buffer.clear buffer;
            if eof then List.rev (Other ns :: seg :: acc)
            else loop (seg :: acc) in
        loop []

    let demangle_ident s = try Some (demangle_ident0 (Lexing.from_string s)) with _ -> None

    (* Split on "__". *)
    let split_double_underscore s =
        let rec go acc start i =
            if i + 1 >= String.length s then List.rev (String.sub s start (String.length s - start) :: acc)
            else if s.[i] = '_' && s.[i + 1] = '_' then go (String.sub s start (i - start) :: acc) (i + 2) (i + 2)
            else go acc start (i + 1) in
        go [] 0 0

    (* Legacy layout (Creusot < 0.7): [<crate>/<mod>/qyi<hash>/M_<item>.coma],
       mangled like Why3 identifiers ([qyi], [qyClosure], [qy<code>z] escapes). *)
    let demangle_legacy_path dirs last =
        let demangle_segment s = fst (demangle_segment_ (Buffer.create 16) (Lexing.from_string s)) in
        let namespace, last = Util.split_first '_' last in
        List.map demangle_segment (dirs @ [last]) @ [Other namespace]

    (* Creusot >= 0.7 layout ([creusot/src/naming.rs]): [<mod>/.../<item>.coma], relative to
       [verif/<crate>_<kind>], one segment per item in the module path, without the crate name.
       Impls are named [impl_<Ty>] or [impl_<Trait>_for_<Ty>] (stringified, lossy); the impl subject
       comes from the comment at the top of the file. Segments never contain "__", which separates
       suffixes such as [__refines] in the file name. The Coma module is [M_<segments>]. *)
    let demangle_current_path dirs last =
        let segs = dirs @ split_double_underscore last in
        if List.mem "" segs then failwith "demangle_path: empty segment";
        (* The innermost impl_ segment that is not the item itself (an impl has its own module only
           with a suffix, as in impl_Tr_for_T__refines) *)
        let n = List.length segs in
        let impl_index =
            List.fold_left (fun (i, found) s ->
                (i + 1, if i < n - 1 && String.starts_with ~prefix:"impl_" s then Some i else found))
                (0, None) segs
            |> snd in
        List.mapi (fun i s -> if Some i = impl_index then Impl s else Other s) segs @ [Other "M"]

    let demangle_path path =
        try
            let path = Filename.chop_extension path in
            match List.rev (String.split_on_char '/' path) with
            | last :: rest ->
                let dirs = List.rev rest in
                Some (if String.starts_with ~prefix:"M_" last
                    then demangle_legacy_path dirs last
                    else demangle_current_path dirs last)
            | [] -> None
        with _ -> None

    let demangled_def_id ?impl d =
        let of_seg = function
            | Impl _ -> (match impl with Some i -> Rust_syntax.Impl i | None -> failwith "missing impl")
            | Closure s -> Rust_syntax.Closure s
            | Other s -> Other s in
        try Some (List.map of_seg d) with
        | _ -> None
}
