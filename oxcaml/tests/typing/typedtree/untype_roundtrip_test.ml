(* [Untypeast] turns a typed tree back into the source program it came from. For
   each sample program, this prints the program, and then, if the untyped tree
   doesn't print the same as the parsed program, what it prints instead: each
   such line should be a program equivalent to the sample, differing only by
   desugaring that the type checker does (e.g. moving a type constraint), or by
   losing information that doesn't change the meaning of the program. The
   samples where it does change the meaning have a CR-someday. *)

open Typedtree_samples

let check sample =
  let src = source sample in
  match sample with
  | Impl _ ->
    let parsed = one_line Pprintast.structure (parse_impl src) in
    let untyped =
      one_line Pprintast.structure (Untypeast.untype_structure (type_impl src))
    in
    print_endline src;
    if not (String.equal parsed untyped) then Printf.printf "  -> %s\n" untyped
  | Intf _ ->
    let parsed = one_line Pprintast.signature (parse_intf src) in
    let untyped =
      one_line Pprintast.signature (Untypeast.untype_signature (type_intf src))
    in
    print_endline src;
    if not (String.equal parsed untyped) then Printf.printf "  -> %s\n" untyped

(* CR-someday: [Untypeast.extract_letop_patterns] takes the pattern of a [let*]
   with [n] [and*]s to be nested to the right, [(p0, (p1, p2))], but [Typecore]
   nests it to the left, [((p0, p1), p2)], so untyping a [let*] with two [and*]s
   or more fails. *)
let letop_with_three_ands =
  Impl
    "let ( let* ) x f = f x;; let ( and* ) x y = (x, y);; let f () = let* x = \
     1 and* y = 2 and* z = 3 and* w = 4 in x"

let () =
  List.iter
    (fun sample ->
      try check sample with exn -> print_error (source sample) exn)
    (samples @ [letop_with_three_ands])

(* The longident of a path, which the toplevel uses to qualify the names of
   labels and constructors: the path of an unboxed record type [t#] gives that
   of [t]. *)
let () =
  let m = Path.Pident (Ident.create_persistent "M") in
  let t = Path.Pdot (m, "t") in
  List.iter
    (fun (name, path) ->
      Format.printf "lident_of_path %s: %a@." name Pprintast.longident
        (Untypeast.lident_of_path path))
    Path.
      [ "M.t", t;
        "F(M).t", Pdot (Papply (Pident (Ident.create_persistent "F"), m), "t");
        "M.t#", Pextra_ty (t, Punboxed_ty);
        "M.t.C", Pextra_ty (t, Pcstr_ty "C") ]

(* The functions for expressions and patterns on their own. *)
let () =
  match (type_impl "let f x = x").str_items with
  | [{ str_desc = Tstr_value (_, [vb]); _ }] ->
    Format.printf "expression: %a@.pattern: %a@." Pprintast.expression
      (Untypeast.untype_expression vb.vb_expr)
      Pprintast.pattern
      (Untypeast.untype_pattern vb.vb_pat)
  | _ -> assert false
