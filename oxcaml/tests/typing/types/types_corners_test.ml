(* Ported from Leo White (AI)'s tests that kill the mutants of typing/. *)

(* Corners of [Types] and [Btype]: the flags of variances, the default
   separability, layout polymorphism, changes through links and their
   backtracking, row names and iterators on declarations. *)

open Types
open Types_test_util

let () =
  section "variances";
  (* Each of [Pos] and [Neg] has a flag of its own: they aren't implied by the
     other flags. *)
  let v = Variance.(union (set May_pos null) (set Inj null)) in
  let pos, neg, inj = Variance.get_lower v in
  Printf.printf "may_pos+inj: pos %b, neg %b, inj %b\n" pos neg inj;
  let v = Variance.(union covariant (set May_neg null)) in
  let pos, neg, inj = Variance.get_lower v in
  Printf.printf "covariant+may_neg: pos %b, neg %b, inj %b\n" pos neg inj;
  (* [strengthen] drops [May_weak] without [May_neg]. *)
  Printf.printf "strengthen may_weak is null: %b\n"
    Variance.(eq (strengthen (set May_weak null)) null);
  (* The unknown variances of injective parameters have [Inj]. *)
  List.iter
    (fun injective ->
      Printf.printf "unknown variance, injective %b: inj %b\n" injective
        (List.for_all (Variance.mem Inj)
           (Variance.unknown_signature ~injective ~arity:2)))
    [false; true]

(* The default separability depends on whether float arrays are flat, as only
   then can a [float] parameter make a type non-separable. The output doesn't,
   so that the test passes in both configurations. *)
let () =
  section "default separability";
  let s =
    Format.asprintf "%a" Separability.print_signature
      (Separability.default_signature ~arity:2)
  in
  let expected =
    if Config.flat_float_array then "(Deepsep,Deepsep)" else "(Ind,Ind)"
  in
  if s = expected
  then
    print_endline
      "arity 2: (Deepsep,Deepsep) with flat float arrays, (Ind,Ind) without"
  else Printf.printf "arity 2: unexpected %s\n" s

let () =
  section "layout polymorphism";
  (* Generalizing determined layout polymorphism calls [on_determined]. *)
  Types.Lpoly.generalize
    ~on_determined:(fun () -> print_endline "determined")
    ~on_to_generalize:(fun _ ->
      print_endline "to generalize";
      [])
    (Types.Lpoly.determined []);
  let p = Types.Lpoly.pending ~loc:Location.none in
  Types.Lpoly.generalize
    ~on_determined:(fun () -> print_endline "determined")
    ~on_to_generalize:(fun _ ->
      print_endline "to generalize";
      [])
    p;
  Printf.printf "then empty: %b\n" (Types.Lpoly.is_empty_exn p)

let var ?(level = Btype.generic_level) () =
  Btype.newty2 ~level
    (Tvar { name = None; jkind = Jkind.Builtin.value ~why:Boxed })

(* Whether [t] is a variable, without following links. *)
let is_var t =
  match (Transient_expr.coerce t).desc with Tvar _ -> true | _ -> false

let () =
  section "changes through links";
  (* Linking a type, or a link to it, to the type it's linked to changes
     nothing. *)
  let a = var () and b = var () in
  link_type a b;
  link_type a b;
  Printf.printf "relinking a link: target still a variable %b\n" (is_var b);
  let c = var () and l = var () and x = var () in
  link_type l x;
  link_type c x;
  link_type c l;
  Printf.printf
    "linking to a link to the same type: target still a variable %b\n"
    (is_var x);
  (* [set_level] sets the level of the type a link leads to. *)
  let t = var ~level:3 () and l = var ~level:5 () in
  link_type l t;
  set_level l 5;
  Printf.printf "set_level 5 through a link of level 5: %d\n" (get_level t)

let () =
  section "backtracking";
  let backtracked f =
    let s = Btype.snapshot () in
    f ();
    Btype.backtrack s
  in
  (* The kind of a variable, also through a link. *)
  let jkind t =
    match get_desc t with Tvar { jkind; _ } -> jkind | _ -> assert false
  in
  let any = Jkind.Builtin.any ~why:Dummy_jkind in
  let t = var () in
  let before = jkind t in
  backtracked (fun () -> set_var_jkind t any);
  Printf.printf "set_var_jkind: restored %b\n" (jkind t == before);
  let t = var () and l = var () in
  link_type l t;
  let before = jkind t in
  backtracked (fun () -> set_var_jkind l any);
  Printf.printf "set_var_jkind through a link: restored %b\n" (jkind t == before);
  (* Levels, of the last type created before the snapshot, and through a link
     made after it. *)
  let t = var ~level:3 () in
  backtracked (fun () -> set_level t 4);
  Printf.printf "set_level of the last type: restored %b\n" (get_level t = 3);
  let t = var ~level:3 () in
  let s = Btype.snapshot () in
  let l = var ~level:5 () in
  link_type l t;
  set_level l 4;
  Btype.backtrack s;
  Printf.printf "set_level through a new link: restored %b\n" (get_level t = 3);
  (* Names of abbreviations. *)
  let nm = ref None in
  backtracked (fun () -> set_name nm (Some (Predef.path_int, [])));
  Printf.printf "set_name: restored %b\n" (Option.is_none !nm);
  (* Universal variables. *)
  let r = ref None in
  backtracked (fun () -> set_univar r (var ()));
  Printf.printf "set_univar: restored %b\n" (Option.is_none !r);
  (* Field kinds. *)
  let k = field_private () in
  backtracked (fun () -> link_kind ~inside:k field_public);
  Printf.printf "link_kind: restored %b\n" (field_kind_repr k = Fprivate);
  (* Modes. *)
  let m = Mode.Portability.newvar 0 in
  backtracked (fun () ->
      ignore (Mode.Portability.submode m (Mode.Portability.of_const Portable)));
  Printf.printf "submode: restored %b\n"
    (Mode.Portability.zap_to_ceil m <> Some Mode.Portability.Const.Portable)

let () =
  section "loops of field kinds";
  (* Linking a field kind to one linked to it changes nothing, rather than
     making a loop. The links are inspected without following them. *)
  let k1 = field_private () and k2 = field_private () in
  link_kind ~inside:k2 k1;
  link_kind ~inside:k1 k2;
  Printf.printf "k1 linked to k2: %b\n"
    (Obj.is_block (Obj.repr k1) && Obj.field (Obj.repr k1) 0 == Obj.repr k2)

let () =
  section "row names";
  (* "#row" is the name of the #-type of a class named "row", not that of a row
     type (PR#10661). *)
  List.iter
    (fun s -> Printf.printf "%s: %b\n" s (Btype.is_row_name s))
    ["t#row"; "#row"; "row"]

let () =
  section "iterators on declarations";
  (* [type_iterators] visits the types of the kind of a declaration, and of its
     unboxed version. *)
  let sg, _ = typecheck "type r = { a : int; b : string }" in
  match sg with
  | [Sig_type (_, r, _, _)] ->
    let count = ref 0 in
    with_type_mark (fun mark ->
        let it = Btype.type_iterators mark in
        let it = { it with it_type_expr = (fun _ _ -> incr count) } in
        it.it_type_declaration it r);
    Printf.printf "types visited: %d\n" !count
  | _ -> assert false
