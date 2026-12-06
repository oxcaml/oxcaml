(* The mutable state of types: marks, links of field kinds, commutation flags
   and row fields, and backtracking. *)

open Types
open Types_test_util

let fresh () = Btype.newgenty (Ttuple [None, Predef.type_int])

let var () = Btype.newgenvar (Jkind.Builtin.value ~why:Boxed)

let () =
  section "marks";
  (* Each [with_type_mark] provides a mark of its own, at any depth of nesting:
     marking a type with it doesn't mark it for the enclosing ones. *)
  let ok = ref true in
  let rec nest depth outer =
    if depth <= 100
    then
      with_type_mark (fun mark ->
          let t = fresh () in
          let first = try_mark_node mark t in
          let second = try_mark_node mark t in
          let transient =
            Transient_expr.try_mark_node mark (Transient_expr.repr t)
          in
          if
            (not first) || second || transient || not_marked_node mark t
            || (not (List.for_all (fun m -> not_marked_node m t) outer))
            || not (not_marked_node mark (fresh ()))
          then begin
            ok := false;
            Printf.printf "marks are not independent at depth %d\n" depth
          end;
          nest (depth + 1) (mark :: outer))
  in
  nest 1 [];
  if !ok then print_endline "nested marks are independent up to depth 100";
  (* Marks are removed when leaving the scope of [with_type_mark]. *)
  let t = fresh () in
  let marked_inside =
    with_type_mark (fun mark ->
        ignore (try_mark_node mark t);
        Transient_expr.get_marks (Transient_expr.repr t) <> 0)
  in
  Printf.printf "marked inside: %b, after: %b\n" marked_inside
    (Transient_expr.get_marks (Transient_expr.repr t) <> 0)

let () =
  section "transient expressions";
  let t = fresh () in
  set_scope t 5;
  Printf.printf "transient scope: %d\n"
    (Transient_expr.get_scope (Transient_expr.repr t));
  (* Setting a scope to its current value keeps it. *)
  set_scope t 5;
  Printf.printf "scope after setting it again: %d\n" (get_scope t);
  Printf.printf "set_scope with mark bits: %s\n"
    (outcome (fun () ->
         Transient_expr.set_scope (Transient_expr.repr t) (1 lsl 40)));
  Printf.printf "set_stub_desc on an instantiated type: %s\n"
    (outcome (fun () -> Transient_expr.set_stub_desc t (Ttuple [])));
  Printf.printf "set_var_jkind on a non-variable: %s\n"
    (outcome (fun () -> set_var_jkind t (Jkind.Builtin.value ~why:Boxed)))

let () =
  section "field kinds";
  let k1 = field_private () and k2 = field_private () in
  link_kind ~inside:k1 k2;
  (* Linking [k1], which is linked to [k2], links [k2]. *)
  link_kind ~inside:k1 field_public;
  let public k = field_kind_repr k = Fpublic in
  Printf.printf "through a link: k1 public %b, k2 public %b\n" (public k1)
    (public k2);
  Printf.printf "link_kind inside a public kind: %s\n"
    (outcome (fun () -> link_kind ~inside:field_public field_absent))

let () =
  section "commutation flags";
  let c1 = commu_var () and c2 = commu_var () in
  link_commu ~inside:c1 c2;
  (* Linking [c1], which is linked to [c2], links [c2]. *)
  link_commu ~inside:c1 commu_ok;
  Printf.printf "through a link: c1 ok %b, c2 ok %b\n" (is_commu_ok c1)
    (is_commu_ok c2);
  (* Linking to a chain of links links to its end. *)
  let c3 = commu_var () in
  link_commu ~inside:c3 c1;
  Printf.printf "linked to a chain: c3 ok %b\n" (is_commu_ok c3);
  (* Linking a variable to itself leaves it unknown. *)
  let c4 = commu_var () in
  link_commu ~inside:c4 c4;
  Printf.printf "linked to itself: c4 ok %b\n" (is_commu_ok c4);
  Printf.printf "link_commu inside an ok flag: %s\n"
    (outcome (fun () -> link_commu ~inside:commu_ok (commu_var ())))

let () =
  section "row fields";
  let present = rf_present None in
  Printf.printf "link_row_field_ext inside a present field: %s\n"
    (outcome (fun () -> link_row_field_ext ~inside:present rf_absent));
  Printf.printf "rf_either using the extension of a present field: %s\n"
    (outcome (fun () ->
         rf_either ~use_ext_of:present ~no_arg:true [] ~matched:false));
  let show f =
    match_row_field f
      ~present:(function
        | None -> "present without argument"
        | Some _ -> "present with an argument")
      ~absent:(fun () -> "absent")
      ~either:(fun no_arg tys matched (_, ext) ->
        Printf.sprintf "either (no_arg %b, %d types, matched %b, %s)" no_arg
          (List.length tys) matched
          (match ext with None -> "unresolved" | Some _ -> "resolved"))
  in
  let either = rf_either_of (Some Predef.type_int) in
  print_endline (show (rf_present (Some Predef.type_int)));
  print_endline (show rf_absent);
  print_endline (show either);
  link_row_field_ext ~inside:either rf_absent;
  print_endline (show either)

let () =
  section "backtracking";
  let t = var () in
  let level = get_level t in
  (* Undoing the first change after a snapshot when there is none changes
     nothing. *)
  let s = snapshot () in
  undo_first_change_after s;
  Printf.printf "level kept: %b\n" (get_level t = level);
  (* Backtracking to a snapshot taken after one that was backtracked to is an
     error. *)
  let s1 = snapshot () in
  set_level t (level - 1);
  let s2 = snapshot () in
  set_level t (level - 2);
  backtrack ~cleanup_abbrev:ignore s1;
  Printf.printf "level restored: %b\n" (get_level t = level);
  Printf.printf "backtrack to a later snapshot: %s\n"
    (outcome (fun () -> backtrack ~cleanup_abbrev:ignore s2));
  backtrack ~cleanup_abbrev:ignore s

let () =
  section "path compression";
  (* [repr] compresses chains of links; [undo_compress] restores them, unless
     the compressed node changed since. *)
  let desc t = (Transient_expr.coerce t).desc in
  let points_to t t' =
    match desc t with Tlink t'' -> t'' == t' | _ -> false
  in
  let chain () =
    let a = var () and b = var () and c = var () in
    link_type a b;
    link_type b c;
    ignore (Transient_expr.repr a);
    a, b, c
  in
  let s = snapshot () in
  let a, _, _ = chain () in
  (* Change [a] without going through its links. *)
  Transient_expr.set_desc (Transient_expr.coerce a) (Ttuple []);
  undo_compress s;
  Printf.printf "changed node kept: %b\n"
    (match desc a with Ttuple [] -> true | _ -> false);
  backtrack ~cleanup_abbrev:ignore s;
  let s = snapshot () in
  let a, b, c = chain () in
  Printf.printf "compressed: %b\n" (points_to a c);
  undo_compress s;
  Printf.printf "restored: %b\n" (points_to a b);
  backtrack ~cleanup_abbrev:ignore s

let () =
  section "names of linked variables";
  (* Linking a named variable to another keeps the name of the one with the
     lower level, so that the name of the outermost annotation wins. *)
  let named name level =
    Btype.newty2 ~level
      (Tvar { name = Some name; jkind = Jkind.Builtin.value ~why:Boxed })
  in
  let name t =
    match get_desc t with Tvar { name = Some n; _ } -> n | _ -> "?"
  in
  let a = named "a" 1 and b = named "b" 2 in
  link_type a b;
  Printf.printf "a (level 1) linked to b (level 2): %s\n" (name b);
  let c = named "c" 2 and d = named "d" 1 in
  link_type c d;
  Printf.printf "c (level 2) linked to d (level 1): %s\n" (name d)

(* Ported from Leo White (AI)'s later version of this test, for code that no
   other test reaches. *)
let () =
  section "backtracking of commutation flags and zero-alloc variables";
  let c = commu_var () in
  let s = snapshot () in
  set_commu_ok c;
  Printf.printf "set_commu_ok: %b" (is_commu_ok c);
  backtrack ~cleanup_abbrev:ignore s;
  Printf.printf ", after backtracking: %b\n" (is_commu_ok c);
  let v = Zero_alloc.create_var Location.none 1 in
  let check =
    Zero_alloc.create_const
      (Check
         { strict = false;
           opt = false;
           arity = 1;
           partial = false;
           loc = Location.none;
           custom_error_msg = None
         })
  in
  let s = snapshot () in
  let set = Result.is_ok (Zero_alloc.sub v check) in
  let show v =
    match Zero_alloc.get v with
    | Default_zero_alloc -> "default"
    | Check _ -> "check"
    | Assume _ -> "assume"
    | Ignore_assert_all -> "ignore"
  in
  Printf.printf "zero-alloc variable constrained: %b, %s" set (show v);
  backtrack ~cleanup_abbrev:ignore s;
  Printf.printf ", after backtracking: %s\n" (show v)
