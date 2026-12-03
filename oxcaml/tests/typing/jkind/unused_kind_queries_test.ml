(* Exported functions on kinds that the type checker doesn't call (or calls with
   fewer arguments), so no source program tests them. *)

open Jkind_test_util

let env = typecheck "kind_ k"

let () =
  section "get_nullability";
  (* Only the layouts that may be scannable have a nullability. An abstract kind
     may be null. *)
  List.iter
    (fun a ->
      Printf.printf "%s: %s\n" a
        (option Jkind_axis.Nullability.to_string
           (Jkind.get_nullability env (annot env a))))
    [ "any";
      "value";
      "float64";
      "float64 & value";
      "any non_null addressable";
      "bits8 box";
      "k" ]

let () =
  section "sort_of_jkind";
  (* A box is a value. *)
  List.iter
    (fun a ->
      Printf.printf "%s: %s\n" a
        (to_string Jkind.Sort.format
           (Jkind.sort_of_jkind env (Jkind.disallow_right (annot env a)))))
    ["value"; "float64 & bits8"; "bits8 box"]

let () =
  section "of_new_non_float_sort_var";
  (* A new sort variable that excludes [float], defaulted to a value. *)
  let jk, _ = Jkind.of_new_non_float_sort_var ~why:Let_binding ~level:1 in
  Printf.printf "%s\n"
    (option Jkind.Layout.Const.to_string
       (Jkind.get_layout_defaulting_to_scannable env jk))

let () =
  section "Mod_bounds.to_mode_crossing";
  (* For kinds without with-bounds, the mode crossing of the mod-bounds of the
     expanded kind is the mode crossing of the kind. *)
  let crossing c = to_string Mode.Crossing.print c in
  List.iter
    (fun a ->
      let jk = Jkind.fully_expand_aliases env (annot env a) in
      let c =
        crossing (Jkind.Mod_bounds.to_mode_crossing jk.jkind.mod_bounds)
      in
      Printf.printf "%s: crosses %s; agrees with get_mode_crossing: %b\n" a
        (if c = "" then "nothing" else c)
        (c = crossing (Jkind.get_mode_crossing ~context env jk)))
    ["value"; "immutable_data"; "immediate"]

let () =
  section "sub";
  (* [sub] agrees with [sub_or_error]. *)
  List.iter
    (fun (a1, a2) ->
      let sub =
        Jkind.sub ~type_equal ~context env (annot env a1) (annot env a2)
      in
      let sub_or_error =
        Result.is_ok
          (Jkind.sub_or_error ~type_equal ~context env (annot env a1)
             (annot env a2))
      in
      Printf.printf "%s <= %s: %b; agrees with sub_or_error: %b\n" a1 a2 sub
        (sub = sub_or_error))
    ["immediate", "value"; "value", "immediate"]

let () =
  section "sub_jkind_l";
  (* Without [~allow_any_crossing], mod-bounds are checked. *)
  List.iter
    (fun (a1, a2) ->
      Printf.printf "%s <= %s: %b\n" a1 a2
        (Result.is_ok
           (Jkind.sub_jkind_l ~type_equal ~context env
              (Jkind.disallow_right (annot env a1))
              (Jkind.disallow_right (annot env a2)))))
    ["immutable_data", "value"; "value", "immutable_data"]

let () =
  section "sub_jkind_l with with-bounds";
  (* With a context that knows no types, the bounds of a with-bound type are
     unknown. *)
  let immutable_data_with_int =
    Btype.Jkind0.Jkind.add_with_bounds ~modality:Mode.Modality.Const.id
      ~type_expr:Predef.type_int
      (Jkind.Builtin.immutable_data ~why:Boxed)
  in
  List.iter
    (fun (name, context) ->
      Printf.printf "immutable_data with int <= immutable_data, %s: %b\n" name
        (Result.is_ok
           (Jkind.sub_jkind_l ~type_equal ~context env immutable_data_with_int
              (Jkind.Builtin.immutable_data ~why:Boxed))))
    [ "knowing the types", Ctype.mk_jkind_context_always_principal env;
      "knowing no types", context ]
