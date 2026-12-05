(* Queries on signature items, layouts, row fields and with-bounds that the
   compiler doesn't make, or doesn't make on these inputs. *)

open Types
open Types_test_util

let sort_to_string : signature_item_sort -> string = function
  | Absent_at_runtime -> "none"
  | Unknown _ -> "unknown"
  | Fixed sort -> Format_doc.asprintf "%a" Jkind_types.Sort.format sort

let () =
  section "sort_of_signature_item";
  (* Instance variables and self are values; mutable variables only exist inside
     expressions, never in signatures. *)
  let sg, _ = typecheck "let x = 1" in
  let id, vd, vis =
    match sg with [Sig_value (id, vd, vis)] -> id, vd, vis | _ -> assert false
  in
  let item val_kind = Sig_value (id, { vd with val_kind }, vis) in
  let self_type () = Btype.newgenty (Ttuple [None, Predef.type_int]) in
  let csig =
    { csig_self = self_type ();
      csig_self_row = self_type ();
      csig_vars = Vars.empty;
      csig_meths = Meths.empty
    }
  in
  let sort val_kind = sort_to_string (sort_of_signature_item (item val_kind)) in
  Printf.printf "instance variable: %s\n" (sort (Val_ivar (Immutable, "c")));
  Printf.printf "self: %s\n"
    (sort (Val_self (csig, Self_concrete Meths.empty, Vars.empty, "c")));
  Printf.printf "ancestor: %s\n" (sort (Val_anc (csig, Meths.empty, "c")));
  Printf.printf "mutable variable: %s\n"
    (outcome (fun () ->
         sort
           (Val_mut
              ( Mode.With_regionality.Comonadic.legacy,
                Jkind_types.Sort.of_const Jkind_types.Sort.Const.scannable ))))

let () =
  section "signature items";
  let sg, _ = typecheck "class c = object end kind_ k = value" in
  (* A class binds a value (its constructor); a kind binds none. *)
  Printf.printf "bound value identifiers: %s\n"
    (String.concat ", " (List.map Ident.name (bound_value_identifiers sg)));
  List.iter
    (fun item ->
      match item with
      | Sig_jkind (id, _, _) ->
        Printf.printf "kind %s exported: %b\n" (Ident.name id)
          (item_visibility item = Exported)
      | _ -> ())
    sg

let () =
  section "mixed_block_element_of_const_sort";
  let open Jkind_types.Sort.Const in
  let show sort =
    flush stdout;
    match mixed_block_element_of_const_sort sort with
    | e -> mixed_block_element_to_lowercase_string e
    | exception Misc.Fatal_error -> "fatal error"
  in
  Printf.printf "float64 addressable: %s\n" (show (addressable float64));
  (* Sort variables have no block representation. *)
  Printf.printf "universal variable: %s\n" (show (univar { name = None }));
  Printf.printf "generic variable: %s\n"
    (show (genvar (Jkind_types.Sort.new_genvar ())))

let () =
  section "mixed_block_element_to_lowercase_string";
  (* Element names are spelt as the layouts they store. *)
  List.iter
    (fun (e, expected) ->
      let s = mixed_block_element_to_lowercase_string e in
      if s <> expected then Printf.printf "%s, expected %s\n" s expected)
    [ Scannable Jkind_types.Scannable_axes.max, "scannable";
      Float_boxed, "float";
      Float32, "float32";
      Float64, "float64";
      Bits8, "bits8";
      Bits16, "bits16";
      Bits32, "bits32";
      Bits64, "bits64";
      Vec128, "vec128";
      Vec256, "vec256";
      Vec512, "vec512";
      Mask, "mask";
      Word, "word";
      Untagged_immediate, "untagged_immediate";
      Void, "void";
      Addressable Float64, "float64 addressable" ];
  (* CR-someday: the elements of a product are printed by
     [mixed_block_element_to_string], capitalised. *)
  Printf.printf "product: %s\n"
    (mixed_block_element_to_lowercase_string (Product [| Float64; Bits8 |]))

let () =
  section "With_bounds_types";
  let t1 = Btype.newgenty (Ttuple [None, Predef.type_int]) in
  let t2 = Predef.type_string in
  let info = { With_bounds_type_info.bounds_mask = Axis_lattice.top } in
  let of_list = With_bounds_types.of_list [t1, info] in
  let of_seq = With_bounds_types.of_seq (List.to_seq [t1, info]) in
  let found m t = Option.is_some (With_bounds_types.find_opt t m) in
  Printf.printf "of_list: t1 %b, t2 %b\n" (found of_list t1) (found of_list t2);
  Printf.printf "of_seq: t1 %b, t2 %b\n" (found of_seq t1) (found of_seq t2);
  (* Keys are compared structurally, up to a depth beyond which distinct nodes
     are distinct keys. *)
  let rec lists n =
    if n = 0 then Predef.type_int else Predef.type_list (lists (n - 1))
  in
  let key_found t t' = found (With_bounds_types.of_list [t, info]) t' in
  Printf.printf "lists of depth 3: same key %b\n"
    (key_found (lists 3) (lists 3));
  Printf.printf "lists of depth 60: same key %b\n"
    (key_found (lists 60) (lists 60));
  let poly () = Btype.newgenty (Tpoly (lists 1, [])) in
  Printf.printf "polymorphic types: same key %b\n"
    (key_found (poly ()) (poly ()));
  (* Layout-polymorphic types are compared up to the renaming of their sort
     variables. *)
  let univar () = { Jkind_types.Sort.name = None } in
  let repr n =
    Btype.newgenty (Trepr (Predef.type_int, List.init n (fun _ -> univar ())))
  in
  Printf.printf "layout-polymorphic types: same key %b\n"
    (key_found (repr 1) (repr 1));
  Printf.printf "with different numbers of sort variables: same key %b\n"
    (key_found (repr 1) (repr 2));
  Printf.printf "and a type constructor: same key %b\n"
    (key_found (repr 1) Predef.type_int)

let () =
  section "Lpoly";
  Printf.printf "get_exn on a pending value: %s\n"
    (outcome (fun () -> Lpoly.get_exn (Lpoly.pending ~loc:Location.none)))
