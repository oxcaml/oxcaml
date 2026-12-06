(* Parts of [Typedtree]'s interface on arguments that the compiler never passes:
   misuses of unique barriers, held locks, sorts of labels whose representation
   is not known yet, and pattern traversals that the compiler doesn't use on
   aliases. Fatal errors are reported as such. *)

let () = ignore Printtyp.type_expr

let attempt name f =
  match f () with
  | s -> Printf.printf "%s: %s\n%!" name s
  | exception Misc.Fatal_error -> Printf.printf "%s: fatal error\n%!" name
  | exception Assert_failure _ -> Printf.printf "%s: assertion failure\n%!" name

let () =
  let open Typedtree.Unique_barrier in
  attempt "upper bound before enabling" (fun () ->
      add_upper_bound Mode.Uniqueness.(disallow_left legacy) (not_computed ());
      "ok");
  attempt "enabling twice" (fun () ->
      let b = not_computed () in
      enable b;
      enable b;
      "ok")

let () =
  attempt "mode with held locks" (fun () ->
      let mode, _ = Typedtree.min_mode_with_locks in
      ignore
        (Typedtree.mode_without_locks_exn
           (mode, Some (Env.locks_empty, Longident.Lident "x", Location.none)));
      "ok")

let typecheck src =
  let lexbuf = Lexing.from_string src in
  Location.init lexbuf "test.ml";
  let str = Parse.implementation lexbuf in
  let tstr, _, _, _, _, env =
    Typemod.type_structure (Lazy.force Env.initial) str
  in
  tstr, env

let () =
  let _, env = typecheck "type r = { a : int } type u = #{ b : int }" in
  let a = Env.find_label_by_name Legacy (Longident.Lident "a") env in
  let b = Env.find_label_by_name Unboxed_product (Longident.Lident "b") env in
  let record_sort = Jkind.Sort.of_const (Jkind.Sort.Const.base Scannable) in
  let legacy name repres =
    attempt name (fun () ->
        ignore
          (Typedtree.label_sort Legacy { a with lbl_sort = None } repres
             ~record_sort);
        "ok")
  in
  let unboxed name repres =
    attempt name (fun () ->
        ignore
          (Typedtree.label_sort Unboxed_product { b with lbl_sort = None }
             repres ~record_sort);
        "ok")
  in
  legacy "boxed label without a sort" Record_boxed;
  legacy "undetermined record" Record_undetermined;
  legacy "all-void constructor"
    (Record_inlined
       ( Ordinary { src_index = 0; runtime_tag = 0 },
         Constructor_immediate_all_void,
         Variant_extensible ));
  legacy "dummy record"
    (Record_dummy { represent_as_float_array = false; flatten_floats = false });
  unboxed "unboxed label without a sort" Record_unboxed_product;
  unboxed "undetermined unboxed record" Record_unboxed_product_undetermined

let () =
  let tstr, _ = typecheck "let (_ as y) = 1" in
  match tstr.str_items with
  | [{ str_desc = Tstr_value (_, [vb]); _ }] ->
    let name (p : Typedtree.pattern) =
      match p.pat_desc with
      | Tpat_alias _ -> "alias"
      | Tpat_any -> "any"
      | _ -> "other"
    in
    (* Mapping over the subpatterns of an alias keeps the alias. *)
    let mapped =
      Typedtree.shallow_map_pattern_desc { f = (fun p -> p) } vb.vb_pat.pat_desc
    in
    Printf.printf "shallow map of an alias: %s\n"
      (name { vb.vb_pat with pat_desc = mapped });
    (* Renaming without a new name for the alias drops it. *)
    Printf.printf "alpha_pat without a new name: %s\n"
      (name (Typedtree.alpha_pat [] vb.vb_pat))
  | _ -> assert false
