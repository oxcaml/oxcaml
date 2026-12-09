open Flambda2_cmx
open Flambda2_identifiers
open Flambda2_nominal
open Flambda2_simplify_shared
open Flambda2_to_cmm

(* A vector may be loaded from and stored to an array of values that the GC can
   ignore, whether or not they are all tagged integers, and no other array of
   values. *)
let test comp_unit =
  let dbg = Debuginfo.none in
  let env =
    To_cmm_env.create Exported_offsets.empty Exported_code.empty
      ~trans_prim:To_cmm_primitive.trans_prim
      ~return_continuation:(Continuation.create ())
      ~return_continuation_arity:[] ~exn_continuation:(Continuation.create ())
  in
  let res =
    To_cmm_result.create
      ~module_symbol:(Symbol.manufacture comp_unit "test")
      ~reachable_names:Name_occurrences.empty
  in
  let var name = Cmm.Cvar (Backend_var.create_local name) in
  let arr = var "arr" in
  let index = var "index" in
  let vec = var "vec" in
  let lower name (expr : unit -> To_cmm_env.prim_res) =
    match expr () with
    | (_ : To_cmm_env.extra_info option), (_ : To_cmm_result.t), expr ->
      Format.eprintf "@[<hv 2>%s:@ %a@]@." name Printcmm.expression expr
    | exception Misc.Fatal_error -> Format.eprintf "%s: fatal error@." name
  in
  let load cls () =
    To_cmm_primitive.trans_prim.binary env res dbg
      (Array_load (Values cls, Naked_vec128s, Mutable))
      arr index
  in
  let store cls () =
    To_cmm_primitive.trans_prim.ternary env res dbg
      (Array_set (Values cls, Naked_vec128s))
      arr index vec
  in
  lower "Load from an array of tagged integers" (load Lambda.tagged_int_class);
  lower "Load from an array of tagged integers or nulls"
    (load Lambda.tagged_int_or_null_class);
  lower "Load from an array of any values" (load Lambda.any_value_class);
  lower "Store to an array of tagged integers" (store Lambda.tagged_int_class);
  lower "Store to an array of tagged integers or nulls"
    (store Lambda.tagged_int_or_null_class);
  lower "Store to an array of any values" (store Lambda.any_value_class)

let _ =
  let comp_unit =
    let linkage_name = Compilation_unit.Name.of_string "camlTest" in
    Compilation_unit.create Compilation_unit.Prefix.empty linkage_name
  in
  let unit_info = Unit_info.make_dummy ~input_name:"camlTest" comp_unit in
  Env.set_current_unit unit_info;
  Clflags.unique_ids := false;
  test comp_unit
