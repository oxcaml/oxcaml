(* Laws of [Tast_mapper], checked on every sample program, seen through
   [Untypeast]. The default mapper rebuilds the tree it is given, and it reaches
   every expression and pattern: a mapper that increments the integer constants
   of expressions and patterns gives the same program as incrementing them in
   the untyped program. Only failures are printed. *)

open Typedtree_samples
open Typedtree

let default = Tast_mapper.default

let incr_expr sub e =
  let e = default.expr sub e in
  match e.exp_desc with
  | Texp_constant (Const_int n) ->
    { e with exp_desc = Texp_constant (Const_int (n + 1)) }
  | _ -> e

let incr_pat : type k.
    Tast_mapper.mapper -> k general_pattern -> k general_pattern =
 fun sub p ->
  let p = default.pat sub p in
  match p.pat_desc with
  | Tpat_constant (Const_int n) ->
    { p with pat_desc = Tpat_constant (Const_int (n + 1)) }
  | _ -> p

let incr_typed = { default with expr = incr_expr; pat = incr_pat }

let incr_constant (c : Parsetree.constant) =
  match c.pconst_desc with
  | Pconst_integer (s, None) ->
    { c with
      pconst_desc = Pconst_integer (Int.to_string (int_of_string s + 1), None)
    }
  | _ -> c

let incr_untyped =
  let open Ast_mapper in
  { default_mapper with
    expr =
      (fun sub e ->
        let e = default_mapper.expr sub e in
        match e.pexp_desc with
        | Pexp_constant c ->
          { e with pexp_desc = Pexp_constant (incr_constant c) }
        | _ -> e);
    pat =
      (fun sub p ->
        let p = default_mapper.pat sub p in
        match p.ppat_desc with
        | Ppat_constant c ->
          { p with ppat_desc = Ppat_constant (incr_constant c) }
        | _ -> p)
  }

let law name src expected actual =
  if not (String.equal expected actual)
  then
    Printf.printf "%s: %s\n  expected: %s\n  actual: %s\n" name src expected
      actual

let check sample =
  let src = source sample in
  match sample with
  | Impl _ ->
    let str = type_impl src in
    let print str =
      one_line Pprintast.structure (Untypeast.untype_structure str)
    in
    let untyped = Untypeast.untype_structure str in
    law "identity" src (print str) (print (default.structure default str));
    law "increment" src
      (one_line Pprintast.structure
         (incr_untyped.structure incr_untyped untyped))
      (print (incr_typed.structure incr_typed str))
  | Intf _ ->
    let sg = type_intf src in
    let print sg =
      one_line Pprintast.signature (Untypeast.untype_signature sg)
    in
    let untyped = Untypeast.untype_signature sg in
    law "identity" src (print sg) (print (default.signature default sg));
    law "increment" src
      (one_line Pprintast.signature
         (incr_untyped.signature incr_untyped untyped))
      (print (incr_typed.signature incr_typed sg))

(* Coercions that only [Includecore]'s consistency checks make, and that are
   never in typed trees, are mapped to themselves too. *)
let () =
  if default.module_coercion default Tcoerce_invalid <> Tcoerce_invalid
  then print_endline "identity: Tcoerce_invalid"

let () =
  List.iter
    (fun sample ->
      try check sample with exn -> print_error (source sample) exn)
    samples;
  Printf.printf "checked %d samples\n" (List.length samples)
