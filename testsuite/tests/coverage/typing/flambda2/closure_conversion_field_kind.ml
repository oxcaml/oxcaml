(* TEST
 flags = "-dflambda-invariants -dcmm-invariants -dcfg-invariants -Oclassic -O3";
 setup-ocamlopt.opt-build-env;
 compile_only = "true";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* From testsuite/tests/flambda2/closure_conversion_field_kind.ml: the items
   of it that reach code in typing/ that no other coverage test reaches,
   compiled with ocamlopt.opt. *)

module Inline_record = struct
  type t =
    | A of { x : int32_u; y : float# }
    | B of { a : int; b : string }

  let f () =
    let (B r) = A { x = #0l; y = #0.1 } in
    String.length r.b

  let[@inline never] unknown_field y =
    let (B r) = A { x = #0l; y } in
    String.length r.b

  let compatible () =
    match B { a = 1; b = "abc" } with
    | B r -> String.length r.b
    | A _ -> 0
end
