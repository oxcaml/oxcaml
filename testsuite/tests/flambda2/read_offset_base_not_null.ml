(* TEST
 compile_only = "true";
 flambda2;
 setup-ocamlopt.byte-build-env;
 ocamlopt.byte with dump-simplify;
 check-fexpr-dump;
*)

[@@@ocaml.flambda_o3]

(* [%unsafe_get_ptr_imm] can read memory outside the OCaml heap, if the base is
   null. Simplify should mark the read as immutable only if it can show that the
   base is not null. *)

type t =
  { mutable x : int;
    y : int
  }

external of_parts
  : ('a : value_or_null) ('b : any).
  #('a * ('a, 'b) idx_imm) -> 'b addr_imm
  = "%identity"

external get : ('a : any). 'a addr_imm -> 'a = "%unsafe_get_ptr_imm"
[@@layout_poly]

(* The base is [t], which cannot be null: immutable. *)
let base_not_null (t : t) = get (of_parts #(t, (.y)))

(* Nothing is known about the base: [imm_if_base_not_null]. *)
let base_unknown (a : int addr_imm) = get a
