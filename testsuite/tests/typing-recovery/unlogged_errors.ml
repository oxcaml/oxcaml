(* TEST
   flags = " -typing-recovery";
   ocamlc_byte_exit_status = "0";
   setup-ocamlc.byte-build-env;
   compile_only = "true";
   ocamlc.byte;
   check-ocamlc.byte-output;
*)

module M = struct
  type t = { a : int }
  type c = C | D
end

type _ g = A : int g | B : string g

(* Regression test for oxcaml/oxcaml#8741: Unlogged errors (label/constructor
   found via expected type, or rejected GADT counter-example) shouldn't
   spuriously set the error monitor. *)

let non_unit_statement (r : M.t) = r.a; ()

let nonreturning_statement (r : M.t) = exit r.a; ()

let redundant_case (x : M.c) = match x with C -> 1 | C -> 2 | D -> 3

let unrefuted_case (v : int g) = match v with A -> .
