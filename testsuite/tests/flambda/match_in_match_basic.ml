(* TEST
 compile_only = "true";
 flambda2;
 flags += "-flambda2-match-in-match";
 setup-ocamlopt.byte-build-env;
 ocamlopt.byte with dump-simplify;
 check-fexpr-dump;
*)

[@@@ocaml.flambda_o3]

(* match-in-match on booleans 

   CR bclement: this currently does not work because the switch is translated
   to an `if` before reaching flambda.
 *)

let f_bool x =
  let y = if x then false else true in
  if y then false else true

(* match-in-match on non-boolean immediates *)

type imms = I0 | I1 | I2

let f_imms x =
  let y = match x with I0 -> I1 | I1 -> I2 | I2 -> I0 in
  match y with I0 -> I1 | I1 -> I2 | I2 -> I0

(* match-in-match on %is_int *)

type is_int = Imm | Block of unit

let f_is_int x =
  let y = match x with Imm -> Block () | Block () -> Imm in
  match y with Imm -> Block () | Block () -> Imm

(* match-in-match on %get_tag *)

type get_tag = B0 of unit | B1 of unit | B2 of unit

let f_get_tag x =
  let y = match x with B0 () -> B1 () | B1 () -> B2 () | B2 () -> B0 () in
  match y with B0 () -> B1 () | B1 () -> B2 () | B2 () -> B0 ()

(* match-in-match on arbitrary variant *)

type variant = Imm0 | Imm1 | Imm2 | Block0 of unit | Block1 of unit | Block2 of unit

let f_variant x =
  let y =
    match x with
    | Imm0 -> Imm1
    | Imm1 -> Imm2
    | Imm2 -> Imm0
    | Block0 () -> Block1 ()
    | Block1 () -> Block2 ()
    | Block2 () -> Block0 ()
  in
  match y with
  | Imm0 -> Imm1
  | Imm1 -> Imm2
  | Imm2 -> Imm0
  | Block0 () -> Block1 ()
  | Block1 () -> Block2 ()
  | Block2 () -> Block0 ()
