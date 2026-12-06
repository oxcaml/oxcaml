(* TEST
 ocamlrunparam = "b=0";
 flags = "";
 setup-ocamlopt.opt-build-env;
 compile_only = "true";
 ocamlopt_opt_exit_status = "2";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* From testsuite/tests/typing-jkind-bounds/gadt_ikinds.ml (expect test): an
   item of it that reaches code that no other test in stage 1 reaches, compiled
   with ocamlopt.opt, as oxpect can't run it: the compiler fails after type
   checking it (Abstract kind with [with]: value mod portable with Arg1.t2). *)

(***********************************************************************)
(* This test is about trying to avoid inconsistent contexts.
   See
   https://github.com/oxcaml/oxcaml/pull/3284#discussion_r1920019049
*)
module type S = sig
  type t1
  type t2
end

type (_ : any, _ : any) eq =
  Refl : ('a : any). ('a, 'a) eq

let use_portable (_ : _ @ portable) = ()

module F (X : S) = struct
  type t3 : value mod portable with X.t1
  type t4 : value mod portable with X.t2
end

module Arg1 = struct
  type t1 = int -> int
  type t2 = string
end

module M1 = F(Arg1)

let f (witness : (M1.t3, M1.t4) eq)
      (t3 : M1.t3 @ nonportable) (t4 : M1.t4 @ nonportable) =
  match witness with
  | Refl ->
    use_portable t3;
    use_portable t4
