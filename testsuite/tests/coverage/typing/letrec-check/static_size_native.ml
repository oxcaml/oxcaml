(* TEST
 ocamlrunparam = "b=0";
 flags = "-extension-universe alpha ";
 setup-ocamlopt.opt-build-env;
 compile_only = "true";
 ocamlopt_opt_exit_status = "2";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* Ported from Leo White (AI)'s later tests:
   testsuite/tests/letrec-check/static_size.ml (expect test): an item of it that
   reaches code that no other test in stage 1 reaches, compiled with
   ocamlopt.opt, as oxpect can't run it: the compiler fails after type checking
   it (letrec: alias coercion on a module). *)

(* Packed modules have the size of the module. *)
module type T = sig val v : int end
module type F = functor (X : T) -> T
module N = struct let v = 1 end
module App (X : T) = struct let v = X.v end
module Gen () = struct let v = 1 end

(* A structure, also through a local module, or a functor (coerced or not),
   has a known size. *)
let rec x =
  let _ = fun () -> x in
  let module M : T = struct let v = 1 end in
  (module M : T)

(* CR-someday: packing a local alias of an outer module should be rejected
   (the size of [N] is not known), not crash the compiler. *)
let rec x = let _ = fun () -> x in let module M = N in (module M : T)
