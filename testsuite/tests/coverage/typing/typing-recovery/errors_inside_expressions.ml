(* TEST
   flags = " -typing-recovery";
   ocamlc_opt_exit_status = "2";
   setup-ocamlc.opt-build-env;
   compile_only = "true";
   ocamlc.opt;
   check-ocamlc.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-recovery/errors_inside_expressions.ml. *)

(* With typing recovery, an erroneous subexpression is replaced by one of
   any type, and typing goes on with the rest of the expression, so that
   its other errors are reported too. *)

(* An application of a non-function, then an error in its argument. *)
let _ = fun (g : int) -> g (1 + "a")

(* A function where a non-function is expected. *)
let _ : int = fun x -> x
let _ : int = function x -> x
let _ : int = fun (type a) (x : a) -> x

(* A call of an undefined method, used as an int. *)
let _ = fun (o : < m : int >) -> o#n + "a"

(* A record with an unknown field. *)
let _ = { unbound_field = 1 } + "a"

(* A pattern of the wrong type. *)
type t = { a : int }
let _ = fun (r : t) -> match r with { a = "x" } -> 1 + "a"

(* The errors in the body of a local open of an unbound module are not
   reported, as they may come from the missing module. *)
let _ = let open Unbound in 1 + "a"
let _ = Unbound.(1 + "a")
