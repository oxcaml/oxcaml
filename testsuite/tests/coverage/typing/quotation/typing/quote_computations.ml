(* TEST
 flags = "-extension runtime_metaprogramming -syntax-quotations";
 readonly_files = "quote_computations_lib.ml";
 setup-ocamlc.opt-build-env;
 module = "quote_computations_lib.ml";
 ocamlc.opt;
 module = "quote_computations.ml";
 flags += " -typing-recovery";
 ocamlc_opt_exit_status = "2";
 ocamlc.opt;
 check-ocamlc.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/quotation/typing/quote_computations.ml. *)

(* The quote of a computation is [once], as evaluating its splice twice
   would duplicate the computation's effects; the quote of a syntactic
   value is not. With typing recovery, every error is reported. *)

open Quote_computations_lib

let twice q = (q, q)

(* Values. *)
let f () = twice <[ #() ]>
let f () = twice <[ #true ]>
let f () = twice <[ `A ]>
let f () = twice <[ { contents = 1 } ]>
let f () = twice <[ #{ ua = 1; ub = 2 } ]>
let f () = twice <[ #{ ua = 1; ub = 2 }.#ua ]>

(* Computations: errors. *)
let f () = twice <[ print_endline "a" ]>
let f () = twice <[ { Lexing.dummy_pos with pos_lnum = 1 } ]>
let f () = twice <[ #{ #{ ua = 1; ub = 2 } with ua = 3 } ]>
