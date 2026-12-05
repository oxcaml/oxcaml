(* TEST
 flags = "-extension layouts_alpha -no-ikinds";
 setup-ocamlc.opt-build-env;
 compile_only = "true";
 ocamlc.opt;
 check-ocamlc.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-jkind-bounds/subsumption/saved_out_of_fuel.ml. *)

(* The kinds of these types run out of fuel when normalised (see [fuel.ml]),
   and are saved in the interface as such. *)
type ('a : any) my_list = 'a list = [] | ( :: ) of 'a * 'a my_list
type t = int list my_list list my_list list my_list list my_list list my_list list my_list list
type 'a u = 'a list list list list list list list list list list list list list
type r = { f : int list list list list list list list list list list list list list }
type v = Foo of int list list list list list list list list list list list list list
type 'a w = { g : 'a list list list list list list list list list list list list list }
