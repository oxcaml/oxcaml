(* TEST
 setup-ocamlopt.opt-build-env;
 module = "roundtrip.ml";
 flags = "-extension laws -allow-laws -i";
 compiler_output2 = "roundtrip.mli";
 ocamlopt.opt;
 flags = "-extension laws -allow-laws";
 compiler_output2 = "compiler-output";
 module = "roundtrip.mli";
 ocamlopt.opt;
 module = "roundtrip.ml";
 ocamlopt.opt;
*)

(* This file acts as a test for the specification printing in types. Concretely,
   this file is compiled against the interface obtained by compiling with [-i].
   Inclusion then compares each printed law with the original. This check does
   not work for all possible laws, because there can be subtle differences in
   types. It is nevertheless a useful test of the printing functionality,
   ensuring for example that we associate correctly when printing and re-parsing
   [x + y >= x]. *)

let f x = x
let g ~a c = a + c
let ( +! ) x y = x + y
module Ops = struct
  let ( + ) = ( + )
  let add = ( + )
end

law_? prefix (x : int) : f (f x) = f x
law_? infix (x : int) (y : int) : x + y >= x && x +! y = y +! x
law_? qualified (x : int) : Ops.( + ) x 1 = Ops.add x 1
law_? negative (x : int) : f (-1) = x implies_ x = -1
law_? labelled (c : int) : g ~a:1 c = g c ~a:1
law_? stdlib (xs : 'a list) : List.length xs >= 0
law_? kinded (x : ('a : immutable_data)) (y : 'a) : f x = f y
law_? \#type (\#method : int) : \#method = \#method
law_? assumptions (x : int) (y : int) : x > 0 implies_ y > 0 implies_ x + y > 0

(* Laws in a submodule and in a module type. *)

module Nested = struct
  let h x = x
  law_? nested (x : int) : h x = x
  module type S = sig
    val k : int -> int
    law_? in_module_type (x : int) : k x = x
  end
end

(* A law with function parameter. *)

law_? parameter (f : int -> int -> int) : f 1 2 = f 2 1

(* Shadowed names of [Stdlib] are printed qualified; local ones are not. *)

module List = struct let length _ = 0 end
let max _ _ = 0
law_? shadowed_module (xs : int list) : Stdlib.List.length xs >= 0
law_? shadowed_value (x : int) : Stdlib.max x 0 >= 0
law_? local_module (xs : int list) : List.length xs = 0
law_? local_value (x : int) : max x 0 = 0
