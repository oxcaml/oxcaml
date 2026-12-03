(* TEST
 flags += "-extension mode_polymorphism_alpha -extension mode_polymorphism_printing";
 oxpect;
*)

(* From testsuite/tests/typing-mode-polymorphism/subsumption.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

module Producer = struct
  let f x y = y
end
[%%expect.type {|
module Producer :
  sig val f : 'a @ [< global] -> 'b @ [< 'm] -> 'b @ [> 'm] @@ stateless end
|}]

(* Without subsumption, the following inclusion is wrongly accepted and the
   partial application of the coerced [f] is miscompiled. curry_mode_subsumption.ml is the
   executable version demonstrating what goes wrong. *)
module Bad_client : module type of Producer = struct
  let f (x @ local) y = y
end
[%%expect.error {|
File "_", lines 1-2, characters 46-3:
Error: Signature mismatch:
       Modules do not match:
         sig val f : 'a @ [> local] -> 'b @ [< 'm] -> 'b @ [> 'm] end
       is not included in
         sig
           val f : 'a @ [< global] -> 'b @ [< 'm] -> 'b @ [> 'm] @@ stateless
         end
       Values do not match:
         val f : 'a @ [> local] -> 'b @ [< 'm] -> 'b @ [> 'm]
       is not included in
         val f : 'a @ [< global] -> 'b @ [< 'm] -> 'b @ [> 'm] @@ stateless
       The type
         'a @ [> past('m) | local] -> 'b @ [< 'n > past('o)] -> 'b @ [> 'n]
       is not compatible with the type
         'a @ [< past('m) & global] -> 'b @ [< 'p & past('o)] -> 'b @ [> 'p]
       The return mode was expected to be global but is local
       File "<phrase_0>", line 1, characters 6-7: Expected declaration
       File "<phrase_1>", line 1, characters 6-7: Actual declaration
|}]
