(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-objects/self_coercion_with_parameters.ml, an expect test. *)

(* A coercion of self to the type of its class: the class type [#c] of self
   must be a subtype of [c], for the same parameters. *)

class ['a] c = object (self)
  method m : 'a -> unit = fun _ -> ()
  method n = (self :> 'a c)
end
[%%expect.type {|
class ['a] c : object method m : 'a -> unit method n : 'a c end
|}]

