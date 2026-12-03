(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-modules/illegal_permutation.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)
class type ct = object end
[%%expect.type {|
class type ct = object  end
|}]
module type s = sig type a val one:int type b class two:ct type c type exn+=Three type d end
[%%expect.type {|
module type s =
  sig
    type a
    val one : int
    type b
    class two : ct
    type c
    type exn += Three
    type d
  end
|}]
module type c12 = sig type a class two:ct type b val one:int type c type exn+=Three type d end
[%%expect.type {|
module type c12 =
  sig
    type a
    class two : ct
    type b
    val one : int
    type c
    type exn += Three
    type d
  end
|}]
module type c123 = sig type a type exn+=Three type b class two:ct type c val one:int type d end
[%%expect.type {|
module type c123 =
  sig
    type a
    type exn += Three
    type b
    class two : ct
    type c
    val one : int
    type d
  end
|}]

module type expected = sig module type x = s end
[%%expect.type {|
module type expected = sig module type x = s end
|}]

module A: expected = struct module type x = c12 end
[%%expect.error {|
File "_", line 1, characters 21-51:
Error: Signature mismatch:
       Modules do not match:
         sig module type x = c12 end
       is not included in
         expected
       Module type declarations do not match:
         module type x = c12
       does not match
         module type x = s
       At position module type x = <here>
       Illegal permutation of runtime components in a module type.
         For example,
         the class two and the value one are not in the same order
         in the expected and actual module types.
|}]


module B: expected = struct module type x = c123 end
[%%expect.error {|
File "_", line 1, characters 21-52:
Error: Signature mismatch:
       Modules do not match:
         sig module type x = c123 end
       is not included in
         expected
       Module type declarations do not match:
         module type x = c123
       does not match
         module type x = s
       At position module type x = <here>
       Illegal permutation of runtime components in a module type.
         For example,
         the exception Three and the value one are not in the same order
         in the expected and actual module types.
|}]



module F1: sig module type x = functor(X:s) -> s end =
struct
  module type x = functor(X:c12) -> s
end
[%%expect.error {|
File "_", lines 1-3, characters 0-3:
Error: Signature mismatch:
       Modules do not match:
         sig module type x = functor (X : c12) -> s end
       is not included in
         sig module type x = functor (X : s) -> s end
       Module type declarations do not match:
         module type x = functor (X : c12) -> s
       does not match
         module type x = functor (X : s) -> s
       At position module type x = <here>
       Illegal permutation of runtime components in a module type.
         For example, at position (X : <here>) -> ...,
         the class two and the value one are not in the same order
         in the expected and actual module types.
|}]


module Nested: sig
  module type x = sig
    module A: sig
      module B: sig
        module C: functor(X:sig end)(Y:sig end)
          (Z:
           sig
             module D: sig
               module E: sig
                 module F:functor(X:sig end)
                   (Arg:sig
                      val one:int
                      val two:int
                    end) -> sig end
               end
             end
           end)
          -> sig end
      end
    end
  end
end=struct
  module type x = sig
    module A: sig
      module B: sig
        module C: functor(X:sig end)(Y:sig end)
          (Z:
           sig
             module D: sig
               module E: sig
                 module F:functor(X:sig end)
                   (Arg:sig
                      val two:int
                      val one:int
                    end) -> sig end
               end
             end
           end)
          -> sig end
      end
    end
  end
end
[%%expect.error {|
File "_", lines 21-42, characters 4-3:
Error: Signature mismatch:
       ...
       ...
       At position module type x = <here>
       Illegal permutation of runtime components in a module type.
         For example,
         at position
           module A :
             sig
               module B :
                 sig
                   module C(X)(Y)(Z :
                     sig
                       module D :
                         sig
                           module E : sig module F(X)(Arg : <here>) : ... end
                         end
                     end) : ...
                 end
             end,
         the value two and the value one are not in the same order
         in the expected and actual module types.
|}]

