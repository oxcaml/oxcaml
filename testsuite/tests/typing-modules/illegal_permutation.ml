(* TEST
 oxpect;
*)
class type ct = object end
module type s = sig type a val one:int type b class two:ct type c type exn+=Three type d end
module type c12 = sig type a class two:ct type b val one:int type c type exn+=Three type d end
module type c123 = sig type a type exn+=Three type b class two:ct type c val one:int type d end

module type expected = sig module type x = s end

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
[%%expect.type {|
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
[%%expect.type {|
|}]


module Far: sig
  module type x = sig
    val a:int
    val b: int
    val c: int
    val d: int
    val e:int
  end
end = struct
  module type x = sig
    val a:int
    val b:int
    val e:int
    val d:int
    val c:int
  end
end
[%%expect.error {|
File "_", lines 8-16, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig
           module type x =
             sig
               val a : int
               val b : int
               val e : int
               val d : int
               val c : int
             end
         end
       is not included in
         sig
           module type x =
             sig
               val a : int
               val b : int
               val c : int
               val d : int
               val e : int
             end
         end
       Module type declarations do not match:
         module type x =
           sig
             val a : int
             val b : int
             val e : int
             val d : int
             val c : int
           end
       does not match
         module type x =
           sig
             val a : int
             val b : int
             val c : int
             val d : int
             val e : int
           end
       At position module type x = <here>
       Illegal permutation of runtime components in a module type.
         For example,
         the value e and the value c are not in the same order
         in the expected and actual module types.
|}]
[%%expect.type {|
|}]

module Confusing: sig
  module type x= sig
    class x:ct
    val x:int
  end
end = struct
  module type x= sig
    val x:int
    class x:ct
  end
end
[%%expect.error {|
File "_", lines 5-10, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig module type x = sig val x : int class x : ct end end
       is not included in
         sig module type x = sig class x : ct val x : int end end
       Module type declarations do not match:
         module type x = sig val x : int class x : ct end
       does not match
         module type x = sig class x : ct val x : int end
       At position module type x = <here>
       Illegal permutation of runtime components in a module type.
         For example,
         the value x and the class x are not in the same order
         in the expected and actual module types.
|}]
[%%expect.type {|
|}]

module MT: sig
  module type a = sig
    module type b = sig
      val x:int
      val y:int
    end
  end
end = struct
  module type a = sig
    module type b = sig
      val y:int
      val x:int
    end
  end
end
[%%expect.error {|
File "_", lines 7-14, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig
           module type a =
             sig module type b = sig val y : int val x : int end end
         end
       is not included in
         sig
           module type a =
             sig module type b = sig val x : int val y : int end end
         end
       Module type declarations do not match:
         module type a =
           sig module type b = sig val y : int val x : int end end
       does not match
         module type a =
           sig module type b = sig val x : int val y : int end end
       At position module type a = <here>
       Module types do not match:
         sig module type b = sig val y : int val x : int end end
       is not equal to
         sig module type b = sig val x : int val y : int end end
       At position module type a = <here>
       Module type declarations do not match:
         module type b = sig val y : int val x : int end
       does not match
         module type b = sig val x : int val y : int end
       At position module type a = sig module type b = <here> end
       Illegal permutation of runtime components in a module type.
         For example,
         the value y and the value x are not in the same order
         in the expected and actual module types.
|}]
[%%expect.type {|
|}]

class type ct = object end
module Classes: sig
  module type x = sig
    class a: ct
    class b: ct
  end
end = struct
  module type x = sig
    class b: ct
    class a: ct
  end
end
[%%expect.error {|
File "_", lines 5-10, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig module type x = sig class b : ct class a : ct end end
       is not included in
         sig module type x = sig class a : ct class b : ct end end
       Module type declarations do not match:
         module type x = sig class b : ct class a : ct end
       does not match
         module type x = sig class a : ct class b : ct end
       At position module type x = <here>
       Illegal permutation of runtime components in a module type.
         For example,
         the class b and the class a are not in the same order
         in the expected and actual module types.
|}]
[%%expect.type {|
|}]

module Ext: sig
  module type x = sig
    type exn+=A
    type exn+=B
  end
end = struct
  module type x = sig
    type exn+=B
    type exn+=A
  end
end
[%%expect.error {|
File "_", lines 5-10, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig module type x = sig type exn += B type exn += A end end
       is not included in
         sig module type x = sig type exn += A type exn += B end end
       Module type declarations do not match:
         module type x = sig type exn += B type exn += A end
       does not match
         module type x = sig type exn += A type exn += B end
       At position module type x = <here>
       Illegal permutation of runtime components in a module type.
         For example,
         the exception B and the exception A are not in the same order
         in the expected and actual module types.
|}]
[%%expect.type {|
|}]


module type w = sig
  module One:s
  module Two:s
end

module type w21 = sig
  module Two:s
  module One:s
end

module type wOne21 = sig
  module One:c12
  module Two:s
end

module C: sig module type x = w end = struct module type x = w21 end
[%%expect.error {|
File "_", line 1, characters 38-68:
Error: Signature mismatch:
       Modules do not match:
         sig module type x = w21 end
       is not included in
         sig module type x = w end
       Module type declarations do not match:
         module type x = w21
       does not match
         module type x = w
       At position module type x = <here>
       Illegal permutation of runtime components in a module type.
         For example,
         the module Two and the module One are not in the same order
         in the expected and actual module types.
|}]
[%%expect.type {|
|}]

module D: sig module type x = w end = struct module type x = wOne21 end
[%%expect.error {|
File "_", line 1, characters 38-71:
Error: Signature mismatch:
       Modules do not match:
         sig module type x = wOne21 end
       is not included in
         sig module type x = w end
       Module type declarations do not match:
         module type x = wOne21
       does not match
         module type x = w
       At position module type x = <here>
       Illegal permutation of runtime components in a module type.
         For example, in module One,
         the class two and the value one are not in the same order
         in the expected and actual module types.
|}]
[%%expect.type {|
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
[%%expect.type {|
|}]

module F2: sig module type x = functor(X:s) -> s end =
struct
  module type x = functor(X:s) -> c12
end
[%%expect.error {|
File "_", lines 1-3, characters 0-3:
Error: Signature mismatch:
       Modules do not match:
         sig module type x = functor (X : s) -> c12 end
       is not included in
         sig module type x = functor (X : s) -> s end
       Module type declarations do not match:
         module type x = functor (X : s) -> c12
       does not match
         module type x = functor (X : s) -> s
       At position module type x = <here>
       Illegal permutation of runtime components in a module type.
         For example, at position (X) -> <here>,
         the class two and the value one are not in the same order
         in the expected and actual module types.
|}]
[%%expect.type {|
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
       Modules do not match:
         sig
           module type x =
             sig
               module A :
                 sig
                   module B :
                     sig
                       module C :
                         functor (X : sig end) (Y : sig end)
                           (Z : sig ... end) -> sig end
                     end
                 end
             end
         end
       is not included in
         sig
           module type x =
             sig
               module A :
                 sig
                   module B :
                     sig
                       module C :
                         functor (X : sig end) (Y : sig end)
                           (Z : sig ... end) -> sig end
                     end
                 end
             end
         end
       Module type declarations do not match:
         module type x =
           sig
             module A :
               sig
                 module B :
                   sig
                     module C :
                       functor (X : sig end) (Y : sig end)
                         (Z : sig module D : sig ... end end) -> sig end
                   end
               end
           end
       does not match
         module type x =
           sig
             module A :
               sig
                 module B :
                   sig
                     module C :
                       functor (X : sig end) (Y : sig end)
                         (Z : sig module D : sig ... end end) -> sig end
                   end
               end
           end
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
[%%expect.type {|
|}]
