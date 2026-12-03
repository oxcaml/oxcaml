(* TEST
 flags += " -w -53";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-zero-alloc/duplicated_attribute.ml, an expect test. *)

(* A [zero_alloc] attribute on a [let] binding is moved onto the function it
   binds. If the function already has one, the attribute on the [let] wins
   and warning 54 names it. *)

let[@zero_alloc] f = fun[@zero_alloc] x -> x
[%%expect.warn {|
File "_", line 1, characters 21-44:
Warning 54 [duplicated-attribute]: the assert_zero_alloc attribute is used more than once
  on this expression
File "_", line 1, characters 26-36:
Warning 199 [unchecked-zero-alloc-attribute]: the zero_alloc attribute cannot be checked.
  The function it is attached to was optimized away.
  You can try to mark this function as [@inline never]
  or move the attribute to the relevant callers of this function.
|}]
[%%expect.type {|
val f : 'a -> 'a [@@zero_alloc]
|}]


let[@zero_alloc strict] f = fun[@zero_alloc] x -> x
[%%expect.warn {|
File "_", line 1, characters 28-51:
Warning 54 [duplicated-attribute]: the assert_zero_alloc strict attribute is used more than once
  on this expression
File "_", line 1, characters 33-43:
Warning 199 [unchecked-zero-alloc-attribute]: the zero_alloc attribute cannot be checked.
  The function it is attached to was optimized away.
  You can try to mark this function as [@inline never]
  or move the attribute to the relevant callers of this function.
|}]
[%%expect.type {|
val f : 'a -> 'a [@@zero_alloc strict]
|}]


let[@zero_alloc assume] f = fun[@zero_alloc] x -> x
[%%expect.warn {|
File "_", line 1, characters 28-51:
Warning 54 [duplicated-attribute]: the assume_zero_alloc attribute is used more than once
  on this expression
File "_", line 1, characters 33-43:
Warning 199 [unchecked-zero-alloc-attribute]: the zero_alloc attribute cannot be checked.
  The function it is attached to was optimized away.
  You can try to mark this function as [@inline never]
  or move the attribute to the relevant callers of this function.
|}]
[%%expect.type {|
val f : 'a -> 'a [@@zero_alloc]
|}]


let[@zero_alloc assume strict] f = fun[@zero_alloc] x -> x
[%%expect.warn {|
File "_", line 1, characters 35-58:
Warning 54 [duplicated-attribute]: the assume_zero_alloc strict attribute is used more than once
  on this expression
File "_", line 1, characters 40-50:
Warning 199 [unchecked-zero-alloc-attribute]: the zero_alloc attribute cannot be checked.
  The function it is attached to was optimized away.
  You can try to mark this function as [@inline never]
  or move the attribute to the relevant callers of this function.
|}]
[%%expect.type {|
val f : 'a -> 'a [@@zero_alloc strict]
|}]


let[@zero_alloc ignore] f = fun[@zero_alloc] x -> x
[%%expect.warn {|
File "_", line 1, characters 28-51:
Warning 54 [duplicated-attribute]: the ignore_zero_alloc attribute is used more than once
  on this expression
File "_", line 1, characters 33-43:
Warning 199 [unchecked-zero-alloc-attribute]: the zero_alloc attribute cannot be checked.
  The function it is attached to was optimized away.
  You can try to mark this function as [@inline never]
  or move the attribute to the relevant callers of this function.
|}]
[%%expect.type {|
val f : 'a -> 'a
|}]

