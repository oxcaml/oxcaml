(* TEST
 flags += " -w -53";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-zero-alloc/signature_inclusion.ml, an expect test. *)

(* How a function's [zero_alloc] annotation is checked against the one in a
   signature. *)

(* An implementation that is [zero_alloc] for full applications only doesn't
   satisfy a signature that requires it for partial applications too. *)
module M : sig
  val f : int -> int -> int [@@zero_alloc partial]
end = struct
  let[@zero_alloc] f x y = x + y
end
[%%expect.warn {|
File "_", line 3, characters 7-17:
Warning 199 [unchecked-zero-alloc-attribute]: the zero_alloc attribute cannot be checked.
  The function it is attached to was optimized away.
  You can try to mark this function as [@inline never]
  or move the attribute to the relevant callers of this function.
|}]
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig val f : int -> int -> int [@@zero_alloc] end
       is not included in
         sig val f : int -> int -> int [@@zero_alloc partial] end
       Values do not match:
         val f : int -> int -> int [@@zero_alloc]
       is not included in
         val f : int -> int -> int [@@zero_alloc partial]
       zero_alloc partial mismatch:
       The latter requires "partial" but the former does not provide it.
       File "<phrase_0>", line 1, characters 2-50: Expected declaration
       File "<phrase_0>", line 3, characters 19-20: Actual declaration
|}]


(* An assumption satisfies a check. *)
module M : sig
  val f : int -> int [@@zero_alloc]
end = struct
  let[@zero_alloc assume] f x = x
end
[%%expect.type {|
module M : sig val f : int -> int [@@zero_alloc] end
|}]


(* An unannotated function takes the annotation of the signature, if its
   arity allows: a partial annotation applies to fewer arguments than the
   function takes. *)
module M : sig
  val f : int -> int -> int [@@zero_alloc partial arity 1]
end = struct
  let f x y = x + y
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig val f : int -> int -> int end
       is not included in
         sig val f : int -> int -> int [@@zero_alloc partial arity 1] end
       Values do not match:
         val f : int -> int -> int
       is not included in
         val f : int -> int -> int [@@zero_alloc partial arity 1]
       zero_alloc arity mismatch:
       When using "zero_alloc" in a signature, the syntactic arity of
       the implementation must match the function type in the interface.
       Here the former is 2 and the latter is 1.
       File "<phrase_2>", line 1, characters 2-58: Expected declaration
       File "<phrase_2>", line 3, characters 6-7: Actual declaration
|}]


(* An unannotated function constrained by several signatures takes all their
   annotations: custom error messages are concatenated. *)
module M = struct let f x = x end
[%%expect.type {|
module M :
  sig
    val f : 'a -> 'a @@ stateless [@@zero_alloc custom_error_message "b"]
  end
|}]
module A : sig val f : int -> int [@@zero_alloc] end = M
[%%expect.type {|
module A : sig val f : int -> int [@@zero_alloc] end
|}]
module B : sig
  val f : int -> int [@@zero_alloc custom_error_message "b"]
end = M
[%%expect.type {|
module B : sig val f : int -> int [@@zero_alloc custom_error_message "b"] end
|}]
module type T = module type of M
[%%expect.type {|
module type T =
  sig
    val f : 'a -> 'a @@ stateless [@@zero_alloc custom_error_message "b"]
  end
|}]


module M = struct let f x = x end
[%%expect.type {|
module M :
  sig
    val f : 'a -> 'a @@ stateless [@@zero_alloc custom_error_message "a\nb"]
  end
|}]
module A : sig
  val f : int -> int [@@zero_alloc custom_error_message "a"]
end = M
[%%expect.type {|
module A : sig val f : int -> int [@@zero_alloc custom_error_message "a"] end
|}]
module B : sig val f : int -> int [@@zero_alloc] end = M
[%%expect.type {|
module B : sig val f : int -> int [@@zero_alloc] end
|}]
module A' : sig
  val f : int -> int [@@zero_alloc custom_error_message "a"]
end = M
[%%expect.type {|
module A' :
  sig val f : int -> int [@@zero_alloc custom_error_message "a"] end
|}]
module B' : sig
  val f : int -> int [@@zero_alloc custom_error_message "b"]
end = M
[%%expect.type {|
module B' :
  sig val f : int -> int [@@zero_alloc custom_error_message "b"] end
|}]
module type T = module type of M
[%%expect.type {|
module type T =
  sig
    val f : 'a -> 'a @@ stateless [@@zero_alloc custom_error_message "a\nb"]
  end
|}]


(* Under [@@@zero_alloc all_opt], functions are checked when optimizing, as
   if annotated [@zero_alloc opt]; values that aren't functions aren't. *)
module M = struct
  [@@@zero_alloc all_opt]
  let f x = x
  let g = fun (type a) -> ((fun x -> x) : a -> a)
  let v = 1
end
[%%expect.type {|
module M :
  sig
    val f : 'a -> 'a @@ stateless [@@zero_alloc opt]
    val g : 'a -> 'a @@ stateless [@@zero_alloc opt]
    val v : int @@ stateless
  end
|}]
module type T = module type of M
[%%expect.type {|
module type T =
  sig
    val f : 'a -> 'a @@ stateless [@@zero_alloc opt]
    val g : 'a -> 'a @@ stateless [@@zero_alloc opt]
    val v : int @@ stateless
  end
|}]

