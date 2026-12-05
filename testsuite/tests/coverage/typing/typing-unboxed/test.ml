(* TEST
 flags = "-strict-sequence";
 flags += " -w -53";
 oxpect;
*)

(* From testsuite/tests/typing-unboxed/test.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(* Bad: attributes not reported in the interface *)
module Bad1 : sig
  external f : int -> int = "f" "f_nat"
end = struct
  external f : int -> (int [@untagged]) = "f" "f_nat"
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig external f : int -> (int [@untagged]) = "f" "f_nat" end
       is not included in
         sig external f : int -> int = "f" "f_nat" end
       Values do not match:
         external f : int -> (int [@untagged]) = "f" "f_nat"
       is not included in
         external f : int -> int = "f" "f_nat"
       The two primitives' results have different representations
       File "<phrase_0>", line 1, characters 2-39: Expected declaration
       File "<phrase_0>", line 3, characters 2-53: Actual declaration
|}]

module Bad4 : sig
  external f : float -> float = "f" "f_nat"
end = struct
  external f : float -> (float [@unboxed]) = "f" "f_nat"
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig external f : float -> (float [@unboxed]) = "f" "f_nat" end
       is not included in
         sig external f : float -> float = "f" "f_nat" end
       Values do not match:
         external f : float -> (float [@unboxed]) = "f" "f_nat"
       is not included in
         external f : float -> float = "f" "f_nat"
       The two primitives' results have different representations
       File "<phrase_1>", line 1, characters 2-43: Expected declaration
       File "<phrase_1>", line 3, characters 2-56: Actual declaration
|}]

module Bad7 : sig
  external f : int -> int = "f" "f_nat"
end = struct
  external f : int -> int = "f" "f_nat" [@@noalloc]
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig external f : int -> int = "f" "f_nat" [@@noalloc] end
       is not included in
         sig external f : int -> int = "f" "f_nat" end
       Values do not match:
         external f : int -> int = "f" "f_nat" [@@noalloc]
       is not included in
         external f : int -> int = "f" "f_nat"
       The first primitive is [@@noalloc] but the second is not
       File "<phrase_2>", line 1, characters 2-39: Expected declaration
       File "<phrase_2>", line 3, characters 2-51: Actual declaration
|}]

(* Bad: attributes in the interface but not in the implementation *)
module Bad8 : sig
  external f : int -> (int [@untagged]) = "f" "f_nat"
end = struct
  external f : int -> int = "f" "f_nat"
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig external f : int -> int = "f" "f_nat" end
       is not included in
         sig external f : int -> (int [@untagged]) = "f" "f_nat" end
       Values do not match:
         external f : int -> int = "f" "f_nat"
       is not included in
         external f : int -> (int [@untagged]) = "f" "f_nat"
       The two primitives' results have different representations
       File "<phrase_3>", line 1, characters 2-53: Expected declaration
       File "<phrase_3>", line 3, characters 2-39: Actual declaration
|}]

module Bad14 : sig
  external f : int -> int = "f" "f_nat" [@@noalloc]
end = struct
  external f : int -> int = "f" "f_nat"
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig external f : int -> int = "f" "f_nat" end
       is not included in
         sig external f : int -> int = "f" "f_nat" [@@noalloc] end
       Values do not match:
         external f : int -> int = "f" "f_nat"
       is not included in
         external f : int -> int = "f" "f_nat" [@@noalloc]
       The second primitive is [@@noalloc] but the first is not
       File "<phrase_4>", line 1, characters 2-51: Expected declaration
       File "<phrase_4>", line 3, characters 2-39: Actual declaration
|}]

(* Bad: claiming something is a primitive when it isn't *)
module Bad15 : sig
  external f : int -> int = "f" "f_nat"
end = struct
  let f x = x + 1
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig val f : int -> int end
       is not included in
         sig external f : int -> int = "f" "f_nat" end
       Values do not match:
         val f : int -> int
       is not included in
         external f : int -> int = "f" "f_nat"
       The implementation is not a primitive.
       File "<phrase_5>", line 1, characters 2-39: Expected declaration
       File "<phrase_5>", line 3, characters 6-7: Actual declaration
|}]

module Bad18 : sig
  external f : int -> int = "f" "f_nat"
end = struct
  external f : int -> int = "f" "gg_nat"
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig external f : int -> int = "f" "gg_nat" end
       is not included in
         sig external f : int -> int = "f" "f_nat" end
       Values do not match:
         external f : int -> int = "f" "gg_nat"
       is not included in
         external f : int -> int = "f" "f_nat"
       The native names of the primitives are not the same
       File "<phrase_6>", line 1, characters 2-39: Expected declaration
       File "<phrase_6>", line 3, characters 2-40: Actual declaration
|}]

(* Bad: mismatched arities *)

(* NB: The compiler checks primitive arities *syntactically*, based on the
   number of arrows it sees.  Thus, hiding function types behind type synonyms
   will produce an error about the primitive arities not matching, even when the
   types agree. *)
module Bad20 : sig
  type int_int := int -> int
  external f : int -> int_int = "f" "f_nat"
end = struct
  external f : int -> int -> int = "f" "f_nat"
end
[%%expect.error {|
File "_", lines 3-5, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig external f : int -> int -> int = "f" "f_nat" end
       is not included in
         sig external f : int -> int -> int = "f" "f_nat" end
       Values do not match:
         external f : int -> int -> int = "f" "f_nat"
       is not included in
         external f : int -> int -> int = "f" "f_nat"
       The syntactic arities of these primitives were not the same.
       (They must have the same number of arrows present in the source.)
       File "<phrase_7>", line 2, characters 2-43: Expected declaration
       File "<phrase_7>", line 4, characters 2-46: Actual declaration
|}]

(* This will fail with a *type* error, instead of an arity mismatch *)
module Bad22 : sig
  external f : int -> int = "f" "f_nat"
end = struct
  external f : int -> int -> int = "f" "f_nat"
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig external f : int -> int -> int = "f" "f_nat" end
       is not included in
         sig external f : int -> int = "f" "f_nat" end
       Values do not match:
         external f : int -> int -> int = "f" "f_nat"
       is not included in
         external f : int -> int = "f" "f_nat"
       The type int -> int -> int is not compatible with the type int -> int
       Type int -> int is not compatible with type int
       File "<phrase_8>", line 1, characters 2-39: Expected declaration
       File "<phrase_8>", line 3, characters 2-46: Actual declaration
|}]

(* Bad: unboxing the function type *)
external i : int -> float [@unboxed] = "i" "i_nat"
[%%expect.error {|
File "_", line 1, characters 13-25:
Error: Don't know how to unbox this type.
       Only float, int8, int16, int32, int64, nativeint, vector primitives, and
       the corresponding unboxed types can be marked unboxed.
|}]

(* Bad: unboxing a "deep" sub-type. *)
external j : int -> (float [@unboxed]) * float = "j" "j_nat"
[%%expect.error {|
File "_", line 1, characters 21-26:
Error: The attribute @unboxed should be attached to
       a direct argument or result of the primitive,
       it should not occur deeply into its type.
|}]

(* Bad: old style annotations + new style attributes *)
external l : float -> float = "l" "l_nat" "float" [@@unboxed]
[%%expect.error {|
File "_", line 1, characters 0-61:
Error: Cannot use float in conjunction with [@unboxed]/[@untagged].
|}]

external n : float -> float = "n" "noalloc" [@@noalloc]
[%%expect.error {|
File "_", line 1, characters 0-55:
Error: Cannot use noalloc in conjunction with [@@noalloc].
|}]

(* Warnings: unboxed / untagged without any native implementation *)
external o : (float[@unboxed]) -> float = "o"
[%%expect.error {|
File "_", line 1, characters 0-45:
Error: The native code version of the primitive is mandatory
       when attributes [@untagged] or [@unboxed] are present.
|}]

(* PR#7424 *)
type 'a b = B of 'a b b [@@unboxed]
[%%expect.error {|
File "_", line 1, characters 0-35:
Error: The definition of b is recursive without boxing:
         'a b contains 'a b b
|}]
