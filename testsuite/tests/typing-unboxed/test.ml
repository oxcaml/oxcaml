(* TEST
 flags = "-strict-sequence";
 oxpect;
*)
(* CR layouts: Using layout annotations here is not backward-compatible.
   We can delete this when internal ticket 1110 is resolved.
*)


external a : (int [@untagged]) -> unit = "a" "a_nat"
external b : (int32 [@unboxed]) -> unit = "b" "b_nat"
external c : (int64 [@unboxed]) -> unit = "c" "c_nat"
external d : (nativeint [@unboxed]) -> unit = "d" "d_nat"
external e : (float [@unboxed]) -> unit = "e" "e_nat"

type t = private int

external f : (t [@untagged]) -> unit = "f" "f_nat"

module M : sig
  external a : int -> (int [@untagged]) = "a" "a_nat"
  external b : (int [@untagged]) -> int = "b" "b_nat"
end = struct
  external a : int -> (int [@untagged]) = "a" "a_nat"
  external b : (int [@untagged]) -> int = "b" "b_nat"
end;;

[%%expect.type {|
|}]

module Global_attributes = struct
  [@@@ocaml.alert "-deprecated"]

  external a : float -> float = "a" "noalloc" "a_nat" "float"
  external b : float -> float = "b" "noalloc" "b_nat"
  external c : float -> float = "c" "c_nat" "float"
  external d : float -> float = "d" "noalloc"
  external e : float -> float = "e"

  (* Should output a warning: no native implementation provided *)
  external f : (int32 [@unboxed]) -> (int32 [@unboxed]) = "f" "noalloc"
  external g : int32 -> int32 = "g" "g_nat" [@@unboxed] [@@noalloc]

  external h : (int [@untagged]) -> (int [@untagged]) = "h" "h_nat" "noalloc"
  external i : int -> int = "i" "i_nat" [@@untagged] [@@noalloc]
end;;

[%%expect.error {|
File "_", line 10, characters 2-71:
Error: The native code version of the primitive is mandatory
       when attributes [@untagged] or [@unboxed] are present.
|}]
[%%expect.type {|
|}]

module Old_style_warning = struct
  [@@@ocaml.warning "+3"]
  external a : float -> float = "a" "noalloc" "a_nat" "float"
  external b : float -> float = "b" "noalloc" "b_nat"
  external c : float -> float = "c" "c_nat" "float"
  external d : float -> float = "d" "noalloc"
  external e : float -> float = "c" "float"
end;;
[%%expect.warn {|
File "_", line 2, characters 2-61:
Alert deprecated: [@@unboxed] + [@@noalloc] should be used
instead of "float"
File "_", line 3, characters 2-53:
Alert deprecated: [@@noalloc] should be used instead of "noalloc"
File "_", line 4, characters 2-51:
Alert deprecated: [@@unboxed] + [@@noalloc] should be used
instead of "float"
File "_", line 5, characters 2-45:
Alert deprecated: [@@noalloc] should be used instead of "noalloc"
|}]
[%%expect.type {|
|}]

(* Bad: attributes not reported in the interface *)

module Bad1 : sig
  external f : int -> int = "f" "f_nat"
end = struct
  external f : int -> (int [@untagged]) = "f" "f_nat"
end;;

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
       File "<phrase_10>", line 1, characters 2-39: Expected declaration
       File "<phrase_10>", line 3, characters 2-53: Actual declaration
|}]
[%%expect.type {|
|}]

module Bad2 : sig
  external f : int -> int = "f" "f_nat"
end = struct
  external f : (int [@untagged]) -> int = "f" "f_nat"
end;;

[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig external f : (int [@untagged]) -> int = "f" "f_nat" end
       is not included in
         sig external f : int -> int = "f" "f_nat" end
       Values do not match:
         external f : (int [@untagged]) -> int = "f" "f_nat"
       is not included in
         external f : int -> int = "f" "f_nat"
       The two primitives' 1st arguments have different representations
       File "<phrase_11>", line 1, characters 2-39: Expected declaration
       File "<phrase_11>", line 3, characters 2-53: Actual declaration
|}]
[%%expect.type {|
|}]

module Bad3 : sig
  external f : int -> int = "a" "a_nat"
end = struct
  external f : (int [@untagged]) -> int = "f" "f_nat"
end;;

[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig external f : (int [@untagged]) -> int = "f" "f_nat" end
       is not included in
         sig external f : int -> int = "a" "a_nat" end
       Values do not match:
         external f : (int [@untagged]) -> int = "f" "f_nat"
       is not included in
         external f : int -> int = "a" "a_nat"
       The names of the primitives are not the same
       File "<phrase_12>", line 1, characters 2-39: Expected declaration
       File "<phrase_12>", line 3, characters 2-53: Actual declaration
|}]
[%%expect.type {|
|}]

module Bad4 : sig
  external f : float -> float = "f" "f_nat"
end = struct
  external f : float -> (float [@unboxed]) = "f" "f_nat"
end;;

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
       File "<phrase_13>", line 1, characters 2-43: Expected declaration
       File "<phrase_13>", line 3, characters 2-56: Actual declaration
|}]
[%%expect.type {|
|}]

module Bad5 : sig
  external f : float -> float = "f" "f_nat"
end = struct
  external f : (float [@unboxed]) -> float = "f" "f_nat"
end;;

[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig external f : (float [@unboxed]) -> float = "f" "f_nat" end
       is not included in
         sig external f : float -> float = "f" "f_nat" end
       Values do not match:
         external f : (float [@unboxed]) -> float = "f" "f_nat"
       is not included in
         external f : float -> float = "f" "f_nat"
       The two primitives' 1st arguments have different representations
       File "<phrase_14>", line 1, characters 2-43: Expected declaration
       File "<phrase_14>", line 3, characters 2-56: Actual declaration
|}]
[%%expect.type {|
|}]

module Bad6 : sig
  external f : float -> float = "a" "a_nat"
end = struct
  external f : (float [@unboxed]) -> float = "f" "f_nat"
end;;

[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig external f : (float [@unboxed]) -> float = "f" "f_nat" end
       is not included in
         sig external f : float -> float = "a" "a_nat" end
       Values do not match:
         external f : (float [@unboxed]) -> float = "f" "f_nat"
       is not included in
         external f : float -> float = "a" "a_nat"
       The names of the primitives are not the same
       File "<phrase_15>", line 1, characters 2-43: Expected declaration
       File "<phrase_15>", line 3, characters 2-56: Actual declaration
|}]
[%%expect.type {|
|}]

module Bad7 : sig
  external f : int -> int = "f" "f_nat"
end = struct
  external f : int -> int = "f" "f_nat" [@@noalloc]
end;;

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
       File "<phrase_16>", line 1, characters 2-39: Expected declaration
       File "<phrase_16>", line 3, characters 2-51: Actual declaration
|}]
[%%expect.type {|
|}]

(* Bad: attributes in the interface but not in the implementation *)

module Bad8 : sig
  external f : int -> (int [@untagged]) = "f" "f_nat"
end = struct
  external f : int -> int = "f" "f_nat"
end;;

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
       File "<phrase_17>", line 1, characters 2-53: Expected declaration
       File "<phrase_17>", line 3, characters 2-39: Actual declaration
|}]
[%%expect.type {|
|}]

module Bad9 : sig
  external f : (int [@untagged]) -> int = "f" "f_nat"
end = struct
  external f : int -> int = "f" "f_nat"
end;;

[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig external f : int -> int = "f" "f_nat" end
       is not included in
         sig external f : (int [@untagged]) -> int = "f" "f_nat" end
       Values do not match:
         external f : int -> int = "f" "f_nat"
       is not included in
         external f : (int [@untagged]) -> int = "f" "f_nat"
       The two primitives' 1st arguments have different representations
       File "<phrase_18>", line 1, characters 2-53: Expected declaration
       File "<phrase_18>", line 3, characters 2-39: Actual declaration
|}]
[%%expect.type {|
|}]

module Bad10 : sig
  external f : (int [@untagged]) -> int = "f" "f_nat"
end = struct
  external f : int -> int = "a" "a_nat"
end;;

[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig external f : int -> int = "a" "a_nat" end
       is not included in
         sig external f : (int [@untagged]) -> int = "f" "f_nat" end
       Values do not match:
         external f : int -> int = "a" "a_nat"
       is not included in
         external f : (int [@untagged]) -> int = "f" "f_nat"
       The names of the primitives are not the same
       File "<phrase_19>", line 1, characters 2-53: Expected declaration
       File "<phrase_19>", line 3, characters 2-39: Actual declaration
|}]
[%%expect.type {|
|}]

module Bad11 : sig
  external f : float -> (float [@unboxed]) = "f" "f_nat"
end = struct
  external f : float -> float = "f" "f_nat"
end;;

[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig external f : float -> float = "f" "f_nat" end
       is not included in
         sig external f : float -> (float [@unboxed]) = "f" "f_nat" end
       Values do not match:
         external f : float -> float = "f" "f_nat"
       is not included in
         external f : float -> (float [@unboxed]) = "f" "f_nat"
       The two primitives' results have different representations
       File "<phrase_20>", line 1, characters 2-56: Expected declaration
       File "<phrase_20>", line 3, characters 2-43: Actual declaration
|}]
[%%expect.type {|
|}]

module Bad12 : sig
  external f : (float [@unboxed]) -> float = "f" "f_nat"
end = struct
  external f : float -> float = "f" "f_nat"
end;;

[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig external f : float -> float = "f" "f_nat" end
       is not included in
         sig external f : (float [@unboxed]) -> float = "f" "f_nat" end
       Values do not match:
         external f : float -> float = "f" "f_nat"
       is not included in
         external f : (float [@unboxed]) -> float = "f" "f_nat"
       The two primitives' 1st arguments have different representations
       File "<phrase_21>", line 1, characters 2-56: Expected declaration
       File "<phrase_21>", line 3, characters 2-43: Actual declaration
|}]
[%%expect.type {|
|}]

module Bad13 : sig
  external f : (float [@unboxed]) -> float = "f" "f_nat"
end = struct
  external f : float -> float = "a" "a_nat"
end;;

[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig external f : float -> float = "a" "a_nat" end
       is not included in
         sig external f : (float [@unboxed]) -> float = "f" "f_nat" end
       Values do not match:
         external f : float -> float = "a" "a_nat"
       is not included in
         external f : (float [@unboxed]) -> float = "f" "f_nat"
       The names of the primitives are not the same
       File "<phrase_22>", line 1, characters 2-56: Expected declaration
       File "<phrase_22>", line 3, characters 2-43: Actual declaration
|}]
[%%expect.type {|
|}]

module Bad14 : sig
  external f : int -> int = "f" "f_nat" [@@noalloc]
end = struct
  external f : int -> int = "f" "f_nat"
end;;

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
       File "<phrase_23>", line 1, characters 2-51: Expected declaration
       File "<phrase_23>", line 3, characters 2-39: Actual declaration
|}]
[%%expect.type {|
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
       File "<phrase_24>", line 1, characters 2-39: Expected declaration
       File "<phrase_24>", line 3, characters 6-7: Actual declaration
|}]
[%%expect.type {|
|}]

(* Good: not claiming something is a primitive when it is *)

module Good16 : sig
  val f : int -> int
end = struct
  external f : int -> int = "f" "f_nat"
end
(* The expected error here is that "f" isn't defined -- that means typechecking
   succeeded *)

[%%expect.type {|
|}]

(* Bad: mismatched names and native names *)

module Bad17 : sig
  external f : int -> int = "f" "f_nat"
end = struct
  external f : int -> int = "gg" "f_nat"
end

[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig external f : int -> int = "gg" "f_nat" end
       is not included in
         sig external f : int -> int = "f" "f_nat" end
       Values do not match:
         external f : int -> int = "gg" "f_nat"
       is not included in
         external f : int -> int = "f" "f_nat"
       The names of the primitives are not the same
       File "<phrase_26>", line 1, characters 2-39: Expected declaration
       File "<phrase_26>", line 3, characters 2-40: Actual declaration
|}]
[%%expect.type {|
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
       File "<phrase_27>", line 1, characters 2-39: Expected declaration
       File "<phrase_27>", line 3, characters 2-40: Actual declaration
|}]
[%%expect.type {|
|}]

module Bad19 : sig
  external f : int -> int = "f" "f_nat"
end = struct
  external f : int -> int = "gg" "gg_nat"
end

[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig external f : int -> int = "gg" "gg_nat" end
       is not included in
         sig external f : int -> int = "f" "f_nat" end
       Values do not match:
         external f : int -> int = "gg" "gg_nat"
       is not included in
         external f : int -> int = "f" "f_nat"
       The names of the primitives are not the same
       File "<phrase_28>", line 1, characters 2-39: Expected declaration
       File "<phrase_28>", line 3, characters 2-41: Actual declaration
|}]
[%%expect.type {|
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
       File "<phrase_29>", line 2, characters 2-43: Expected declaration
       File "<phrase_29>", line 4, characters 2-46: Actual declaration
|}]
[%%expect.type {|
|}]

module Bad21 : sig
  external f : int -> int -> int = "f" "f_nat"
end = struct
  type int_int = int -> int
  external f : int -> int_int = "f" "f_nat"
end

[%%expect.error {|
File "_", lines 2-5, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig
           type int_int = int -> int
           external f : int -> int_int = "f" "f_nat"
         end
       is not included in
         sig external f : int -> int -> int = "f" "f_nat" end
       Values do not match:
         external f : int -> int_int = "f" "f_nat"
       is not included in
         external f : int -> int -> int = "f" "f_nat"
       The syntactic arities of these primitives were not the same.
       (They must have the same number of arrows present in the source.)
       File "<phrase_30>", line 1, characters 2-46: Expected declaration
       File "<phrase_30>", line 4, characters 2-43: Actual declaration
|}]
[%%expect.type {|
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
       File "<phrase_31>", line 1, characters 2-39: Expected declaration
       File "<phrase_31>", line 3, characters 2-46: Actual declaration
|}]
[%%expect.type {|
|}]

(* Bad: unboxed or untagged with the wrong type *)

external g : (float [@untagged]) -> float = "g" "g_nat";;
[%%expect.error {|
File "_", line 1, characters 14-19:
Error: Don't know how to untag this type. Only int, and
       other immediate types can be untagged.
|}]
[%%expect.type {|
|}]
external h : (int [@unboxed]) -> float = "h" "h_nat";;
[%%expect.error {|
File "_", line 1, characters 14-17:
Error: Don't know how to unbox this type.
       Only float, int8, int16, int32, int64, nativeint, vector primitives, and
       the corresponding unboxed types can be marked unboxed.
|}]
[%%expect.type {|
|}]

(* Bad: unboxing the function type *)
external i : int -> float [@unboxed] = "i" "i_nat";;
[%%expect.error {|
File "_", line 1, characters 13-25:
Error: Don't know how to unbox this type.
       Only float, int8, int16, int32, int64, nativeint, vector primitives, and
       the corresponding unboxed types can be marked unboxed.
|}]
[%%expect.type {|
|}]

(* Bad: unboxing a "deep" sub-type. *)
external j : int -> (float [@unboxed]) * float = "j" "j_nat";;
[%%expect.error {|
File "_", line 1, characters 21-26:
Error: The attribute @unboxed should be attached to
       a direct argument or result of the primitive,
       it should not occur deeply into its type.
|}]
[%%expect.type {|
|}]

(* This should be rejected, but it is quite complicated to do
   in the current state of things *)

external k : int -> (float [@unboxd]) = "k" "k_nat";;
[%%expect.type {|
|}]

(* Bad: old style annotations + new style attributes *)

external l : float -> float = "l" "l_nat" "float" [@@unboxed];;
[%%expect.error {|
File "_", line 1, characters 0-61:
Error: Cannot use float in conjunction with [@unboxed]/[@untagged].
|}]
[%%expect.type {|
|}]
external m : (float [@unboxed]) -> float = "m" "m_nat" "float";;
[%%expect.error {|
File "_", line 1, characters 0-62:
Error: Cannot use float in conjunction with [@unboxed]/[@untagged].
|}]
[%%expect.type {|
|}]
external n : float -> float = "n" "noalloc" [@@noalloc];;
[%%expect.error {|
File "_", line 1, characters 0-55:
Error: Cannot use noalloc in conjunction with [@@noalloc].
|}]
[%%expect.type {|
|}]

(* Warnings: unboxed / untagged without any native implementation *)
external o : (float[@unboxed]) -> float = "o";;
[%%expect.error {|
File "_", line 1, characters 0-45:
Error: The native code version of the primitive is mandatory
       when attributes [@untagged] or [@unboxed] are present.
|}]
[%%expect.type {|
|}]
external p : float -> (float[@unboxed]) = "p";;
[%%expect.error {|
File "_", line 1, characters 0-45:
Error: The native code version of the primitive is mandatory
       when attributes [@untagged] or [@unboxed] are present.
|}]
[%%expect.type {|
|}]
external q : (int[@untagged]) -> float = "q";;
[%%expect.error {|
File "_", line 1, characters 0-44:
Error: The native code version of the primitive is mandatory
       when attributes [@untagged] or [@unboxed] are present.
|}]
[%%expect.type {|
|}]
external r : int -> (int[@untagged]) = "r";;
[%%expect.error {|
File "_", line 1, characters 0-42:
Error: The native code version of the primitive is mandatory
       when attributes [@untagged] or [@unboxed] are present.
|}]
[%%expect.type {|
|}]
external s : int -> int = "s" [@@untagged];;
[%%expect.error {|
File "_", line 1, characters 0-42:
Error: The native code version of the primitive is mandatory
       when attributes [@untagged] or [@unboxed] are present.
|}]
[%%expect.type {|
|}]
external t : float -> float = "t" [@@unboxed];;
[%%expect.error {|
File "_", line 1, characters 0-45:
Error: The native code version of the primitive is mandatory
       when attributes [@untagged] or [@unboxed] are present.
|}]
[%%expect.type {|
|}]

(* PR#7424 *)
type 'a b = B of 'a b b [@@unboxed];;
[%%expect.error {|
File "_", line 1, characters 0-35:
Error: The definition of b is recursive without boxing:
         'a b contains 'a b b
|}]
[%%expect.type {|
|}]


(* MPR#7828 *)
type i = I of int
external id : i -> i = "%identity";;
[%%expect.warn {|
File "_", line 1, characters 0-34:
Warning 61 [unboxable-type-in-prim-decl]: This primitive declaration uses type i,
  whose representation may be either boxed or unboxed. Without an annotation
  to indicate which representation is intended, the boxed representation has
  been selected by default. This default choice may change in future versions
  of the compiler, breaking the primitive implementation. You should
  explicitly annotate the declaration of i with [@@boxed] or [@@unboxed], so
  that its external interface remains stable in the future.
|}]
[%%expect.type {|
|}];;

type i = I of int
type j = J of int
external id : i -> j = "%identity";;
[%%expect.warn {|
File "_", line 1, characters 0-34:
Warning 61 [unboxable-type-in-prim-decl]: This primitive declaration uses type i,
  whose representation may be either boxed or unboxed. Without an annotation
  to indicate which representation is intended, the boxed representation has
  been selected by default. This default choice may change in future versions
  of the compiler, breaking the primitive implementation. You should
  explicitly annotate the declaration of i with [@@boxed] or [@@unboxed], so
  that its external interface remains stable in the future.
File "_", line 1, characters 0-34:
Warning 61 [unboxable-type-in-prim-decl]: This primitive declaration uses type j,
  whose representation may be either boxed or unboxed. Without an annotation
  to indicate which representation is intended, the boxed representation has
  been selected by default. This default choice may change in future versions
  of the compiler, breaking the primitive implementation. You should
  explicitly annotate the declaration of j with [@@boxed] or [@@unboxed], so
  that its external interface remains stable in the future.
|}]
[%%expect.type {|
|}];;

type ib = I of int [@@boxed]
external idb : ib -> ib = "%identity";;
[%%expect.type {|
|}];;

type iub = I of int [@@unboxed]
external idub : iub -> iub = "%identity";;
[%%expect.type {|
|}];;

(* #9607: separability was not computed on with-constraints *)
module type T  = sig type 'k t end
module M : T with type 'k t = string = struct
  type 'k t = string
end
type t = T : 'k M.t -> t [@@unboxed]

[%%expect.error {|
File "_", line 1, characters 0-36:
Error: Illegal shadowing of included type t/2 by t/1.
File "_", line 1, characters 0-20:
  Type t/2 came from this include.
File "_", line 1, characters 0-50:
  The value f has no valid type if t/2 is shadowed.
|}]
[%%expect.type {|
|}];;
