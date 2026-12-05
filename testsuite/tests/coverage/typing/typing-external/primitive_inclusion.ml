(* TEST
 flags = "-extension small_numbers -extension simd_beta -extension layouts_alpha";
 flags += " -w -53";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-external/primitive_inclusion.ml, an expect test. *)

(* The C functions of the externals are an existing function of the runtime,
   [caml_obj_dup], rather than made-up names: oxpect links the test, and
   including an external in a module refers to its C function. *)

(* An external in a structure matches an external in a signature only if they
   are the same primitive: same effects, coeffects and representations of
   arguments and results, even when their types are equal. *)

module M : sig
  external f : int -> int = "caml_obj_dup" [@@no_effects]
end = struct
  external f : int -> int = "caml_obj_dup"
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig external f : int -> int = "caml_obj_dup" end
       is not included in
         sig external f : int -> int = "caml_obj_dup" [@@no_effects] end
       Values do not match:
         external f : int -> int = "caml_obj_dup"
       is not included in
         external f : int -> int = "caml_obj_dup" [@@no_effects]
       The two primitives have different effect annotations
       File "<phrase_0>", line 1, characters 2-57: Expected declaration
       File "<phrase_0>", line 3, characters 2-42: Actual declaration
|}]


module M : sig
  external f : int -> int = "caml_obj_dup"
end = struct
  external f : int -> int = "caml_obj_dup" [@@no_effects]
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig external f : int -> int = "caml_obj_dup" [@@no_effects] end
       is not included in
         sig external f : int -> int = "caml_obj_dup" end
       Values do not match:
         external f : int -> int = "caml_obj_dup" [@@no_effects]
       is not included in
         external f : int -> int = "caml_obj_dup"
       The two primitives have different effect annotations
       File "<phrase_1>", line 1, characters 2-42: Expected declaration
       File "<phrase_1>", line 3, characters 2-57: Actual declaration
|}]


module M : sig
  external f : int -> int = "caml_obj_dup" [@@no_effects]
end = struct
  external f : int -> int = "caml_obj_dup" [@@only_generative_effects]
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig
           external f : int -> int = "caml_obj_dup"
             [@@only_generative_effects]
         end
       is not included in
         sig external f : int -> int = "caml_obj_dup" [@@no_effects] end
       Values do not match:
         external f : int -> int = "caml_obj_dup" [@@only_generative_effects]
       is not included in
         external f : int -> int = "caml_obj_dup" [@@no_effects]
       The two primitives have different effect annotations
       File "<phrase_2>", line 1, characters 2-57: Expected declaration
       File "<phrase_2>", line 3, characters 2-70: Actual declaration
|}]


module M : sig
  external f : int -> int = "caml_obj_dup"
end = struct
  external f : int -> int = "caml_obj_dup" [@@no_coeffects]
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig external f : int -> int = "caml_obj_dup" [@@no_coeffects] end
       is not included in
         sig external f : int -> int = "caml_obj_dup" end
       Values do not match:
         external f : int -> int = "caml_obj_dup" [@@no_coeffects]
       is not included in
         external f : int -> int = "caml_obj_dup"
       The two primitives have different coeffect annotations
       File "<phrase_3>", line 1, characters 2-42: Expected declaration
       File "<phrase_3>", line 3, characters 2-59: Actual declaration
|}]


module M : sig
  external f : int -> int = "caml_obj_dup" [@@no_coeffects]
end = struct
  external f : int -> int = "caml_obj_dup"
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig external f : int -> int = "caml_obj_dup" end
       is not included in
         sig external f : int -> int = "caml_obj_dup" [@@no_coeffects] end
       Values do not match:
         external f : int -> int = "caml_obj_dup"
       is not included in
         external f : int -> int = "caml_obj_dup" [@@no_coeffects]
       The two primitives have different coeffect annotations
       File "<phrase_4>", line 1, characters 2-59: Expected declaration
       File "<phrase_4>", line 3, characters 2-42: Actual declaration
|}]


(* Unboxed vectors of the same width are the same representation. *)
module M : sig
  external f : (int8x16 [@unboxed]) -> (int8x32 [@unboxed])
    -> (int8x64 [@unboxed]) = "f_byte" "caml_obj_dup"
end = struct
  external f : (int8x16 [@unboxed]) -> (int8x32 [@unboxed])
    -> (int8x64 [@unboxed]) = "f_byte" "caml_obj_dup"
end
[%%expect.type {|
module M :
  sig
    external f : int8x16 -> int8x32 -> int8x64 = "f_byte" "caml_obj_dup"
      [@@unboxed]
  end
|}]


(* An unboxed vector or mask is not the same as a boxed one. *)
module M : sig
  external f : int8x16 -> int = "f_byte" "caml_obj_dup"
end = struct
  external f : (int8x16 [@unboxed]) -> int = "f_byte" "caml_obj_dup"
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig
           external f : (int8x16 [@unboxed]) -> int = "f_byte" "caml_obj_dup"
         end
       is not included in
         sig external f : int8x16 -> int = "f_byte" "caml_obj_dup" end
       Values do not match:
         external f : (int8x16 [@unboxed]) -> int = "f_byte" "caml_obj_dup"
       is not included in
         external f : int8x16 -> int = "f_byte" "caml_obj_dup"
       The two primitives' 1st arguments have different representations
       File "<phrase_6>", line 1, characters 2-55: Expected declaration
       File "<phrase_6>", line 3, characters 2-68: Actual declaration
|}]


module M : sig
  external f : mask -> int = "f_byte" "caml_obj_dup"
end = struct
  external f : (mask [@unboxed]) -> int = "f_byte" "caml_obj_dup"
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig
           external f : (mask [@unboxed]) -> int = "f_byte" "caml_obj_dup"
         end
       is not included in
         sig external f : mask -> int = "f_byte" "caml_obj_dup" end
       Values do not match:
         external f : (mask [@unboxed]) -> int = "f_byte" "caml_obj_dup"
       is not included in
         external f : mask -> int = "f_byte" "caml_obj_dup"
       The two primitives' 1st arguments have different representations
       File "<phrase_7>", line 1, characters 2-52: Expected declaration
       File "<phrase_7>", line 3, characters 2-65: Actual declaration
|}]


(* An [@unpacked] product is not the same as an unboxed product. *)
module M : sig
  external f : #(int * int) -> int = "%box" "%box"
end = struct
  external f : (#(int * int) [@unpacked]) -> int = "%box" "%box"
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig
           external f : (#(int * int) [@unpacked]) -> int = "%box" "%box"
         end
       is not included in
         sig external f : #(int * int) -> int = "%box" "%box" end
       Values do not match:
         external f : (#(int * int) [@unpacked]) -> int = "%box" "%box"
       is not included in
         external f : #(int * int) -> int = "%box" "%box"
       The two primitives' 1st arguments have different representations
       File "<phrase_8>", line 1, characters 2-50: Expected declaration
       File "<phrase_8>", line 3, characters 2-64: Actual declaration
|}]


(* An unextended small integer is not the same as an extended one. *)
module M : sig
  external f : int8# -> int = "f_byte" "caml_obj_dup" [@@builtin]
end = struct
  external f : (int8# [@unsafe_unextended]) -> int = "f_byte" "caml_obj_dup"
    [@@builtin]
end
[%%expect.error {|
File "_", lines 2-5, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig
           external f : (int8# [@unsafe_unextended]) -> int = "f_byte"
             "caml_obj_dup" [@@builtin]
         end
       is not included in
         sig
           external f : int8# -> int = "f_byte" "caml_obj_dup" [@@builtin]
         end
       Values do not match:
         external f : (int8# [@unsafe_unextended]) -> int = "f_byte"
           "caml_obj_dup" [@@builtin]
       is not included in
         external f : int8# -> int = "f_byte" "caml_obj_dup" [@@builtin]
       The two primitives' 1st arguments have different representations
       File "<phrase_9>", line 1, characters 2-65: Expected declaration
       File "<phrase_9>", lines 3-4, characters 2-15: Actual declaration
|}]


module M : sig
  external f : (int16# [@unsafe_unextended]) -> int = "f_byte" "caml_obj_dup"
    [@@builtin]
end = struct
  external f : int16# -> int = "f_byte" "caml_obj_dup" [@@builtin]
end
[%%expect.error {|
File "_", lines 3-5, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig
           external f : int16# -> int = "f_byte" "caml_obj_dup" [@@builtin]
         end
       is not included in
         sig
           external f : (int16# [@unsafe_unextended]) -> int = "f_byte"
             "caml_obj_dup" [@@builtin]
         end
       Values do not match:
         external f : int16# -> int = "f_byte" "caml_obj_dup" [@@builtin]
       is not included in
         external f : (int16# [@unsafe_unextended]) -> int = "f_byte"
           "caml_obj_dup" [@@builtin]
       The two primitives' 1st arguments have different representations
       File "<phrase_10>", lines 1-2, characters 2-15: Expected declaration
       File "<phrase_10>", line 4, characters 2-66: Actual declaration
|}]

