(* TEST
 flags = "-extension small_numbers";
 oxpect;
*)

(* From testsuite/tests/typing-layouts/renamed_unboxed_numbers.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(* [nativeint#], [int32#], [int64#], and [float32#] were removed in favor of
   the standalone types [nativeint_u], [int32_u], [int64_u], and
   [float32_u]: the legacy [nativeint]/[int32]/[int64]/[float32] boxed types
   are custom blocks, so they should not have unboxed versions. *)

type t = nativeint#
[%%expect.error {|
File "_", line 1, characters 9-19:
Error: The type nativeint has no unboxed version.
Hint: Did you mean nativeint_u?
|}]


type t = int32#
[%%expect.error {|
File "_", line 1, characters 9-15:
Error: The type int32 has no unboxed version.
Hint: Did you mean int32_u?
|}]


type t = int64#
[%%expect.error {|
File "_", line 1, characters 9-15:
Error: The type int64 has no unboxed version.
Hint: Did you mean int64_u?
|}]


type t = float32#
[%%expect.error {|
File "_", line 1, characters 9-17:
Error: The type float32 has no unboxed version.
Hint: Did you mean float32_u?
|}]


