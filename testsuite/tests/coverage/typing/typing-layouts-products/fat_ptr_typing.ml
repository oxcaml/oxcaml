(* TEST
 flambda2;
 {
   flags += " -w -53";
   oxpect;
 }
*)

(* From testsuite/tests/typing-layouts-products/fat_ptr_typing.ml (expect test):
   the items of it that reach code that no other test in stage 1 reaches,
   converted to oxpect. *)

(* Typing tests for the [@fat_ptr] attribute on external arguments. *)

(* Valid: a fat pointer (value & bits64) argument, on a [@@noalloc]
   external with a separate native name. *)
external bad_layout : (int[@fat_ptr]) -> unit = "b" "n" [@@noalloc]
[%%expect.error {|
File "_", line 1, characters 23-26:
Error: The [@fat_ptr] attribute may only be used on external arguments
       whose layout is value_or_null & bits64 (a fat pointer).
|}]

(* Invalid: components swapped. *)
external bad_swapped :
  (#(int64_u * bytes)[@fat_ptr]) -> unit = "b" "n" [@@noalloc]
[%%expect.error {|
File "_", line 1, characters 3-21:
Error: The [@fat_ptr] attribute may only be used on external arguments
       whose layout is value_or_null & bits64 (a fat pointer).
|}]

(* Invalid: on the result. *)
external bad_result : unit -> (#(bytes * int64_u)[@fat_ptr]) = "b" "n" [@@noalloc]
[%%expect.error {|
File "_", line 1, characters 22-60:
Error: The primitive [b] is used in an invalid declaration.
       The declaration contains argument/return types with the wrong layout.
Hint: The [@fat_ptr] attribute is not allowed on C stub returns.
|}]

(* Invalid: not noalloc. *)
external bad_alloc : (#(bytes * int64_u)[@fat_ptr]) -> unit = "b" "n"
[%%expect.error {|
File "_", line 1, characters 0-69:
Error: The [@fat_ptr] attribute may only be used on [@@noalloc] primitives.
|}]
