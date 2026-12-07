(* TEST
 flambda2;
 {
   oxpect;
 }
*)
[@@@oxpect.stop_after "lambda"]

(* Typing tests for the [@fat_ptr] attribute on external arguments. *)

(* Valid: a fat pointer (value & bits64) argument, on a [@@noalloc]
   external with a separate native name. *)
external ok : (#(bytes * int64_u)[@fat_ptr]) -> unit = "b" "n" [@@noalloc]
[%%expect.type {|
external ok : (#(bytes * int64_u) [@fat_ptr]) -> unit = "b" "n" [@@noalloc]
|}]

(* Valid: value_or_null base, addressable wrapping, extra arguments. *)
external ok2 :
  (#(string or_null * int64_u)[@fat_ptr]) -> int -> unit = "b" "n" [@@noalloc]
[%%expect.type {|
external ok2 : (#(string or_null * int64_u) [@fat_ptr]) -> int -> unit = "b"
  "n" [@@noalloc]
|}]

(* Invalid: wrong layout (not a fat pointer). *)
external bad_layout : (int[@fat_ptr]) -> unit = "b" "n" [@@noalloc]
[%%expect.error {|
Line 1, characters 23-26:
1 | external bad_layout : (int[@fat_ptr]) -> unit = "b" "n" [@@noalloc]
                           ^^^
Error: The "[@fat_ptr]" attribute may only be used on external arguments
       whose layout is "value_or_null & bits64" (a fat pointer).
|}]
[%%expect.warn {|
Line 1, characters 59-66:
1 | external bad_layout : (int[@fat_ptr]) -> unit = "b" "n" [@@noalloc]
                                                               ^^^^^^^
Warning 53 [misplaced-attribute]: the "noalloc" attribute cannot appear in this context
|}]
[%%expect.type {|
|}]

(* Invalid: components swapped. *)
external bad_swapped :
  (#(int64_u * bytes)[@fat_ptr]) -> unit = "b" "n" [@@noalloc]
[%%expect.error {|
Line 2, characters 3-21:
2 |   (#(int64_u * bytes)[@fat_ptr]) -> unit = "b" "n" [@@noalloc]
       ^^^^^^^^^^^^^^^^^^
Error: The "[@fat_ptr]" attribute may only be used on external arguments
       whose layout is "value_or_null & bits64" (a fat pointer).
|}]
[%%expect.warn {|
Line 2, characters 54-61:
2 |   (#(int64_u * bytes)[@fat_ptr]) -> unit = "b" "n" [@@noalloc]
                                                          ^^^^^^^
Warning 53 [misplaced-attribute]: the "noalloc" attribute cannot appear in this context
|}]
[%%expect.type {|
|}]

(* Invalid: on the result. *)
external bad_result : unit -> (#(bytes * int64_u)[@fat_ptr]) = "b" "n" [@@noalloc]
[%%expect.error {|
Line 1, characters 22-60:
1 | external bad_result : unit -> (#(bytes * int64_u)[@fat_ptr]) = "b" "n" [@@noalloc]
                          ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The primitive [b] is used in an invalid declaration.
       The declaration contains argument/return types with the wrong layout.
Hint: The "[@fat_ptr]" attribute is not allowed on C stub returns.
|}]
[%%expect.type {|
|}]

(* Invalid: not noalloc. *)
external bad_alloc : (#(bytes * int64_u)[@fat_ptr]) -> unit = "b" "n"
[%%expect.error {|
Line 1, characters 0-69:
1 | external bad_alloc : (#(bytes * int64_u)[@fat_ptr]) -> unit = "b" "n"
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The "[@fat_ptr]" attribute may only be used on "[@@noalloc]" primitives.
|}]
[%%expect.type {|
|}]

(* Invalid: no separate native name. *)
external bad_no_native : (#(bytes * int64_u)[@fat_ptr]) -> unit = "b" [@@noalloc]
[%%expect.error {|
Line 1, characters 0-81:
1 | external bad_no_native : (#(bytes * int64_u)[@fat_ptr]) -> unit = "b" [@@noalloc]
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The native code version of the primitive is mandatory
       when attributes "[@untagged]" or "[@unboxed]" are present.
|}]
[%%expect.type {|
|}]

(* Invalid: combined with another representation attribute. *)
external bad_multi :
  (#(bytes * int64_u)[@fat_ptr] [@unpacked]) -> unit = "b" "n" [@@noalloc]
[%%expect.error {|
Line 2, characters 34-42:
2 |   (#(bytes * int64_u)[@fat_ptr] [@unpacked]) -> unit = "b" "n" [@@noalloc]
                                      ^^^^^^^^
Error: Too many "[@@unboxed]"/"[@@untagged]"/"[@@unpacked]"/"[@@unsafe_unextended]"/"[@@fat_ptr]" attributes
|}]
[%%expect.warn {|
Line 2, characters 66-73:
2 |   (#(bytes * int64_u)[@fat_ptr] [@unpacked]) -> unit = "b" "n" [@@noalloc]
                                                                      ^^^^^^^
Warning 53 [misplaced-attribute]: the "noalloc" attribute cannot appear in this context
|}]
[%%expect.type {|
|}]
