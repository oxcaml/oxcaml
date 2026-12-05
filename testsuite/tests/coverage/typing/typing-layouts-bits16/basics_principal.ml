(* TEST
 flags = "-extension layouts_beta";
 flags += " -w -53";
 flags += " -principal";
 oxpect;
*)

(* From testsuite/tests/typing-layouts-bits16/basics.ml (expect test), with
   -principal, as the expect tool also runs it: the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

let make_int16u () : int16# = assert false
[%%expect.type {|
val make_int16u : unit -> int16#
|}]

let id_value x = x
[%%expect.type {|
val id_value : ('a : bits16). 'a -> 'a
|}]
;;

let x8_3 = id_value (make_int16u ())
[%%expect.output {|
Fatal error: exception Assert_failure("<phrase_0>", 0, 30)
[Process exit 2]
|}]
[%%expect.type {|
val x8_3 : int16#
|}]
;;

external f10_6_1 : (int16#[@unboxed][@unsafe_unextended]) -> unit
  = "foo" "bar"
[%%expect.error {|
File "_", line 1, characters 28-35:
Error: Too many [@@unboxed]/[@@untagged]/[@@unpacked]/[@@unsafe_unextended]/[@@fat_ptr] attributes
|}]
;;

external f10_6_2 : (#(int16# * int)[@unpacked]) -> bool -> string  = "foo" "bar"
[%%expect.error {|
File "_", line 1, characters 19-65:
Error: The primitive [foo] is used in an invalid declaration.
       The declaration contains argument/return types with the wrong layout.
Hint: Arguments with layout bits8 or bits16 are not allowed in C stubs
      except in [@@builtin]s. You may also annotate such an argument with
      [@unsafe_unextended] if you are absolutely sure your C stub does not read
      the garbage upper bits.
|}]
;;

external f10_11 : string -> (int16#[@unsafe_unextended])  = "foo" "bar"
[%%expect.error {|
File "_", line 1, characters 18-56:
Error: The primitive [foo] is used in an invalid declaration.
       The declaration contains argument/return types with the wrong layout.
Hint: The [@unsafe_unextended] attribute is not allowed on C stub returns.
|}]
;;

type t10 : bits16 addressable
[%%expect.type {|
type t10 : bits16 addressable
|}]

external f10_12 : t10 -> unit = "foo" "bar"
[%%expect.error {|
File "_", line 1, characters 18-29:
Error: The primitive [foo] is used in an invalid declaration.
       The declaration contains argument/return types with the wrong layout.
Hint: Arguments with layout bits8 or bits16 are not allowed in C stubs
      except in [@@builtin]s. You may also annotate such an argument with
      [@unsafe_unextended] if you are absolutely sure your C stub does not read
      the garbage upper bits.
|}]
