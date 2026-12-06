(* TEST
   oxpect;
*)

(* From testsuite/tests/typing-layouts-void/elide_void.ml (expect test): the
   items of it that reach code that no other test in stage 1 reaches, converted
   to oxpect. *)

(* Typing of [@elide_void]. See also [elide_void_runtime.ml]. *)

type w : void
external w : unit -> w = "%unbox_unit"

(* C calls cannot have zero runtime arguments. *)
external no_runtime_args : (w [@elide_void]) -> int = "elide_stub"
[%%expect.error {|
File "_", line 1, characters 27-51:
Error: An external must have at least one non-elided argument.
|}]

(* Non-void arguments *)

external on_int : (int [@elide_void]) -> int -> int = "elide_stub"
[%%expect.error {|
File "_", line 1, characters 25-35:
Error: Only external arguments of layout void can be marked [@elide_void].
|}]

external on_result : int -> (w [@elide_void])
  = "elide_bytecode" "elide_native"
[%%expect.error {|
File "_", line 1, characters 33-43:
Error: [@elide_void] is not allowed in return position.
|}]

(* Only the retained argument matters for the value restriction. *)
external id_w : w:(w [@elide_void]) -> 'a -> 'a = "%identity"
let weak_over = id_w ~w:(w ()) (fun () -> ref []) ()
[%%expect.error {|
File "_", line 1, characters 4-13:
Error: The type of this expression, '_weak1 list ref,
       contains the non-generalizable type variable(s): '_weak1.
       (see manual section 6.1.2)
|}]

(* The second runtime operand, not the second source argument, is in tail
   position for short-circuiting primitives. *)
external and_witness : (unit# [@elide_void]) -> bool -> bool -> bool
  = "%sequand"
let lhs f =
  let r @ local = ref 42 in
  and_witness #() (f r) true

module Elided_in_impl_only : sig
  external f : int -> w -> int -> int = "elide_bytecode" "elide_native"
end = struct
  external f : int -> (w [@elide_void]) -> int -> int
    = "elide_bytecode" "elide_native"
end
[%%expect.error {|
File "_", lines 2-5, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig
           external f : int -> (w [@elide_void]) -> int -> int
             = "elide_bytecode" "elide_native"
         end
       is not included in
         sig
           external f : int -> w -> int -> int = "elide_bytecode"
             "elide_native"
         end
       Values do not match:
         external f : int -> (w [@elide_void]) -> int -> int
           = "elide_bytecode" "elide_native"
       is not included in
         external f : int -> w -> int -> int = "elide_bytecode"
           "elide_native"
       The two primitives elide different arguments
       File "<phrase_9>", line 1, characters 2-71: Expected declaration
       File "<phrase_9>", lines 3-4, characters 2-37: Actual declaration
|}]
