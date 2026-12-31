(* TEST
 expect;
*)

(* A value of an external type need not be immediate: it may be a pointer to a
   block outside the OCaml heap. So only [non_pointer] types can be untagged. *)

type external_t : value mod external_
type non_pointer_t : value non_pointer

[%%expect{|
type external_t : value mod external_
type non_pointer_t : value non_pointer
|}]

external untag_non_pointer : (non_pointer_t[@untagged]) -> int
  = "untag_byte" "untag_native"

[%%expect{|
external untag_non_pointer : (non_pointer_t [@untagged]) -> int
  = "untag_byte" "untag_native"
|}]

external untag_external : (external_t[@untagged]) -> int
  = "untag_byte" "untag_native"

[%%expect{|
Line 1, characters 27-37:
1 | external untag_external : (external_t[@untagged]) -> int
                               ^^^^^^^^^^
Error: Don't know how to untag this type. Only "int", and
       other immediate types can be untagged.
|}]
