(* TEST
   oxpect;
*)

(* From testsuite/tests/parsing/rawidents.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

module M = struct
  type t = { \#true:int; y:int}
  type r = { \#true:int; y:int}
end
[%%expect.type {|
module M :
  sig
    type t = { \#true : int; y : int; }
    type r = { \#true : int; y : int; }
  end
|}]
type t = { \#false:int }
[%%expect.type {|
type t = { \#false : int; }
|}]
let _ = ( { M.\#true=0 } : t )
[%%expect.error {|
File "_", line 1, characters 12-20:
Error: The field M.\#true belongs to one of the following record types:
         M.r  M.t
       but a field was expected belonging to the record type t
|}]

