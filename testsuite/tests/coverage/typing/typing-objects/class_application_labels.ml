(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s later tests:
   testsuite/tests/typing-objects/class_application_labels.ml (expect test): the
   items of it that reach code that no other test in stage 1 reaches, converted
   to oxpect. *)

class e ~(pos : [%call_pos]) () = object method pos = pos end
[%%expect.type {|
class e : pos:[%call_pos] -> unit -> object method pos : lexing_position end
|}]
class pos_erased = e ()
[%%expect.type {|
class pos_erased : e
|}]

class pos_optional = e ?pos:None ()
[%%expect.error {|
File "_", line 1, characters 28-32:
Error: the argument labeled 'pos' is a [%call_pos] argument, filled in 
       automatically if ommitted. It cannot be passed with '?'.
|}]
