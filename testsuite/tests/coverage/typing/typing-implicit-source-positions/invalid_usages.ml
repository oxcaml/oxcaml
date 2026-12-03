(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-implicit-source-positions/invalid_usages.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

type t = [%call_pos]
[%%expect.error {|
File "_", line 1, characters 11-19:
Error: [%call_pos] can only exist as the type of a labelled argument
|}]


let h ?(call_pos:[%call_pos]) () = ()
[%%expect.error {|
File "_", line 1, characters 17-28:
Error: A position argument must not be optional.
|}]


let j (call_pos:[%call_pos]) () = ()
[%%expect.error {|
File "_", line 1, characters 16-27:
Error: A position argument must not be unlabelled.
|}]


let k : call_pos:[%call_pos] -> unit -> unit =
   fun ~call_pos () -> ()
[%%expect.error {|
File "_", line 1, characters 3-25:
Error: This function should have type call_pos:[%call_pos] -> unit -> unit
       but its first argument is labeled ~call_pos
       instead of ~(call_pos:[%call_pos])
Hint: Consider explicitly annotating the label with [%call_pos]
|}]


let n = fun ~(call_pos:[%call_pos]) () -> call_pos
[%%expect.type {|
val n : call_pos:[%call_pos] -> unit -> lexing_position
|}]


let _ = n Lexing.dummy_pos ()
[%%expect.error {|
File "_", line 1, characters 27-29:
Error: The function applied to this argument has type
         call_pos:[%call_pos] -> lexing_position
This argument cannot be applied without label
|}]


class this_class_has_an_unerasable_argument ~(pos : [%call_pos]) = object end
[%%expect.warn {|
File "_", line 1, characters 46-49:
Warning 188 [unerasable-position-argument]: this position argument cannot be erased.
|}]
[%%expect.type {|
class this_class_has_an_unerasable_argument : pos:[%call_pos] -> object  end
|}]



class c = object 
  method this_method_has_an_unerasable_argument ~(pos : [%call_pos]) = pos
end
[%%expect.warn {|
File "_", line 1, characters 50-53:
Warning 188 [unerasable-position-argument]: this position argument cannot be erased.
|}]
[%%expect.type {|
class c :
  object
    method this_method_has_an_unerasable_argument :
      pos:[%call_pos] -> lexing_position
  end
|}]


