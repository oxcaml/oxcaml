(* TEST
 oxpect;
*)

type t = [%call_pos]
[%%expect.error {|
File "_", line 1, characters 11-19:
Error: [%call_pos] can only exist as the type of a labelled argument
|}]
[%%expect.type {|
|}]

type t = unit -> unit -> [%call_pos]
[%%expect.error {|
File "_", line 1, characters 27-35:
Error: [%call_pos] can only exist as the type of a labelled argument
|}]
[%%expect.type {|
|}]

let f ~(call_pos:[%call_pos]) () : [%call_pos] = call_pos

[%%expect.error {|
File "_", line 1, characters 37-45:
Error: [%call_pos] can only exist as the type of a labelled argument
|}]
[%%expect.type {|
|}]

let apply f = f ~call_pos:Lexing.dummy_pos () ;;
[%%expect.type {|
val apply : (call_pos:Lexing.position -> unit -> 'a) -> 'a
|}]

let g = fun ~(call_pos:[%call_pos]) () -> ()
[%%expect.type {|
val g : call_pos:[%call_pos] -> unit -> unit
|}]

let _ = apply g ;;
[%%expect.error {|
File "_", line 1, characters 14-15:
Error: The value g has type call_pos:[%call_pos] -> unit -> unit
       but an expression was expected of type
         call_pos:Lexing.position -> unit -> 'a
       Labels call_pos and call_pos do not match
|}]
[%%expect.type {|
|}]

let h ?(call_pos:[%call_pos]) () = ()
[%%expect.error {|
File "_", line 1, characters 17-28:
Error: A position argument must not be optional.
|}]
[%%expect.type {|
|}]

let j (call_pos:[%call_pos]) () = ()
[%%expect.error {|
File "_", line 1, characters 16-27:
Error: A position argument must not be unlabelled.
|}]
[%%expect.type {|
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
[%%expect.type {|
|}]

let n = fun ~(call_pos:[%call_pos]) () -> call_pos
[%%expect.type {|
val n : call_pos:[%call_pos] -> unit -> lexing_position
|}]

let _ = n Lexing.dummy_pos ();;
[%%expect.error {|
File "_", line 1, characters 27-29:
Error: The function applied to this argument has type
         call_pos:[%call_pos] -> lexing_position
This argument cannot be applied without label
|}]
[%%expect.type {|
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

let this_object_has_an_unerasable_argument ~(pos : [%call_pos]) = object end

[%%expect.warn {|
File "_", line 1, characters 45-48:
Warning 188 [unerasable-position-argument]: this position argument cannot be erased.
|}]
[%%expect.type {|
val this_object_has_an_unerasable_argument : pos:[%call_pos] -> <  >
|}]

