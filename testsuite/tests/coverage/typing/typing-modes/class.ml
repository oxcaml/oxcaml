(* TEST
    oxpect;
*)

(* From testsuite/tests/typing-modes/class.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(* This file tests that classes/objects are sound wrt modes. *)
let unique_use : 'a @ unique -> unit = fun _ -> ()
[%%expect.type {|
val unique_use : 'a @ unique -> unit
|}]

let portable_use : 'a @ portable -> unit = fun _ -> ()
[%%expect.type {|
val portable_use : 'a @ portable -> unit
|}]

class cla = object
    method m = "hello"
end
[%%expect.type {|
class cla : object method m : string end
|}]

class type cla = object
    method m : string
end
[%%expect.type {|
class type cla = object method m : string end
|}]

(* Closing over classes affects closure's mode *)
let u =
    let foo () = new cla in
    portable_use foo
[%%expect.error {|
File "_", line 2, characters 17-20:
Error: This value is nonportable
         because it closes over the class cla at file "<phrase_4>", line 1, characters 21-24
         which is nonportable because classes are always at the legacy modes.
       However, the highlighted expression is expected to be portable.
|}]
