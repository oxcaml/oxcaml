(* TEST
 flags = "-w -220";
 oxpect;
*)

(* From testsuite/tests/typing-modes/modes.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

type t = Foo of string @@ foo
[%%expect.error {|
File "_", line 1, characters 26-29:
Error: Unrecognized modality foo.
|}]

type t = Foo of string @@ global global
[%%expect.type {|
type t = Foo of string @@ global
|}]

let foo ?(x : 'a. ('a -> 'a) @ local unique once) = ()
[%%expect.error {|
File "_", line 1, characters 10-48:
Error: Optional parameters cannot be polymorphic
|}]

let foo () =
  let bar @ unique local foo = () in
  bar
[%%expect.error {|
File "_", line 1, characters 25-28:
Error: Unrecognized mode foo.
|}]

let f : unit -> (unit -> string) @ local = fun () -> fun () -> "hello"
[%%expect.type {|
val f : unit -> (unit -> string) @ local
|}]

(* type error should preempt the mode error *)
let _ : string @ global = f ()
[%%expect.error {|
File "_", line 1, characters 26-30:
Error: This expression has type unit -> string
       but an expression was expected of type string
       Hint: Did you forget to provide () as argument?
Hint: This function application is partial, maybe some arguments are missing.
|}]
