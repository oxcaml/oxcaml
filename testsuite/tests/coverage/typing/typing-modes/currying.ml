(* TEST
  flags+="-rectypes";
  flags += " -w -53";
  oxpect;
*)

(* From testsuite/tests/typing-modes/currying.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

let app43' (f : a: int ref @ local -> (int -> b: int ref @ local -> c:int -> unit)) =
  f ~a:(ref 1) 2
[%%expect.error {|
File "_", line 1, characters 2-14:
Error: This application is complete, but surplus arguments were provided afterwards.
       When passing or calling local values, extra arguments are passed in a separate application.
Hint: Try wrapping the marked application in parentheses.
|}]

let app7 (f : a:int -> b:'b @ unique -> unit) (y @ unique) : (a:int -> unit) @ many = f ~b:y
[%%expect.error {|
File "_", line 1, characters 86-92:
Error: This value is once but is expected to be many.
|}]

let bug2 () =
  let foo : a: string @ local -> (b: string @ local -> (c:int -> unit)) =
    fun ~a -> fun[@curry] ~b -> fun[@curry] ~c -> ()
  in
  let bar = (foo ~b:"hello" : @ local) in
  let res = bar ~a:"world" in
  res
[%%expect.warn {|
File "_", line 4, characters 6-9:
Warning 26 [unused-var]: unused variable bar.
|}]
[%%expect.error {|
File "_", line 4, characters 13-27:
Error: This application is complete, but surplus arguments were provided afterwards.
       When passing or calling local values, extra arguments are passed in a separate application.
Hint: Try splitting the application in two. The arguments that come
after a in the function's type should be applied separately.
|}]

type t = (int -> 'f) as 'f
[%%expect.type {|
type t = int -> 'a as 'a
|}]
