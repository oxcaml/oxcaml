(* TEST
 flags = "-w -220";
 flags += " -w -53";
 oxpect;
*)

(* From testsuite/tests/typing-modes/forkable.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

let my_unforkable : (unit -> unit) @ unforkable = print_endline "Hello, world!"
[%%expect.error {|
File "_", line 1, characters 50-79:
Error: This expression has type unit but an expression was expected of type
         unit -> unit
       Hint: Did you forget to wrap the expression using fun () ->?
|}]

let storage = ref ""
[%%expect.type {|
val storage : string ref
|}]

let with_unforkable : ((string -> unit) @ local unforkable -> 'a) -> 'a =
  fun f -> f ((:=) storage)
[%%expect.type {|
val with_unforkable : ((string -> unit) @ local -> 'a) -> 'a
|}]

let run_forkable : (string -> unit) @ local forkable -> unit = fun f -> f "another string"
[%%expect.type {|
val run_forkable : (string -> unit) @ local forkable -> unit
|}]

let () = with_unforkable (fun k -> run_forkable k)
[%%expect.error {|
File "_", line 1, characters 48-49:
Error: This value is unforkable but is expected to be forkable.
|}]

(* Test [instance_prim] + mixed mode annots. *)
external requires_forkable : 'a @ local forkable -> (unit [@local_opt]) = "%ignore"
[%%expect.type {|
external requires_forkable : 'a @ local forkable -> (unit [@local_opt])
  = "%ignore"
|}]

let f1 x = requires_forkable x
[%%expect.type {|
val f1 : 'a -> unit
|}]
