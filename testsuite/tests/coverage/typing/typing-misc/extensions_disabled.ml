(* TEST
 flags = "-extension-universe no_extensions";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-misc/extensions_disabled.ml, an expect test. *)

(* Constructs from language extensions are rejected when the extensions are
   disabled. *)

let f () = exclave_ (Some 1)
[%%expect.error {|
File "_", line 1, characters 11-28:
Error: The mode extension is disabled
       To enable it, pass the '-extension mode' flag
|}]


let f (g : ('a. 'a -> 'a) -> int) = g (fun x -> x)
[%%expect.error {|
File "_", line 1, characters 11-25:
Error: The polymorphic_parameters extension is disabled
       To enable it, pass the '-extension polymorphic_parameters' flag
|}]


let f = fun (g : 'a. 'a -> 'a) -> g 1
[%%expect.error {|
File "_", line 1, characters 8-37:
Error: The polymorphic_parameters extension is disabled
       To enable it, pass the '-extension polymorphic_parameters' flag
|}]


(* Without the uniqueness extension, toplevel expressions are not checked for
   uniqueness. *)
let x = ref 1
[%%expect.type {|
val x : int ref
|}];;
!x + 1;;

