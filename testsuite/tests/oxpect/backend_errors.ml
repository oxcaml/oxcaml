(* TEST
 oxpect;
*)

(* An error in the backend, such as a failed zero_alloc check, is about an
   item: the item is left out, as the toplevel leaves out a phrase that
   fails, and the rest is compiled and run. *)

module type Partial = sig
  val add : int -> int -> int [@@zero_alloc partial]
end

module Partial : Partial = struct let add x y = x + y end
[%%expect.error {|
Line 5, characters 42-53:
5 | module Partial : Partial = struct let add x y = x + y end
                                              ^^^^^^^^^^^
Error: Annotation check for zero_alloc failed on function Program.Partial.add (camlProgram__add_0_3_code).
       Partial applications of this function may allocate a closure on the heap.
       Hint: try marking the partial function "local", as in "'a -> ('b -> ... -> 'z) @ local".
|}]

let[@zero_alloc] f x = [x]
[%%expect.error {|
Line 1, characters 5-15:
1 | let[@zero_alloc] f x = [x]
         ^^^^^^^^^^
Error: Annotation check for zero_alloc failed on function Program.f (camlProgram__f_3_8_code).

Line 1, characters 23-26:
1 | let[@zero_alloc] f x = [x]
                           ^^^
Error: allocation of 24 bytes
|}]

let[@zero_alloc] g x = (x, x)
[%%expect.error {|
Line 1, characters 5-15:
1 | let[@zero_alloc] g x = (x, x)
         ^^^^^^^^^^
Error: Annotation check for zero_alloc failed on function Program.g (camlProgram__g_4_9_code).

Line 1, characters 23-29:
1 | let[@zero_alloc] g x = (x, x)
                           ^^^^^^
Error: allocation of 24 bytes
|}]

let () = print_endline "running"
[%%expect.output {|
running
|}]
