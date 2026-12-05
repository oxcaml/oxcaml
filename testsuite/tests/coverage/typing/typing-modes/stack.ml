(* TEST
flags += "-extension comprehensions";
stack-allocation;
oxpect;
*)

(* From testsuite/tests/typing-modes/stack.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(* Allocations that are not supported for stack *)
let f () = stack_ [i for i = 0 to 9]
[%%expect.error {|
File "_", line 1, characters 18-36:
Error: Stack allocating list comprehensions is not yet supported;
       they are currently always heap allocated.
|}]

let f () = stack_ [|i for i = 0 to 9|]
[%%expect.error {|
File "_", line 1, characters 18-38:
Error: Stack allocating array comprehensions is not yet supported;
       they are currently always heap allocated.
|}]

class foo cla = object method bar = stack_ {< >} end
[%%expect.error {|
File "_", line 1, characters 43-48:
Error: Stack allocating objects is not yet supported;
       they are currently always heap allocated.
|}]

let f() = stack_ (object end)
[%%expect.error {|
File "_", line 1, characters 17-29:
Error: Stack allocating objects is not yet supported;
       they are currently always heap allocated.
|}]

let f() = stack_ (lazy "hello")
[%%expect.error {|
File "_", line 1, characters 17-31:
Error: Stack allocating lazy expressions is not yet supported;
       they are currently always heap allocated.
|}]

module M = struct end
[%%expect.type {|
module M : sig end
|}]
module type S = sig end
[%%expect.type {|
module type S = sig end
|}]

let f() = stack_ (module M : S)
[%%expect.error {|
File "_", line 1, characters 17-31:
Error: Stack allocating modules is not yet supported;
       they are currently always heap allocated.
|}]

let f() = stack_ 42
[%%expect.error {|
File "_", line 1, characters 17-19:
Error: Stack allocating literals is not supported;
       they are not allocated at runtime. 
|}]

let f() = stack_ [%src_pos]
[%%expect.error {|
File "_", line 1, characters 17-27:
Error: Stack allocating source position literals is not supported;
       they are not allocated at runtime. 
|}]

let f() = stack_ #()
[%%expect.error {|
File "_", line 1, characters 17-20:
Error: Stack allocating unboxed unit literals is not supported;
       they are not allocated at runtime. 
|}]

let f() = stack_ #true
[%%expect.error {|
File "_", line 1, characters 17-22:
Error: Stack allocating unboxed boolean literals is not supported;
       they are not allocated at runtime. 
|}]
