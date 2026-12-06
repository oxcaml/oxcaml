(* TEST
 flags = "-extension unique -extension mode_polymorphism_alpha -extension mode_polymorphism_printing";
 oxpect;
*)

(* From testsuite/tests/typing-mode-polymorphism/currying_implied.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

let both_branches g x = if x then g else (fun y -> y)
[%%expect.type {|
val both_branches :
  ('a @ ([< 'm] as 'n) -> 'a @ ([> 'm] as 'o)) @ [< 'p & global] ->
  bool @ 'q -> ('a @ 'n -> 'a @ 'o) @ [> 'p | dynamic]
|}]


let aliased_return (o : < m : 't > as 'o) : 't = fun a b -> ignore (a, b); o
[%%expect.type {|
val aliased_return :
  (< m : 'c @ [< global many uncontended forkable unyielding read_write] ->
         'd @ [< global many uncontended forkable unyielding read_write] ->
         'a @ [> 'm mod global many forkable unyielding] as 'b >
   as 'a) @ [< 'm mod aliased] ->
  'b @ [> close('m) mod many | stateful]
|}]


module M : sig
  val f : (< m : 'c -> 'd -> 'a > as 'a) @ contended -> 'c -> 'd -> 'a
end = struct
  let f = aliased_return
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       ...
       Values do not match:
         val f :
           (< m : 'c @ [< global many uncontended forkable unyielding read_write] ->
                  'd @ [< global many uncontended forkable unyielding read_write] ->
                  'a @ [> 'm mod global many forkable unyielding] as 'b >
            as 'a) @ [< 'm mod aliased] ->
           'b @ [> close('m) mod many | stateful]
       is not included in
         val f : (< m : 'c -> 'd -> 'a > as 'a) @ contended -> 'c -> 'd -> 'a
       The type
         (< m : 'c @ [< global many uncontended forkable unyielding read_write > aliased nonportable stateful dynamic] ->
                ('d @ [< global many uncontended forkable unyielding read_write > aliased nonportable stateful dynamic] ->
                 'a @ [< global uncontended read_write > 'm mod global many forkable unyielding | nonportable stateful dynamic]) @ [< global many forkable unyielding > nonportable stateful dynamic]
                as 'b >
          as 'a) @ [< 'm mod aliased & uncontended read_write] ->
         'b @ [> close('m) mod many | nonportable stateful]
       is not compatible with the type
         (< m : 'c -> 'd -> 'e > as 'e) @ contended -> 'c -> 'd -> 'e
       The argument mode was expected to be uncontended but is contended
       File "<phrase_2>", line 1, characters 2-70: Expected declaration
       File "<phrase_2>", line 3, characters 6-7: Actual declaration
|}]

