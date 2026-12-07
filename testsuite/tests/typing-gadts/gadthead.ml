(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

module M : sig
  type t
  val x : t
  val print : t -> unit
end = struct
  type t = string
  let x = "hello"
  let print = print_endline
end

type _ g = I : int g
[%%expect.type {|
type _ g = I : int g
|}]

let g (x : M.t) =
  match x with I -> M.print I
[%%expect.error {|
Line 2, characters 15-16:
2 |   match x with I -> M.print I
                   ^
Error: This pattern matches values of type "'a g"
       but a pattern was expected which matches values of type "M.t"
|}]
let () = g M.x
[%%expect.error {|
Line 1, characters 9-10:
1 | let () = g M.x
             ^
Error: Unbound value "g"
|}]
[%%expect.type {|
|}]
