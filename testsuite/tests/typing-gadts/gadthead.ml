(* TEST
 oxpect;
*)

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
File "_", line 1, characters 15-16:
Error: This pattern matches values of type 'a g
       but a pattern was expected which matches values of type M.t
|}]
let () = g M.x
[%%expect.error {|
File "_", line 1, characters 9-10:
Error: Unbound value g
|}]
[%%expect.type {|
|}]
