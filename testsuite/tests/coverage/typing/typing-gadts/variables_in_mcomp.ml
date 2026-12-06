(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-gadts/variables_in_mcomp.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

module M = struct
  type 'a s = 'a
  type t = T : 'a s -> t
end
[%%expect.type {|
module M : sig type 'a s = 'a type t = T : 'a s -> t end
|}]

module N = struct
  type 'a s = 'a
  type t = T : 'a s -> t
end
[%%expect.type {|
module N : sig type 'a s = 'a type t = T : 'a s -> t end
|}]

type (_, _) eq = Refl : ('a, 'a) eq
[%%expect.type {|
type (_, _) eq = Refl : ('a, 'a) eq
|}]

let f (x : (M.t, N.t) eq)=
  match x with
  | Refl -> ()
[%%expect.type {|
val f : (M.t, N.t) eq -> unit
|}]


