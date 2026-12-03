(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-gadts/syntactic-arity.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

type nothing = |
[%%expect.type {|
type nothing = |
|}]
type (_, _) eq = Eq : ('a, 'a) eq
[%%expect.type {|
type (_, _) eq = Eq : ('a, 'a) eq
|}]
;;

(* This definition is a bit unusual, as [type a] is unified with a function type.
   This avoids unsoundness.
 *)
let ok (type a) ?opt:((Eq : (a, int -> int) eq) = assert false) () : a =
  function x -> x + 1
[%%expect.type {|
val ok :
  ('a : any) ('b : any). ?opt:('a -> 'b, int -> int) eq -> unit -> 'a -> 'b
|}]
;;

