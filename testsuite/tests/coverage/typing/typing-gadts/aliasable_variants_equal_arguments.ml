(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-gadts/aliasable_variants_equal_arguments.ml, an expect test. *)

(* [X.t] and [Y.t] are variants of functor parameters, which may be equal, so
   matching [Refl] needs their arguments to be compatible. Here ['b] is [int]
   and ['b id] expands to the very same [int], so the arguments are equal and
   the match is accepted. *)

type (_, _) eq = Refl : ('a, 'a) eq
[%%expect.type {|
type (_, _) eq = Refl : ('a, 'a) eq
|}]
type 'a id = 'a
[%%expect.type {|
type 'a id = 'a
|}]
module F (X : sig type 'a t = A of 'a end) (Y : sig type 'a t = A of 'a end) =
struct
  let f (x : 'b) (w : ('b X.t, 'b id Y.t) eq) =
    ignore (x + 1);
    match w with Refl -> ()
end
[%%expect.type {|
module F :
  functor (X : sig type 'a t = A of 'a end) (Y : sig type 'a t = A of 'a end)
    -> sig val f : int -> (int X.t, int id Y.t) eq -> unit end
|}]


(* With arguments [int] and [string], [X.t] and [Y.t] can't be equal. *)

module F (X : sig type 'a t = A of 'a end) (Y : sig type 'a t = A of 'a end) =
struct
  let f (w : (int X.t, string id Y.t) eq) = match w with Refl -> ()
end
[%%expect.error {|
File "_", line 2, characters 57-61:
Error: This pattern matches values of type (int X.t, int X.t) eq
       but a pattern was expected which matches values of type
         (int X.t, string id Y.t) eq
       Type int X.t is not compatible with type string id Y.t
|}]

