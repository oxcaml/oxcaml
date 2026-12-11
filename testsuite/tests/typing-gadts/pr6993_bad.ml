(* TEST
 oxpect;
*)
(* [Some (f ())], or [None] after printing the exception that [f ()]
   raises, as the toplevel would, so that the items after it run too *)
let catch f =
  match f () with
  | x -> Some x
  | exception e ->
     Printf.printf "Exception: %s.\n" (Printexc.to_string e);
     None
[%%expect.type {|
val catch : (unit -> 'a) -> 'a option
|}];;


type (_, _) eqp = Y : ('a, 'a) eqp | N : string -> ('a, 'b) eqp
let f : ('a list, 'a) eqp -> unit = function N s -> print_string s;;

module rec A :  sig type t = B.t list end =
  struct type t = B.t list end
and B : sig  type t val eq : (B.t list, t) eqp end =
  struct
    type t = A.t
    let eq = Y
  end;;

catch @@ fun () -> f B.eq;;

[%%expect.warn {|
Line 2, characters 36-66:
2 | let f : ('a list, 'a) eqp -> unit = function N s -> print_string s;;
                                        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "Y"
|}]
[%%expect.output {|
Exception: File "", line 2, characters 36-41: Pattern matching failed.
|}]
[%%expect.type {|
type (_, _) eqp = Y : ('a, 'a) eqp | N : string -> ('a, 'b) eqp
val f : ('a list, 'a) eqp -> unit
module rec A : sig type t = B.t list end
and B : sig type t val eq : (B.t list, t) eqp end
- : unit option
|}];;
