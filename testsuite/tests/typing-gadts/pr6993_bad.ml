(* TEST
 oxpect;
*)

type (_, _) eqp = Y : ('a, 'a) eqp | N : string -> ('a, 'b) eqp
let f : ('a list, 'a) eqp -> unit = function N s -> print_string s
[%%expect.warn {|
Line 1, characters 36-66:
1 | let f : ('a list, 'a) eqp -> unit = function N s -> print_string s
                                        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "Y"
|}];;

module rec A :  sig type t = B.t list end =
  struct type t = B.t list end
and B : sig  type t val eq : (B.t list, t) eqp end =
  struct
    type t = A.t
    let eq = Y
  end;;

f B.eq;;

[%%expect.output {|
Fatal error: exception Match_failure("", 1, 36)
[Process exit 2]
|}]
[%%expect.type {|
- : unit
|}];;
