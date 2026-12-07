(* TEST
 oxpect;
*)

type (_, _) comp =
  | Eq : ('a, 'a) comp
  | Diff : ('a, 'b) comp
;;

module U = struct type t = T end;;

module M : sig
  type t = T
  val comp : (U.t, t) comp
end = struct
  include U
  let comp = Eq
end;;

match M.comp with | Diff -> false;;
[%%expect.warn {|
Line 1, characters 0-33:
1 | match M.comp with | Diff -> false;;
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "Eq"
|}]
[%%expect.output {|
Fatal error: exception Match_failure("", 1, 0)
[Process exit 2]
|}]
[%%expect.type {|
- : bool
|}];;

module U = struct type t = {x : int} end;;

module M : sig
  type t = {x : int}
  val comp : (U.t, t) comp
end = struct
  include U
  let comp = Eq
end;;

match M.comp with | Diff -> false;;
[%%expect.warn {|
Line 1, characters 0-33:
1 | match M.comp with | Diff -> false;;
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "Eq"
|}]
[%%expect.type {|
- : bool
|}];;
