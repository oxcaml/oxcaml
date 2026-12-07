(* TEST
 oxpect;
*)

type s = [`A | `B] and sub = [`B];;
type +'a t = T : [< `Conj of 'a & sub | `Other of string] -> 'a t;; (* ok *)

let f (T (`Other msg) : s t) = print_string msg
[%%expect.warn {|
Line 1, characters 6-28:
1 | let f (T (`Other msg) : s t) = print_string msg
          ^^^^^^^^^^^^^^^^^^^^^^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "T (`Conj _)"
|}];;
let _ = f (T (`Conj `B) :> s t);; (* warn *)
[%%expect.output {|
Fatal error: exception Match_failure("", 1, 6)
[Process exit 2]
|}]
[%%expect.type {|
- : unit
|}];;

module M : sig
  type s
  type t = T : [< `Conj of int & s | `Other of string] -> t
  val x : t
end = struct
  type s = int
  type t = T : [< `Conj of int | `Other of string] -> t
  let x = T (`Conj 42)
end;;

let () = M.(match x with T (`Other msg) -> print_string msg);; (* warn *)
[%%expect.warn {|
Line 1, characters 12-59:
1 | let () = M.(match x with T (`Other msg) -> print_string msg);; (* warn *)
                ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "T (`Conj _)"
|}]
[%%expect.type {|
|}];;


module M : sig
  type s
  type elim =
      { ex : 'a . ([<`Conj of int & s | `Other of string] as 'a) -> unit }
  val e : elim -> unit
end = struct
  type s = int
  type elim =
      { ex : 'a . (([<`Conj of int | `Other of string] as 'a) -> unit) }
  let e { ex } = ex (`Conj 42 : [`Conj of int])
end;;

let () = M.(e { ex = fun (`Other msg) -> print_string msg });; (* warn *)
[%%expect.warn {|
Line 1, characters 25-37:
1 | let () = M.(e { ex = fun (`Other msg) -> print_string msg });; (* warn *)
                             ^^^^^^^^^^^^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "`Conj _"
|}]
[%%expect.type {|
|}];;
