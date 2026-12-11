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


type s = [`A | `B] and sub = [`B];;
type +'a t = T : [< `Conj of 'a & sub | `Other of string] -> 'a t;; (* ok *)

let f (T (`Other msg) : s t) = print_string msg;;
let _ = catch @@ fun () -> f (T (`Conj `B) :> s t);; (* warn *)
[%%expect.warn {|
Line 4, characters 6-28:
4 | let f (T (`Other msg) : s t) = print_string msg;;
          ^^^^^^^^^^^^^^^^^^^^^^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "T (`Conj _)"
|}]
[%%expect.output {|
Exception: File "", line 4, characters 6-11: Pattern matching failed.
|}]
[%%expect.type {|
type s = [ `A | `B ]
and sub = [ `B ]
type +'a t = T : [< `Conj of 'a & sub | `Other of string ] -> 'a t
val f : s t -> unit
- : unit option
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

let _ = catch @@ fun () -> M.(match x with T (`Other msg) -> print_string msg);; (* warn *)
[%%expect.output {|
Exception: File "", line 11, characters 30-35: Pattern matching failed.
|}]
[%%expect.warn {|
Line 11, characters 30-77:
11 | let _ = catch @@ fun () -> M.(match x with T (`Other msg) -> print_string msg);; (* warn *)
                                   ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "T (`Conj _)"
|}]
[%%expect.type {|
module M :
  sig
    type s
    type t = T : [< `Conj of int & s | `Other of string ] -> t
    val x : t
  end
- : unit option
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

let _ = catch @@ fun () -> M.(e { ex = fun (`Other msg) -> print_string msg });; (* warn *)
[%%expect.output {|
Exception: File "", line 13, characters 43-48: Pattern matching failed.
|}]
[%%expect.warn {|
Line 13, characters 43-55:
13 | let _ = catch @@ fun () -> M.(e { ex = fun (`Other msg) -> print_string msg });; (* warn *)
                                                ^^^^^^^^^^^^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "`Conj _"
|}]
[%%expect.type {|
module M :
  sig
    type s
    type elim = {
      ex : 'a. ([< `Conj of int & s | `Other of string ] as 'a) -> unit;
    }
    val e : elim -> unit
  end
- : unit option
|}];;
