(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

(* empty variant *)
type t = |;;
[%%expect.type {|
|}];;

let f (x:t) = match x with _ -> .
[%%expect.type {|
|}];;

type m = A of t | B of int * t | C of {g:t}
[%%expect.type {|
|}]

let g (x:m) =
  match x with
  | A _ | B _ | C _ -> .
[%%expect.type {|
|}]

let f : t option -> int = function None -> 3
[%%expect.type {|
|}]

type nothing = |
type ('a, 'b, 'c) t = | A of 'a | B of 'b | C of 'c
module Runner : sig
  val ac : f:((unit, _, unit) t -> unit) -> unit
end = struct
  let ac ~f =
    f (A ());
    f (C ());
  ;;
end

let f () =
  Runner.ac
    ~f:(fun (abc : (_,nothing,_) t) ->
      let value =
        match abc with
        | A _ -> 1
      in
      Printf.printf "%i\n" value
    )
[%%expect.warn {|
Lines 5-6, characters 8-18:
5 | ........match abc with
6 |         | A _ -> 1
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "C ()"
|}]
[%%expect.type {|
|}]

type nothing = |
type 'b t = A | B of 'b | C
[%%expect.error {|
Line 1, characters 0-27:
1 | type 'b t = A | B of 'b | C
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Illegal shadowing of included type "t/2" by "t/1".
Line 1, characters 0-51:
1 | type ('a, 'b, 'c) t = | A of 'a | B of 'b | C of 'c
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Type "t/2" came from this include.
Lines 1-8, characters 0-3:
1 | module Runner : sig
2 |   val ac : f:((unit, _, unit) t -> unit) -> unit
3 | end = struct
4 |   let ac ~f =
5 |     f (A ());
6 |     f (C ());
7 |   ;;
8 | end
  The module "Runner" has no valid type if "t/2" is shadowed.
|}]
let g (x:nothing t) = match x with A -> ()
[%%expect.warn {|
Line 1, characters 22-42:
1 | let g (x:nothing t) = match x with A -> ()
                          ^^^^^^^^^^^^^^^^^^^^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "C"
|}]
[%%expect.type {|
|}]
