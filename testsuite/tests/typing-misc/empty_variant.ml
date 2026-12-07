(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

(* empty variant *)
type t = |;;;;

let f (x:t) = match x with _ -> .;;

type m = A of t | B of int * t | C of {g:t}

let g (x:m) =
  match x with
  | A _ | B _ | C _ -> .

let f : t option -> int = function None -> 3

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
Lines 31-32, characters 8-18:
31 | ........match abc with
32 |         | A _ -> 1
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "C ()"
|}]

type nothing = |
type 'b t = A | B of 'b | C
let g (x:nothing t) = match x with A -> ()
[%%expect.warn {|
Line 3, characters 22-42:
3 | let g (x:nothing t) = match x with A -> ()
                          ^^^^^^^^^^^^^^^^^^^^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "C"
|}]
[%%expect.error {|
Line 2, characters 0-27:
2 | type 'b t = A | B of 'b | C
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Illegal shadowing of included type "t/2" by "t/1".
Line 17, characters 0-51:
17 | type ('a, 'b, 'c) t = | A of 'a | B of 'b | C of 'c
     ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Type "t/2" came from this include.
Lines 18-25, characters 0-3:
18 | module Runner : sig
19 |   val ac : f:((unit, _, unit) t -> unit) -> unit
20 | end = struct
21 |   let ac ~f =
22 |     f (A ());
23 |     f (C ());
24 |   ;;
25 | end
  The module "Runner" has no valid type if "t/2" is shadowed.
|}]
