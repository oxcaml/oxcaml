(* TEST
 flags = "-extension comprehensions";
 oxpect;
*)
[@@@oxpect.stop_after "lambda"];;

(******************************************************************************
 *                        ******** ATTENTION! ********                        *
 *                                                                            *
 * This file should be kept in sync with the files                            *
 * "array_comprehensions_pure.ml" and "iarray_comprehensions_pure.ml".  If    *
 * you're adding a test to one, add it to the others as well; if the test     *
 * output changes in one file and not the others (except as documented in     *
 * comments), this is a bug.                                                  *
 ******************************************************************************)

(******************************************************************************)
(**** Basic behavior ****)

[i for i = 0 to 9];;
[%%expect.type {|
- : int list
|}];;

[i for i = 9 downto 0];;
[%%expect.type {|
- : int list
|}];;

[s for s in ["hello"; "world"; "!"]];;
[%%expect.type {|
- : string list
|}];;

[i,s for i = 0 to 3 and s in ['a'; 'b'; 'c']];;
[%%expect.type {|
- : (int * char) list
|}];;

[i,s for i = 0 to 3 for s in ['a'; 'b'; 'c']];;
[%%expect.type {|
- : (int * char) list
|}];;

[i,j for i = 1 to 3 for j in [i*10; i*100]];;
[%%expect.type {|
- : (int * int) list
|}];;

[x for xs in [["this"; "is"; "one"];
              ["way"];
              ["to"; "flatten"];
              ["a"; "nested"; "list"]]
   for x in xs];;
[%%expect.type {|
- : string list
|}];;

[i for i = 0 to 10 when i mod 2 = 0];;
[%%expect.type {|
- : int list
|}];;

[() for _ = 1 to 10];;
[%%expect.type {|
- : unit list
|}];;

(******************************************************************************)
(**** More complex behavior ****)

let pythagorean_triples n =
  [a,b,c for a = 1 to n for b = a to n for c = b to n when a*a + b*b = c*c]
in
pythagorean_triples 10;;
[%%expect.type {|
- : (int * int * int) list
|}];;

let tails xs =
  List.fold_right (fun hd tls -> (hd :: List.hd tls) :: tls) xs [[]]
in
let sum = List.fold_left ( + ) 0 in
[sum xs for xs in tails [1; 20; 300; 4_000; 50_000; 600_000; 7_000_000]];;
[%%expect.type {|
- : int list
|}];;

let xs = [2;7;18;28] in
[x + 1000*y for x in xs and y in xs];;
[%%expect.type {|
- : int list
|}];;

(******************************************************************************)
(**** Edge cases ****)

[42 when true];;
[%%expect.type {|
- : int list
|}];;

[42 when false];;
[%%expect.type {|
- : int list
|}];;

[x for x in []];;
[%%expect.type {|
- : 'a list
|}];;

[i for i = 0 to -1];;
[%%expect.type {|
- : int list
|}];;

[i for i = 0 downto 1];;
[%%expect.type {|
- : int list
|}];;

[i for i = 0 to 0];;
[%%expect.type {|
- : int list
|}];;

[i for i = 0 downto 0];;
[%%expect.type {|
- : int list
|}];;

(* This would take ~forever if the empty list were iterated over later; however,
   for arrays, using [and] lets us get more flexibility (see below). *)
[i,j,k for i in [] for j = 0 to Int.max_int for k = 0 downto Int.min_int];;
[%%expect.type {|
- : ('a * int * int) list
|}];;

(* This would take ~forever for lists if the empty list were iterated over
   later, but works no matter where the empty array is, ; see
   "(i)array_comprehensions_special.ml" for more nuance on what can happen here
   with arrays. *)
[i,j,k for i in [] and j = 0 to Int.max_int and k = 0 downto Int.min_int];;
[%%expect.type {|
- : ('a * int * int) list
|}];;

[x for x in ["one"; "two"; "three"] for x in [10; 20; 30]];;
[%%expect.warn {|
Line 1, characters 7-8:
1 | [x for x in ["one"; "two"; "three"] for x in [10; 20; 30]];;
           ^
Warning 26 [unused-var]: unused variable "x".
|}]
[%%expect.type {|
- : int list
|}];;

(******************************************************************************)
(**** Variable shadowing ****)

(* QuickCheck found that Python doesn't shadow variables in list comprehensions;
   instead, using the same variable name as the binder in two `for`-clauses
   doesn't shadow, but rather overwrites the same mutable cell.  To confirm that
   we handle the subtle issue of shadowing correctly, we preserve here the cases
   that Python does not, as found by QuickCheck. *)

(* Python: {v
     [a for a in [0] for a in [1]] == [1]
   v} *)
[a for a in [0] for a in [1]];;
[%%expect.warn {|
Line 1, characters 7-8:
1 | [a for a in [0] for a in [1]];;
           ^
Warning 26 [unused-var]: unused variable "a".
|}]
[%%expect.type {|
- : int list
|}];;

(* Python: {v
     [(a, b)
        for b in [0]
        for _ in [0, 0]
        for a in [b]
        for b in range(0, -2, -1)]
     == [(0, 0), (0, -1), (-1, 0), (-1, -1)]
   v} *)
[(a, b) for b in [0] for _ in [0; 0] for a in [b] and b = 0 downto -1];;
[%%expect.type {|
- : (int * int) list
|}];;

(* Python: {v
     [(a, b) for b in [1] for b in [0] for a in []b]] == [(0, 0)
   v} *)
[(a, b) for b in [1] for b in [0] and a in [b]];;
[%%expect.type {|
- : (int * int) list
|}];;

(* Python: {v
     [a for a in [1] for _ in [0, 0] if a > 0 for a in [0]] == [0]
   v} *)
[a for a in [1] and _ in [0; 0] when a > 0 for a in [0]];;
[%%expect.type {|
- : int list
|}];;

(* Python: {v
     [a for a in [0] for _ in [0, 0] for a in [a, 1]] == [0, 1, 1, 1]
   v} *)
[a for a in [0] and _ in [0; 0] for a in [a; 1]];;
[%%expect.type {|
- : int list
|}];;

(******************************************************************************)
(**** Bugs found by QuickCheck ****)

(* At one time, this was correctly returning a singleton list as a list
   comprehension, but incorrectly returning the empty array as an array
   comprehension. *)
[() for _ = 0 to 0];
[%%expect.type {|
- : unit list
|}];;

(******************************************************************************)
(**** Errors ****)

(* Can't iterate over non-lists *)

[x for x in 100];;
[%%expect.error {|
Line 1, characters 12-15:
1 | [x for x in 100];;
                ^^^
Error: The constant "100" has type "int" but an expression was expected of type
         "'a list"
       because it is in a for-in iterator in a list comprehension
|}]
[%%expect.type {|
|}];;

(* No mixing lists and arrays *)

[x for x in [||]];;
[%%expect.error {|
Line 1, characters 12-16:
1 | [x for x in [||]];;
                ^^^^
Error: This expression has type "'a array"
       but an expression was expected of type "'b list"
       because it is in a for-in iterator in a list comprehension
|}]
[%%expect.type {|
|}];;

(* As above, but don't trigger type-based disambiguation; this is invisible for
   list comprehensions but affects the error message for array comprehensions *)
let empty = [||] in
[x for x in empty];;
[%%expect.error {|
Line 2, characters 12-17:
2 | [x for x in empty];;
                ^^^^^
Error: The value "empty" has type "'a array"
       but an expression was expected of type "'b list"
       because it is in a for-in iterator in a list comprehension
|}]
[%%expect.type {|
|}];;

Array.length [i for i = 0 to 3];;
[%%expect.error {|
Line 1, characters 13-31:
1 | Array.length [i for i = 0 to 3];;
                 ^^^^^^^^^^^^^^^^^^
Error: This expression has type "'a list"
       but an expression was expected of type "'b array"
|}]
[%%expect.type {|
|}];;

(* to/downto are only for ints *)

[x for x = 1.5 to 4.2];;
[%%expect.error {|
Line 1, characters 11-14:
1 | [x for x = 1.5 to 4.2];;
               ^^^
Error: The constant "1.5" has type "float" but an expression was expected of type
         "int"
       because it is in a range-based for iterator start index in a comprehension
|}]
[%%expect.type {|
|}];;

[x for x = 4.2 downto 1.5];;
[%%expect.error {|
Line 1, characters 11-14:
1 | [x for x = 4.2 downto 1.5];;
               ^^^
Error: The constant "4.2" has type "float" but an expression was expected of type
         "int"
       because it is in a range-based for iterator start index in a comprehension
|}]
[%%expect.type {|
|}];;

(* Using first-class module patterns isn't supported yet *)

module type S = sig
  type t
  val x : t
end;;

let t = (module struct
  type t = int
  let x = 3
end : S);;
[%%expect.type {|
module type S = sig type t val x : t end
val t : (module S)
|}];;

[ M.x for (module M : S) in [ t ] ];;
[%%expect.error {|
Line 1, characters 18-19:
1 | [ M.x for (module M : S) in [ t ] ];;
                      ^
Error: Modules are not allowed in this pattern.
|}]
[%%expect.type {|
|}];;

[ M.x
  for (module M : S) in
  [ (module struct
        type t = int
        let x = 3
      end : S)
  ]
];;
[%%expect.error {|
Line 2, characters 14-15:
2 |   for (module M : S) in
                  ^
Error: Modules are not allowed in this pattern.
|}]
[%%expect.type {|
|}];;

[ M.x
  for (module M : S) in
  [ (let t = t in
      t)
  ]
];;
[%%expect.error {|
Line 2, characters 14-15:
2 |   for (module M : S) in
                  ^
Error: Modules are not allowed in this pattern.
|}]
[%%expect.type {|
|}];;

(* No duplicating variables in a for-and clause *)

[i for i = 1 to 3 and i = 3 downto 1];;
[%%expect.error {|
Line 1, characters 0-37:
1 | [i for i = 1 to 3 and i = 3 downto 1];;
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Variable "i" is bound several times in this matching
|}]
[%%expect.type {|
|}];;

[i for i = 1 to 3 and i in [10; 20; 30]];;
[%%expect.error {|
Line 1, characters 22-23:
1 | [i for i = 1 to 3 and i in [10; 20; 30]];;
                          ^
Error: Variable "i" is bound several times in this matching
|}]
[%%expect.type {|
|}];;

[i for i in [1; 2; 3] and i = 3 downto 1];;
[%%expect.error {|
Line 1, characters 0-41:
1 | [i for i in [1; 2; 3] and i = 3 downto 1];;
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Variable "i" is bound several times in this matching
|}]
[%%expect.type {|
|}];;

[i for i in [1; 2; 3] and i in [10; 20; 30]];;
[%%expect.error {|
Line 1, characters 26-27:
1 | [i for i in [1; 2; 3] and i in [10; 20; 30]];;
                              ^
Error: Variable "i" is bound several times in this matching
|}]
[%%expect.type {|
|}];;

[i for i, j in [1, 10; 2, 20; 3, 30] and k, i in [10, 1; 20, 2; 30, 3]];
[%%expect.error {|
Line 1, characters 44-45:
1 | [i for i, j in [1, 10; 2, 20; 3, 30] and k, i in [10, 1; 20, 2; 30, 3]];
                                                ^
Error: Variable "i" is bound several times in this matching
|}]
[%%expect.type {|
|}];;

(* Variables bind from left to right, not right to left *)

[outer,inner for outer = inner to 3 for inner = 1 to 3];;
[%%expect.error {|
Line 1, characters 25-30:
1 | [outer,inner for outer = inner to 3 for inner = 1 to 3];;
                             ^^^^^
Error: Unbound value "inner"
Hint:   Did you mean "incr"?
|}]
[%%expect.type {|
|}];;

(* The element type is handled correctly *)

true :: [i for i = 0 to 10];;
[%%expect.error {|
Line 1, characters 9-10:
1 | true :: [i for i = 0 to 10];;
             ^
Error: The value "i" has type "int" but an expression was expected of type "bool"
|}]
[%%expect.type {|
|}];;

(******************************************************************************)
(**** Test that types are being propagated inwards correctly ****)

(* Prepare a module for later use *)
module M = struct
  type t = A | B
end;;
[%%expect.type {|
module M : sig type t = A | B end
|}];;

let x : M.t list  = [A for _ = 1 to 3];;
[%%expect.type {|
val x : M.t list
|}];;

[A for _ = 1 to 3];;
[%%expect.error {|
Line 1, characters 1-2:
1 | [A for _ = 1 to 3];;
     ^
Error: Unbound constructor "A"
|}]
[%%expect.type {|
|}];;

M.B :: [A for _ = 1 to 3];;
[%%expect.type {|
- : M.t list
|}];;
