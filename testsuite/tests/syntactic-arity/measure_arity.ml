(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

[@@@ocaml.warning "-5-8"]

(* A series of tests that observe the syntactic arity of a function,
   by constructing functions whose pattern matching involves side
   effects.

   The tests are the same in each numbered section, so please change
   them everywhere if you change them in one place.
 *)


(* I. Measuring arity with lazy patterns *)

type t = int lazy_t

let measure_arity f =
  let exception Arity of int in
  let bot = lazy (assert false) in
  let ret d = lazy (raise (Arity d)) in
  try
    f (ret 1);
    f (ret 2) bot;
    f (ret 3) bot bot;
    f (ret 4) bot bot bot;
    failwith "arity too large"
  with
  | Arity d -> d
;;

[%%expect.warn {|
Line 21, characters 4-13:
21 |     f (ret 1);
         ^^^^^^^^^
Warning 5 [ignored-partial-application]: this function application is partial,
  maybe some arguments are missing.

Line 22, characters 4-17:
22 |     f (ret 2) bot;
         ^^^^^^^^^^^^^
Warning 5 [ignored-partial-application]: this function application is partial,
  maybe some arguments are missing.

Line 23, characters 4-21:
23 |     f (ret 3) bot bot;
         ^^^^^^^^^^^^^^^^^
Warning 5 [ignored-partial-application]: this function application is partial,
  maybe some arguments are missing.
|}]
[%%expect.type {|
type t = int lazy_t
val measure_arity :
  ('a lazy_t -> 'b lazy_t -> 'c lazy_t -> 'd lazy_t -> 'e) @ local -> int
|}];;

let unary (lazy _ : t) = assert false;;
let arity = measure_arity unary;;
[%%expect.type {|
val unary : t -> 'a
val arity : int
|}];;

let fun_lambda = fun (lazy _ : t) (lazy _ : t) -> assert false;;
let arity = measure_arity fun_lambda;;
[%%expect.type {|
val fun_lambda : t -> (t -> 'a) @ local
val arity : int
|}];;

let nested_arity = fun (lazy _ : t) -> fun (lazy _ : t) -> assert false;;
let arity1 = measure_arity nested_arity;;
let arity2 = measure_arity (nested_arity (lazy 0));;
[%%expect.type {|
val nested_arity : t -> t -> 'a
val arity1 : int
val arity2 : int
|}];;

let fun_lambda_with_function_body =
  fun (lazy _ : t) (lazy _ : t) -> function (lazy _ : t) -> assert false;;
let arity = measure_arity fun_lambda_with_function_body;;
[%%expect.type {|
val fun_lambda_with_function_body : t -> (t -> t -> 'a) @ local
val arity : int
|}];;

let function_body_single_case (lazy _ : t) (lazy _ : t) = function
  | (lazy _ : t) -> assert false;;
let arity = measure_arity function_body_single_case;;
[%%expect.type {|
val function_body_single_case : t -> (t -> t -> 'a) @ local
val arity : int
|}];;

let function_body_constraint (lazy _ : t) (lazy _ : t) : _ = function
  | (lazy _ : t) -> assert false;;
let arity = measure_arity function_body_constraint;;
[%%expect.type {|
val function_body_constraint : t -> (t -> t -> 'a) @ local
val arity : int
|}];;

let function_body_multiple_cases (lazy _ : t) (lazy _ : t) = function
  | (lazy 2) -> (fun (lazy _ : t) -> assert false)
  | (lazy _ : t) -> (fun (lazy _ : t) -> assert false);;
let arity = measure_arity function_body_multiple_cases;;
[%%expect.type {|
val function_body_multiple_cases : t -> (t -> t -> t -> 'a) @ local
val arity : int
|}];;

let function_body_constraint_multiple_cases (lazy _ : t) (lazy _ : t) : _ =
  function
  | (lazy 2) -> (fun (lazy _ : t) -> assert false)
  | (lazy _ : t) -> (fun (lazy _ : t) -> assert false)
let arity = measure_arity function_body_constraint_multiple_cases
[%%expect.type {|
val function_body_constraint_multiple_cases :
  t -> (t -> t -> t -> 'a) @ local
val arity : int
|}];;

let function_body_coercion (lazy _ : t) (lazy _ : t) :> _ = function
  | (lazy 2) -> (fun (lazy _ : t) -> assert false)
  | (lazy _ : t) -> (fun (lazy _ : t) -> assert false)
let arity = measure_arity function_body_coercion
[%%expect.type {|
val function_body_coercion : t -> (t -> t -> t -> 'a) @ local
val arity : int
|}];;

let function_body_coercion_constraint (lazy _ : t) (lazy _ : t) : _ :> _ =
  function
  | (lazy 2) -> (fun (lazy _ : t) -> assert false)
  | (lazy _ : t) -> (fun (lazy _ : t) -> assert false)
let arity = measure_arity function_body_coercion_constraint
[%%expect.type {|
val function_body_coercion_constraint : t -> (t -> t -> t -> 'a) @ local
val arity : int
|}];;

(* partial application: applying a function with arity 3 yields a
  function with arity 2. *)
let partial_application (lazy _ : t) (lazy _ : t) = function
  | (lazy 2) -> (fun (lazy _ : t) -> assert false)
  | (lazy _ : t) -> (fun (lazy _ : t) -> assert false)
let arity1 = measure_arity partial_application
let arity2 = measure_arity (partial_application (lazy 0))
[%%expect.type {|
val partial_application : t -> (t -> t -> t -> 'a) @ local
val arity1 : int
val arity2 : int
|}];;

(* newtype doesn't interrupt arity *)
let f1 (type a) (lazy _ : t) (lazy _ : t) = (assert false : a)
let f2 (lazy _ : t) (type a) (lazy _ : t) = (assert false : a)
let f3 (lazy _ : t) (lazy _ : t) (type a) = (assert false : a)
let f4  (type a a) (lazy _ : t) (type a a) (lazy _ : t) (type a a) =
  assert false
let arity1 = measure_arity f1
let arity2 = measure_arity f2
let arity3 = measure_arity f3
let arity4 = measure_arity f4
[%%expect.type {|
val f1 : t -> (t -> 'a) @ local
val f2 : t -> (t -> 'a) @ local
val f3 : t -> (t -> 'a) @ local
val f4 : t -> (t -> 'a) @ local
val arity1 : int
val arity2 : int
val arity3 : int
val arity4 : int
|}];;

(* II. Measuring arity with non-exhaustive pattern matches  *)

type t = A | B | C

let measure_arity f =
  let exception Arity of int in
  let go arity g =
    try g () with Match_failure _ -> raise (Arity arity)
  in
  try
    go 1 (fun () -> f B);
    go 2 (fun () -> f B B);
    go 3 (fun () -> f B B B);
    go 4 (fun () -> f B B B B);
    failwith "arity too large"
  with
  | Arity arity -> arity
;;

[%%expect.warn {|
Line 9, characters 4-24:
9 |     go 1 (fun () -> f B);
        ^^^^^^^^^^^^^^^^^^^^
Warning 5 [ignored-partial-application]: this function application is partial,
  maybe some arguments are missing.

Line 10, characters 4-26:
10 |     go 2 (fun () -> f B B);
         ^^^^^^^^^^^^^^^^^^^^^^
Warning 5 [ignored-partial-application]: this function application is partial,
  maybe some arguments are missing.

Line 11, characters 4-28:
11 |     go 3 (fun () -> f B B B);
         ^^^^^^^^^^^^^^^^^^^^^^^^
Warning 5 [ignored-partial-application]: this function application is partial,
  maybe some arguments are missing.
|}]
[%%expect.type {|
type t = A | B | C
val measure_arity : (t -> t -> t -> t -> 'a) -> int
|}];;

let unary A = assert false;;
let arity = measure_arity unary;;
[%%expect.warn {|
Line 1, characters 10-11:
1 | let unary A = assert false;;
              ^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "(B|C)"
|}]
[%%expect.type {|
val unary : t -> 'a
val arity : int
|}];;

let fun_lambda = fun A A -> assert false;;
let arity = measure_arity fun_lambda;;
[%%expect.warn {|
Line 1, characters 23-24:
1 | let fun_lambda = fun A A -> assert false;;
                           ^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "(B|C)"

Line 1, characters 21-22:
1 | let fun_lambda = fun A A -> assert false;;
                         ^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "(B|C)"
|}]
[%%expect.type {|
val fun_lambda : t -> t -> 'a
val arity : int
|}];;

let nested_arity = fun A -> fun A -> assert false;;
let arity1 = measure_arity nested_arity;;
let arity2 = measure_arity (nested_arity A);;
[%%expect.warn {|
Line 1, characters 32-33:
1 | let nested_arity = fun A -> fun A -> assert false;;
                                    ^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "(B|C)"

Line 1, characters 23-24:
1 | let nested_arity = fun A -> fun A -> assert false;;
                           ^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "(B|C)"
|}]
[%%expect.type {|
val nested_arity : t -> t -> 'a
val arity1 : int
val arity2 : int
|}];;

let fun_lambda_with_function_body =
  fun A A -> function A -> assert false;;
let arity = measure_arity fun_lambda_with_function_body;;
[%%expect.warn {|
Line 2, characters 13-39:
2 |   fun A A -> function A -> assert false;;
                 ^^^^^^^^^^^^^^^^^^^^^^^^^^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "(B|C)"

Line 2, characters 8-9:
2 |   fun A A -> function A -> assert false;;
            ^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "(B|C)"

Line 2, characters 6-7:
2 |   fun A A -> function A -> assert false;;
          ^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "(B|C)"
|}]
[%%expect.type {|
val fun_lambda_with_function_body : t -> t -> t -> 'a
val arity : int
|}];;

let function_body_single_case A A = function
  | A -> assert false;;
let arity = measure_arity function_body_single_case;;
[%%expect.warn {|
Lines 1-2, characters 36-21:
1 | ....................................function
2 |   | A -> assert false..
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "(B|C)"

Line 1, characters 32-33:
1 | let function_body_single_case A A = function
                                    ^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "(B|C)"

Line 1, characters 30-31:
1 | let function_body_single_case A A = function
                                  ^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "(B|C)"
|}]
[%%expect.type {|
val function_body_single_case : t -> t -> t -> 'a
val arity : int
|}];;

let function_body_constraint A A : _ = function
  | A -> assert false;;
let arity = measure_arity function_body_constraint;;
[%%expect.warn {|
Lines 1-2, characters 39-21:
1 | .......................................function
2 |   | A -> assert false..
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "(B|C)"

Line 1, characters 31-32:
1 | let function_body_constraint A A : _ = function
                                   ^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "(B|C)"

Line 1, characters 29-30:
1 | let function_body_constraint A A : _ = function
                                 ^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "(B|C)"
|}]
[%%expect.type {|
val function_body_constraint : t -> t -> t -> 'a
val arity : int
|}];;

let function_body_multiple_cases A A = function
  | C -> (fun A -> assert false)
  | A -> (fun A -> assert false);;
let arity = measure_arity function_body_multiple_cases;;
[%%expect.warn {|
Line 2, characters 14-15:
2 |   | C -> (fun A -> assert false)
                  ^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "(B|C)"

Line 3, characters 14-15:
3 |   | A -> (fun A -> assert false);;
                  ^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "(B|C)"

Lines 1-3, characters 39-32:
1 | .......................................function
2 |   | C -> (fun A -> assert false)
3 |   | A -> (fun A -> assert false)..
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "B"

Line 1, characters 35-36:
1 | let function_body_multiple_cases A A = function
                                       ^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "(B|C)"

Line 1, characters 33-34:
1 | let function_body_multiple_cases A A = function
                                     ^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "(B|C)"
|}]
[%%expect.type {|
val function_body_multiple_cases : t -> t -> t -> t -> 'a
val arity : int
|}];;

let function_body_constraint_multiple_cases A A : _ = function
  | C -> (fun A -> assert false)
  | A -> (fun A -> assert false)
let arity = measure_arity function_body_constraint_multiple_cases
[%%expect.warn {|
Line 2, characters 14-15:
2 |   | C -> (fun A -> assert false)
                  ^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "(B|C)"

Line 3, characters 14-15:
3 |   | A -> (fun A -> assert false)
                  ^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "(B|C)"

Lines 1-3, characters 54-32:
1 | ......................................................function
2 |   | C -> (fun A -> assert false)
3 |   | A -> (fun A -> assert false)
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "B"

Line 1, characters 46-47:
1 | let function_body_constraint_multiple_cases A A : _ = function
                                                  ^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "(B|C)"

Line 1, characters 44-45:
1 | let function_body_constraint_multiple_cases A A : _ = function
                                                ^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "(B|C)"
|}]
[%%expect.type {|
val function_body_constraint_multiple_cases : t -> t -> t -> t -> 'a
val arity : int
|}];;

let function_body_coercion A A :> _ = function
  | C -> (fun A -> assert false)
  | A -> (fun A -> assert false)
let arity = measure_arity function_body_coercion
[%%expect.warn {|
Line 2, characters 14-15:
2 |   | C -> (fun A -> assert false)
                  ^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "(B|C)"

Line 3, characters 14-15:
3 |   | A -> (fun A -> assert false)
                  ^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "(B|C)"

Lines 1-3, characters 38-32:
1 | ......................................function
2 |   | C -> (fun A -> assert false)
3 |   | A -> (fun A -> assert false)
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "B"

Line 1, characters 29-30:
1 | let function_body_coercion A A :> _ = function
                                 ^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "(B|C)"

Line 1, characters 27-28:
1 | let function_body_coercion A A :> _ = function
                               ^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "(B|C)"
|}]
[%%expect.type {|
val function_body_coercion : t -> t -> t -> t -> 'a
val arity : int
|}];;

let function_body_coercion_constraint A A : _ :> _ = function
  | C -> (fun A -> assert false)
  | A -> (fun A -> assert false)
let arity = measure_arity function_body_coercion_constraint
[%%expect.warn {|
Line 2, characters 14-15:
2 |   | C -> (fun A -> assert false)
                  ^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "(B|C)"

Line 3, characters 14-15:
3 |   | A -> (fun A -> assert false)
                  ^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "(B|C)"

Lines 1-3, characters 53-32:
1 | .....................................................function
2 |   | C -> (fun A -> assert false)
3 |   | A -> (fun A -> assert false)
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "B"

Line 1, characters 40-41:
1 | let function_body_coercion_constraint A A : _ :> _ = function
                                            ^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "(B|C)"

Line 1, characters 38-39:
1 | let function_body_coercion_constraint A A : _ :> _ = function
                                          ^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "(B|C)"
|}]
[%%expect.type {|
val function_body_coercion_constraint : t -> t -> t -> t -> 'a
val arity : int
|}];;

(* partial application: applying a function with arity 3 yields a
  function with arity 2. *)
let partial_application A A = function
  | C -> (fun A -> assert false)
  | A -> (fun A -> assert false)
let arity1 = measure_arity partial_application
let arity2 = measure_arity (partial_application A)
[%%expect.warn {|
Line 2, characters 14-15:
2 |   | C -> (fun A -> assert false)
                  ^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "(B|C)"

Line 3, characters 14-15:
3 |   | A -> (fun A -> assert false)
                  ^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "(B|C)"

Lines 1-3, characters 30-32:
1 | ..............................function
2 |   | C -> (fun A -> assert false)
3 |   | A -> (fun A -> assert false)
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "B"

Line 1, characters 26-27:
1 | let partial_application A A = function
                              ^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "(B|C)"

Line 1, characters 24-25:
1 | let partial_application A A = function
                            ^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "(B|C)"
|}]
[%%expect.type {|
val partial_application : t -> t -> t -> t -> 'a
val arity1 : int
val arity2 : int
|}];;

(* newtype doesn't interrupt arity *)
let f1 (type a) A A = (assert false : a)
let f2 A (type a) A = (assert false : a)
let f3 A A (type a) = (assert false : a)
let f4  (type a a) A (type a a) A (type a a) = assert false
let arity1 = measure_arity f1
let arity2 = measure_arity f2
let arity3 = measure_arity f3
let arity4 = measure_arity f4
[%%expect.warn {|
Line 1, characters 18-19:
1 | let f1 (type a) A A = (assert false : a)
                      ^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "(B|C)"

Line 1, characters 16-17:
1 | let f1 (type a) A A = (assert false : a)
                    ^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "(B|C)"

Line 2, characters 18-19:
2 | let f2 A (type a) A = (assert false : a)
                      ^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "(B|C)"

Line 2, characters 7-8:
2 | let f2 A (type a) A = (assert false : a)
           ^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "(B|C)"

Line 3, characters 9-10:
3 | let f3 A A (type a) = (assert false : a)
             ^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "(B|C)"

Line 3, characters 7-8:
3 | let f3 A A (type a) = (assert false : a)
           ^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "(B|C)"

Line 4, characters 32-33:
4 | let f4  (type a a) A (type a a) A (type a a) = assert false
                                    ^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "(B|C)"

Line 4, characters 19-20:
4 | let f4  (type a a) A (type a a) A (type a a) = assert false
                       ^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "(B|C)"
|}]
[%%expect.type {|
val f1 : t -> t -> 'a
val f2 : t -> t -> 'a
val f3 : t -> t -> 'a
val f4 : t -> t -> 'a
val arity1 : int
val arity2 : int
val arity3 : int
val arity4 : int
|}];;

(* III. Measuring arity with mutable pattern matches  *)

exception Return of int

let return x = raise (Return x)

type t = { mutable x : int }
type nothing = |

let measure_arity f =
  let exception Arity of int in
  (* Measure arity by observing differences between the
     behavior of these applications:

     f  {x=2} {x=2} ... {x=2}
     f !!t     t  !!...  t

     Where t.x is set to 1 between the !!s, and set to 2 outside
     of the !!s.

     In the above example, if [f] is 2-ary, it will read the value of t.x as 1
     for the first two arguments. If it's 3-ary, it will read the value as 2.
  *)
  let go arity ~while_x_is_1 ~while_x_is_2 =
    let t = { x = 2 } in
    let answer1 =
      match f {x=2} {x=2} {x=2} {x=2} {x=2} with
      | exception Return r -> r
      | (_ : nothing) -> .
    in
    t.x <- 1;
    let answer2 =
      match while_x_is_1 f t with
      | exception Return r -> r
      | f' ->
          t.x <- 2;
          match while_x_is_2 f' t with
          | exception Return r -> r
          | (_ : nothing) -> .
    in
    if answer1 <> answer2
    then raise (Arity arity)
  in
  try
    let one   f t = f t in
    let two   f t = f t t in
    let three f t = f t t t in
    let four  f t = f t t t t in
    go 1 ~while_x_is_1:one   ~while_x_is_2:four;
    go 2 ~while_x_is_1:two   ~while_x_is_2:three;
    go 3 ~while_x_is_1:three ~while_x_is_2:two;
    go 4 ~while_x_is_1:four  ~while_x_is_2:one;
    failwith "arity too large"
  with
  | Arity arity -> arity
;;

[%%expect.type {|
exception Return of int
val return : int -> 'a
type t = { mutable x : int; }
type nothing = |
val measure_arity : (t -> t -> t -> t -> t -> nothing) -> int
|}];;

let unary {x} = return x;;
let arity = measure_arity unary;;
[%%expect.type {|
val unary : t -> 'a
val arity : int
|}];;

let fun_lambda = fun {x=x1} {x=x2} -> return (x1+x2);;
let arity = measure_arity fun_lambda;;
[%%expect.type {|
val fun_lambda : t -> t -> 'a
val arity : int
|}];;

let nested_arity = fun {x=x1} -> fun {x=x2} -> return (x1+x2);;
let arity1 = measure_arity nested_arity;;
let arity2 = measure_arity (nested_arity {x=7});;
[%%expect.type {|
val nested_arity : t -> t -> 'a
val arity1 : int
val arity2 : int
|}];;

let fun_lambda_with_function_body =
  fun {x=x1} {x=x2} -> function {x=x3} -> return (x1+x2+x3);;
let arity = measure_arity fun_lambda_with_function_body;;
[%%expect.type {|
val fun_lambda_with_function_body : t -> t -> t -> 'a
val arity : int
|}];;

let function_body_single_case {x=x1} {x=x2} = function
  | {x=x3} -> return (x1+x2+x3);;
let arity = measure_arity function_body_single_case;;
[%%expect.type {|
val function_body_single_case : t -> t -> t -> 'a
val arity : int
|}];;

let function_body_constraint {x=x1} {x=x2} : _ = function
  | {x=x3} -> return (x1+x2+x3);;
let arity = measure_arity function_body_constraint;;
[%%expect.type {|
val function_body_constraint : t -> t -> t -> 'a
val arity : int
|}];;

let function_body_multiple_cases {x=x1} {x=x2} = function
  | {x=3} -> (fun {x=x3} -> return (x1+x2+x3))
  | {x=x3} -> (fun {x=x4} -> return (x1+x2+x3+x4));;
let arity = measure_arity function_body_multiple_cases;;
[%%expect.type {|
val function_body_multiple_cases : t -> t -> t -> t -> 'a
val arity : int
|}];;

let function_body_constraint_multiple_cases {x=x1} {x=x2} : _ = function
  | {x=3} -> (fun {x=x3} -> return (x1+x2+x3))
  | {x=x3} -> (fun {x=x4} -> return (x1+x2+x3+x4))
let arity = measure_arity function_body_constraint_multiple_cases
[%%expect.type {|
val function_body_constraint_multiple_cases : t -> t -> t -> t -> 'a
val arity : int
|}];;

let function_body_coercion {x=x1} {x=x2} :> _ = function
  | {x=0} -> (fun {x=x3} -> return (x1+x2+x3))
  | {x=x3} -> (fun {x=x4} -> return (x1+x2+x3+x4))
let arity = measure_arity function_body_coercion
[%%expect.type {|
val function_body_coercion : t -> t -> t -> t -> 'a
val arity : int
|}];;

let function_body_coercion_constraint {x=x1} {x=x2} : _ :> _ = function
  | {x=0} -> (fun {x=x3} -> return (x1+x2+x3))
  | {x=x3} -> (fun {x=x4} -> return (x1+x2+x3+x4))
let arity = measure_arity function_body_coercion_constraint
[%%expect.type {|
val function_body_coercion_constraint : t -> t -> t -> t -> 'a
val arity : int
|}];;

(* partial application: applying a function with arity 3 yields a
  function with arity 2. *)
let partial_application {x=x1} {x=x2} = function
  | {x=0} -> (fun {x=x3} -> return (x1+x2+x3))
  | {x=x3} -> (fun {x=x4} -> return (x1+x2+x3+x4))
let arity1 = measure_arity partial_application
let arity2 = measure_arity (partial_application {x=7})
[%%expect.type {|
val partial_application : t -> t -> t -> t -> 'a
val arity1 : int
val arity2 : int
|}];;

(* newtype doesn't interrupt arity *)
let f1 (type a) {x=x1} {x=x2} = return (x1+x2)
let f2 {x=x1} (type a) {x=x2} = return (x1+x2)
let f3 {x=x1} {x=x2} (type a) = return (x1+x2)
let f4  (type a a) {x=x1} (type a a) {x=x2} (type a a) = return (x1+x2)
let arity1 = measure_arity f1
let arity2 = measure_arity f2
let arity3 = measure_arity f3
let arity4 = measure_arity f4
[%%expect.type {|
val f1 : t -> t -> 'a
val f2 : t -> t -> 'a
val f3 : t -> t -> 'a
val f4 : t -> t -> 'a
val arity1 : int
val arity2 : int
val arity3 : int
val arity4 : int
|}];;
