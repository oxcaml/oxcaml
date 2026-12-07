(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

(*** Record ***)

(* Expressions *)

module M = struct
  type r = { lbl : int }
end
;;

let before_a : M.r =
  { lbl = 3 }
;;

let a =
  let x = ({ M.lbl = 3 } : M.r) in
  x.lbl
;;

let after_a =
  let x = ({ M.lbl = 3 } : M.r) in
  { x with lbl = 4 }
;;
[%%expect.warn {|
Line 23, characters 2-20:
23 |   { x with lbl = 4 }
       ^^^^^^^^^^^^^^^^^^
Warning 23 [useless-record-with]: all the fields are explicitly listed in this record:
  the "with" clause is useless.
|}]

let b =
  let x = ({ contents = { M.lbl = 3 } } : M.r ref) in
  x := { lbl = 4 }
;;

let c =
  let x = ({ contents = { M.lbl = 3 } } : M.r ref) in
  !x.lbl
;;

let d =
  let x = ({ contents = { M.lbl = 3 } } : M.r ref) in
  x.contents <- { lbl = 4 }
;;

let e =
  let x = ({ contents = { M.lbl = 3 } } : M.r ref) in
  { x with contents = { lbl = 4 } }
;;
[%%expect.error {|
Line 18, characters 24-27:
18 |   { x with contents = { lbl = 4 } }
                             ^^^
Error: Unbound record field "lbl"
|}]

let f =
  let x = ({ contents = { M.lbl = 3 } } : M.r ref) in
  x.contents.lbl
;;

(* Patterns *)

let g (x : M.r) =
  match x with
  | { lbl = _ } -> ()
;;

let h x =
  match x with
  | (_ : M.r) -> ()
  | { lbl = _ } -> ()
;;
[%%expect.warn {|
Line 16, characters 4-15:
16 |   | { lbl = _ } -> ()
         ^^^^^^^^^^^
Warning 11 [redundant-case]: this match case is unused.
|}]

let i x =
  match x with
  | { lbl = _ } -> ()
  | (_ : M.r) -> ()
;;
[%%expect.error {|
Line 3, characters 6-9:
3 |   | { lbl = _ } -> ()
          ^^^
Error: Unbound record field "lbl"
|}]

let j x =
  match x with
  | (_ : M.r)
  | { lbl = _ } -> ()
;;
[%%expect.warn {|
Line 4, characters 4-15:
4 |   | { lbl = _ } -> ()
        ^^^^^^^^^^^
Warning 12 [redundant-subpat]: this sub-pattern is unused.
|}]

let k x =
  match x with
  | { lbl = _ }
  | (_ : M.r) -> ()
;;
[%%expect.error {|
Line 3, characters 6-9:
3 |   | { lbl = _ }
          ^^^
Error: Unbound record field "lbl"
|}]

let l (x : M.r ref) =
  match x with
  | { contents = { lbl = _ } } -> ()
;;

let m x =
  match x with
  | { contents = { lbl = _ } } -> ()
;;
[%%expect.error {|
Line 8, characters 19-22:
8 |   | { contents = { lbl = _ } } -> ()
                       ^^^
Error: Unbound record field "lbl"
|}]

let n x =
  match x with
  | (_ : M.r ref) -> ()
  | { contents = { lbl = _ } } -> ()
;;
[%%expect.warn {|
Line 4, characters 4-30:
4 |   | { contents = { lbl = _ } } -> ()
        ^^^^^^^^^^^^^^^^^^^^^^^^^^
Warning 11 [redundant-case]: this match case is unused.
|}]

let o x =
  match x with
  | { contents = { lbl = _ } } -> ()
  | (_ : M.r ref) -> ()
;;
[%%expect.error {|
Line 3, characters 19-22:
3 |   | { contents = { lbl = _ } } -> ()
                       ^^^
Error: Unbound record field "lbl"
|}]

let p x =
  match x with
  | (_ : M.r ref)
  | { contents = { lbl = _ } } -> ()
;;
[%%expect.warn {|
Line 4, characters 4-30:
4 |   | { contents = { lbl = _ } } -> ()
        ^^^^^^^^^^^^^^^^^^^^^^^^^^
Warning 12 [redundant-subpat]: this sub-pattern is unused.
|}]

let q x =
  match x with
  | { contents = { lbl = _ } }
  | (_ : M.r ref) -> ()
;;
[%%expect.error {|
Line 3, characters 19-22:
3 |   | { contents = { lbl = _ } }
                       ^^^
Error: Unbound record field "lbl"
|}]

let r arg =
  match arg with
  | (x : M.r ref) ->
    !x.lbl
;;

let s arg =
  match arg with
  | (x : M.r ref) ->
    x := { lbl = 4 }
;;

let t = function
  | ({ contents = { M.lbl = _ } } : M.r ref) as x ->
    x := { lbl = 4 }
;;

let u = function
  | ({ contents = { M.lbl = _ } } : M.r ref) as x ->
    !x.lbl
;;


(*** Constructors ***)

(* Expressions *)

module M = struct
  type t = A | B
end
;;
[%%expect.error {|
Lines 28-30, characters 0-3:
28 | module M = struct
29 |   type t = A | B
30 | end
Error: Illegal shadowing of included module "M/2" by "M/1".
Lines 7-9, characters 0-3:
7 | module M = struct
8 |   type r = { lbl : int }
9 | end
  Module "M/2" came from this include.
Line 21, characters 4-11:
21 | let after_a =
         ^^^^^^^
  The value "after_a" has no valid type if "M/2" is shadowed.
|}]

let before_a : M.t =
  A
;;

let a =
  let x = (A : M.t) in
  x
;;

let b =
  let x = ({ contents = A } : M.t ref) in
  x := B
;;

let d =
  let x = ({ contents = A } : M.t ref) in
  x.contents <- B
;;

let e =
  let x = ({ contents = A } : M.t ref) in
  { x with contents = B }
;;
[%%expect.error {|
Line 22, characters 22-23:
22 |   { x with contents = B }
                           ^
Error: Unbound constructor "B"
|}]

(* Patterns *)

let g (x : M.t) =
  match x with
  | A | B  -> ()
;;

let h x =
  match x with
  | (A : M.t) -> ()
  | B -> ()
;;

let i x =
  match x with
  | A -> ()
  | (B : M.t) -> ()
;;
[%%expect.error {|
Line 14, characters 4-5:
14 |   | A -> ()
         ^
Error: Unbound constructor "A"
|}]

let j x =
  match x with
  | (A : M.t)
  | B -> ()
;;

let k x =
  match x with
  | A
  | (B : M.t) -> ()
;;
[%%expect.error {|
Line 9, characters 4-5:
9 |   | A
        ^
Error: Unbound constructor "A"
|}]

let l (x : M.t ref) =
  match x with
  | { contents = (A | B) } -> ()
;;

let m x =
  match x with
  | { contents = (A | B) } -> ()
;;
[%%expect.error {|
Line 8, characters 18-19:
8 |   | { contents = (A | B) } -> ()
                      ^
Error: Unbound constructor "A"
|}]

let n x =
  match x with
  | (_ : M.t ref) -> ()
  | { contents = A } -> ()
;;
[%%expect.warn {|
Line 4, characters 4-20:
4 |   | { contents = A } -> ()
        ^^^^^^^^^^^^^^^^
Warning 11 [redundant-case]: this match case is unused.
|}]

let o x =
  match x with
  | { contents = A } -> ()
  | (_ : M.t ref) -> ()
;;
[%%expect.error {|
Line 3, characters 17-18:
3 |   | { contents = A } -> ()
                     ^
Error: Unbound constructor "A"
|}]

let p x =
  match x with
  | (_ : M.t ref)
  | { contents = A } -> ()
;;
[%%expect.warn {|
Line 4, characters 4-20:
4 |   | { contents = A } -> ()
        ^^^^^^^^^^^^^^^^
Warning 12 [redundant-subpat]: this sub-pattern is unused.
|}]

let q x =
  match x with
  | { contents = A }
  | (_ : M.t ref) -> ()
;;
[%%expect.error {|
Line 3, characters 17-18:
3 |   | { contents = A }
                     ^
Error: Unbound constructor "A"
|}]

let s arg =
  match arg with
  | (x : M.t ref) ->
    x := A
;;

let t = function
  | ({ contents = M.A } : M.t ref) as x ->
    x := B
;;
[%%expect.warn {|
Lines 7-9, characters 8-10:
7 | ........function
8 |   | ({ contents = M.A } : M.t ref) as x ->
9 |     x := B
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "{contents=B}"
|}]
