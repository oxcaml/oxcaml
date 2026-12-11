(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

(*** Record ***)

(* Expressions *)

module M = struct
  type r = { lbl : int }
end
;;
[%%expect.type {|
module M : sig type r = { lbl : int; } end
|}]

let before_a : M.r =
  { lbl = 3 }
;;
[%%expect.type {|
val before_a : M.r
|}]

let a =
  let x = ({ M.lbl = 3 } : M.r) in
  x.lbl
;;
[%%expect.type {|
val a : int
|}]

let after_a =
  let x = ({ M.lbl = 3 } : M.r) in
  { x with lbl = 4 }
;;
[%%expect.warn {|
Line 3, characters 2-20:
3 |   { x with lbl = 4 }
      ^^^^^^^^^^^^^^^^^^
Warning 23 [useless-record-with]: all the fields are explicitly listed in this record:
  the "with" clause is useless.
|}]
[%%expect.type {|
val after_a : M.r
|}]

let b =
  let x = ({ contents = { M.lbl = 3 } } : M.r ref) in
  x := { lbl = 4 }
;;
[%%expect.type {|
val b : unit
|}]

let c =
  let x = ({ contents = { M.lbl = 3 } } : M.r ref) in
  !x.lbl
;;
[%%expect.type {|
val c : int
|}]

let d =
  let x = ({ contents = { M.lbl = 3 } } : M.r ref) in
  x.contents <- { lbl = 4 }
;;
[%%expect.type {|
val d : unit
|}]

let e =
  let x = ({ contents = { M.lbl = 3 } } : M.r ref) in
  { x with contents = { lbl = 4 } }
;;
[%%expect.error {|
Line 3, characters 24-27:
3 |   { x with contents = { lbl = 4 } }
                            ^^^
Error: Unbound record field "lbl"
|}]
[%%expect.type {|
|}]

let f =
  let x = ({ contents = { M.lbl = 3 } } : M.r ref) in
  x.contents.lbl
;;
[%%expect.type {|
val f : int
|}]

(* Patterns *)

let g (x : M.r) =
  match x with
  | { lbl = _ } -> ()
;;
[%%expect.type {|
val g : M.r -> unit
|}]

let h x =
  match x with
  | (_ : M.r) -> ()
  | { lbl = _ } -> ()
;;
[%%expect.warn {|
Line 4, characters 4-15:
4 |   | { lbl = _ } -> ()
        ^^^^^^^^^^^
Warning 11 [redundant-case]: this match case is unused.
|}]
[%%expect.type {|
val h : M.r -> unit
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
[%%expect.type {|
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
[%%expect.type {|
val j : M.r -> unit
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
[%%expect.type {|
|}]

let l (x : M.r ref) =
  match x with
  | { contents = { lbl = _ } } -> ()
;;
[%%expect.type {|
val l : M.r ref -> unit
|}]

let m x =
  match x with
  | { contents = { lbl = _ } } -> ()
;;
[%%expect.error {|
Line 3, characters 19-22:
3 |   | { contents = { lbl = _ } } -> ()
                       ^^^
Error: Unbound record field "lbl"
|}]
[%%expect.type {|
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
[%%expect.type {|
val n : M.r ref -> unit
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
[%%expect.type {|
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
[%%expect.type {|
val p : M.r ref -> unit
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
[%%expect.type {|
|}]

let r arg =
  match arg with
  | (x : M.r ref) ->
    !x.lbl
;;
[%%expect.type {|
val r : M.r ref -> int
|}]

let s arg =
  match arg with
  | (x : M.r ref) ->
    x := { lbl = 4 }
;;
[%%expect.type {|
val s : M.r ref -> unit
|}]

let t = function
  | ({ contents = { M.lbl = _ } } : M.r ref) as x ->
    x := { lbl = 4 }
;;
[%%expect.type {|
val t : M.r ref -> unit
|}]

let u = function
  | ({ contents = { M.lbl = _ } } : M.r ref) as x ->
    !x.lbl
;;
[%%expect.type {|
val u : M.r ref -> int
|}]


(*** Constructors ***)

(* Expressions *)

module M' = struct
  type t = A | B
end
;;
[%%expect.error {|
|}]
[%%expect.type {|
module M' : sig type t = A | B end
|}]

let before_a : M'.t =
  A
;;
[%%expect.type {|
val before_a : M'.t
|}]

let a =
  let x = (A : M'.t) in
  x
;;
[%%expect.type {|
val a : M'.t
|}]

let b =
  let x = ({ contents = A } : M'.t ref) in
  x := B
;;
[%%expect.type {|
val b : unit
|}]

let d =
  let x = ({ contents = A } : M'.t ref) in
  x.contents <- B
;;
[%%expect.type {|
val d : unit
|}]

let e =
  let x = ({ contents = A } : M'.t ref) in
  { x with contents = B }
;;
[%%expect.error {|
Line 3, characters 22-23:
3 |   { x with contents = B }
                          ^
Error: Unbound constructor "B"
|}]
[%%expect.type {|
|}]

(* Patterns *)

let g (x : M'.t) =
  match x with
  | A | B  -> ()
;;
[%%expect.type {|
val g : M'.t -> unit
|}]

let h x =
  match x with
  | (A : M'.t) -> ()
  | B -> ()
;;
[%%expect.type {|
val h : M'.t -> unit
|}]

let i x =
  match x with
  | A -> ()
  | (B : M'.t) -> ()
;;
[%%expect.error {|
Line 3, characters 4-5:
3 |   | A -> ()
        ^
Error: Unbound constructor "A"
|}]
[%%expect.type {|
|}]

let j x =
  match x with
  | (A : M'.t)
  | B -> ()
;;
[%%expect.type {|
val j : M'.t -> unit
|}]

let k x =
  match x with
  | A
  | (B : M'.t) -> ()
;;
[%%expect.error {|
Line 3, characters 4-5:
3 |   | A
        ^
Error: Unbound constructor "A"
|}]
[%%expect.type {|
|}]

let l (x : M'.t ref) =
  match x with
  | { contents = (A | B) } -> ()
;;
[%%expect.type {|
val l : M'.t ref -> unit
|}]

let m x =
  match x with
  | { contents = (A | B) } -> ()
;;
[%%expect.error {|
Line 3, characters 18-19:
3 |   | { contents = (A | B) } -> ()
                      ^
Error: Unbound constructor "A"
|}]
[%%expect.type {|
|}]

let n x =
  match x with
  | (_ : M'.t ref) -> ()
  | { contents = A } -> ()
;;
[%%expect.warn {|
Line 4, characters 4-20:
4 |   | { contents = A } -> ()
        ^^^^^^^^^^^^^^^^
Warning 11 [redundant-case]: this match case is unused.
|}]
[%%expect.type {|
val n : M'.t ref -> unit
|}]

let o x =
  match x with
  | { contents = A } -> ()
  | (_ : M'.t ref) -> ()
;;
[%%expect.error {|
Line 3, characters 17-18:
3 |   | { contents = A } -> ()
                     ^
Error: Unbound constructor "A"
|}]
[%%expect.type {|
|}]

let p x =
  match x with
  | (_ : M'.t ref)
  | { contents = A } -> ()
;;
[%%expect.warn {|
Line 4, characters 4-20:
4 |   | { contents = A } -> ()
        ^^^^^^^^^^^^^^^^
Warning 12 [redundant-subpat]: this sub-pattern is unused.
|}]
[%%expect.type {|
val p : M'.t ref -> unit
|}]

let q x =
  match x with
  | { contents = A }
  | (_ : M'.t ref) -> ()
;;
[%%expect.error {|
Line 3, characters 17-18:
3 |   | { contents = A }
                     ^
Error: Unbound constructor "A"
|}]
[%%expect.type {|
|}]

let s arg =
  match arg with
  | (x : M'.t ref) ->
    x := A
;;
[%%expect.type {|
val s : M'.t ref -> unit
|}]

let t = function
  | ({ contents = M'.A } : M'.t ref) as x ->
    x := B
;;
[%%expect.warn {|
Lines 1-3, characters 8-10:
1 | ........function
2 |   | ({ contents = M'.A } : M'.t ref) as x ->
3 |     x := B
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "{contents=B}"
|}]
[%%expect.type {|
val t : M'.t ref -> unit
|}]
