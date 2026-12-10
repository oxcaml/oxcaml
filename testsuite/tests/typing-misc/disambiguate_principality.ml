(* TEST
 oxpect;
*)

(*** Record ***)

(* Expressions *)

module M = struct
  type r = { lbl : int }
end
;;
[%%expect.type {|
|}]

let before_a : M.r =
  { lbl = 3 }
;;
[%%expect.type {|
|}]

let a =
  let x = ({ M.lbl = 3 } : M.r) in
  x.lbl
;;
[%%expect.type {|
|}]

let after_a =
  let x = ({ M.lbl = 3 } : M.r) in
  { x with lbl = 4 }
;;
[%%expect.warn {|
File "_", line 2, characters 2-20:
Warning 23 [useless-record-with]: all the fields are explicitly listed in this record:
  the with clause is useless.
|}]
[%%expect.type {|
|}]

let b =
  let x = ({ contents = { M.lbl = 3 } } : M.r ref) in
  x := { lbl = 4 }
;;
[%%expect.type {|
|}]

let c =
  let x = ({ contents = { M.lbl = 3 } } : M.r ref) in
  !x.lbl
;;
[%%expect.type {|
|}]

let d =
  let x = ({ contents = { M.lbl = 3 } } : M.r ref) in
  x.contents <- { lbl = 4 }
;;
[%%expect.type {|
|}]

let e =
  let x = ({ contents = { M.lbl = 3 } } : M.r ref) in
  { x with contents = { lbl = 4 } }
;;
[%%expect.error {|
File "_", line 2, characters 24-27:
Error: Unbound record field lbl
|}]
[%%expect.type {|
|}]

let f =
  let x = ({ contents = { M.lbl = 3 } } : M.r ref) in
  x.contents.lbl
;;
[%%expect.type {|
|}]

(* Patterns *)

let g (x : M.r) =
  match x with
  | { lbl = _ } -> ()
;;
[%%expect.type {|
|}]

let h x =
  match x with
  | (_ : M.r) -> ()
  | { lbl = _ } -> ()
;;
[%%expect.warn {|
File "_", line 3, characters 4-15:
Warning 11 [redundant-case]: this match case is unused.
|}]
[%%expect.type {|
|}]

let i x =
  match x with
  | { lbl = _ } -> ()
  | (_ : M.r) -> ()
;;
[%%expect.error {|
File "_", line 2, characters 6-9:
Error: Unbound record field lbl
|}]
[%%expect.type {|
|}]

let j x =
  match x with
  | (_ : M.r)
  | { lbl = _ } -> ()
;;
[%%expect.warn {|
File "_", line 3, characters 4-15:
Warning 12 [redundant-subpat]: this sub-pattern is unused.
|}]
[%%expect.type {|
|}]

let k x =
  match x with
  | { lbl = _ }
  | (_ : M.r) -> ()
;;
[%%expect.error {|
File "_", line 2, characters 6-9:
Error: Unbound record field lbl
|}]
[%%expect.type {|
|}]

let l (x : M.r ref) =
  match x with
  | { contents = { lbl = _ } } -> ()
;;
[%%expect.type {|
|}]

let m x =
  match x with
  | { contents = { lbl = _ } } -> ()
;;
[%%expect.error {|
File "_", line 2, characters 19-22:
Error: Unbound record field lbl
|}]
[%%expect.type {|
|}]

let n x =
  match x with
  | (_ : M.r ref) -> ()
  | { contents = { lbl = _ } } -> ()
;;
[%%expect.warn {|
File "_", line 3, characters 4-30:
Warning 11 [redundant-case]: this match case is unused.
|}]
[%%expect.type {|
|}]

let o x =
  match x with
  | { contents = { lbl = _ } } -> ()
  | (_ : M.r ref) -> ()
;;
[%%expect.error {|
File "_", line 2, characters 19-22:
Error: Unbound record field lbl
|}]
[%%expect.type {|
|}]

let p x =
  match x with
  | (_ : M.r ref)
  | { contents = { lbl = _ } } -> ()
;;
[%%expect.warn {|
File "_", line 3, characters 4-30:
Warning 12 [redundant-subpat]: this sub-pattern is unused.
|}]
[%%expect.type {|
|}]

let q x =
  match x with
  | { contents = { lbl = _ } }
  | (_ : M.r ref) -> ()
;;
[%%expect.error {|
File "_", line 2, characters 19-22:
Error: Unbound record field lbl
|}]
[%%expect.type {|
|}]

let r arg =
  match arg with
  | (x : M.r ref) ->
    !x.lbl
;;
[%%expect.type {|
|}]

let s arg =
  match arg with
  | (x : M.r ref) ->
    x := { lbl = 4 }
;;
[%%expect.type {|
|}]

let t = function
  | ({ contents = { M.lbl = _ } } : M.r ref) as x ->
    x := { lbl = 4 }
;;
[%%expect.type {|
|}]

let u = function
  | ({ contents = { M.lbl = _ } } : M.r ref) as x ->
    !x.lbl
;;
[%%expect.type {|
|}]


(*** Constructors ***)

(* Expressions *)

module M = struct
  type t = A | B
end
;;
[%%expect.error {|
File "_", lines 1-2, characters 0-3:
Error: Illegal shadowing of included module M/2 by M/1.
File "_", lines 1-2, characters 0-3:
  Module M/2 came from this include.
File "_", line 1, characters 4-11:
  The value after_a has no valid type if M/2 is shadowed.
|}]
[%%expect.type {|
|}]

let before_a : M.t =
  A
;;
[%%expect.type {|
|}]

let a =
  let x = (A : M.t) in
  x
;;
[%%expect.type {|
|}]

let b =
  let x = ({ contents = A } : M.t ref) in
  x := B
;;
[%%expect.type {|
|}]

let d =
  let x = ({ contents = A } : M.t ref) in
  x.contents <- B
;;
[%%expect.type {|
|}]

let e =
  let x = ({ contents = A } : M.t ref) in
  { x with contents = B }
;;
[%%expect.error {|
File "_", line 2, characters 22-23:
Error: Unbound constructor B
|}]
[%%expect.type {|
|}]

(* Patterns *)

let g (x : M.t) =
  match x with
  | A | B  -> ()
;;
[%%expect.type {|
|}]

let h x =
  match x with
  | (A : M.t) -> ()
  | B -> ()
;;
[%%expect.type {|
|}]

let i x =
  match x with
  | A -> ()
  | (B : M.t) -> ()
;;
[%%expect.error {|
File "_", line 2, characters 4-5:
Error: Unbound constructor A
|}]
[%%expect.type {|
|}]

let j x =
  match x with
  | (A : M.t)
  | B -> ()
;;
[%%expect.type {|
|}]

let k x =
  match x with
  | A
  | (B : M.t) -> ()
;;
[%%expect.error {|
File "_", line 2, characters 4-5:
Error: Unbound constructor A
|}]
[%%expect.type {|
|}]

let l (x : M.t ref) =
  match x with
  | { contents = (A | B) } -> ()
;;
[%%expect.type {|
|}]

let m x =
  match x with
  | { contents = (A | B) } -> ()
;;
[%%expect.error {|
File "_", line 2, characters 18-19:
Error: Unbound constructor A
|}]
[%%expect.type {|
|}]

let n x =
  match x with
  | (_ : M.t ref) -> ()
  | { contents = A } -> ()
;;
[%%expect.warn {|
File "_", line 3, characters 4-20:
Warning 11 [redundant-case]: this match case is unused.
|}]
[%%expect.type {|
|}]

let o x =
  match x with
  | { contents = A } -> ()
  | (_ : M.t ref) -> ()
;;
[%%expect.error {|
File "_", line 2, characters 17-18:
Error: Unbound constructor A
|}]
[%%expect.type {|
|}]

let p x =
  match x with
  | (_ : M.t ref)
  | { contents = A } -> ()
;;
[%%expect.warn {|
File "_", line 3, characters 4-20:
Warning 12 [redundant-subpat]: this sub-pattern is unused.
|}]
[%%expect.type {|
|}]

let q x =
  match x with
  | { contents = A }
  | (_ : M.t ref) -> ()
;;
[%%expect.error {|
File "_", line 2, characters 17-18:
Error: Unbound constructor A
|}]
[%%expect.type {|
|}]

let s arg =
  match arg with
  | (x : M.t ref) ->
    x := A
;;
[%%expect.type {|
|}]

let t = function
  | ({ contents = M.A } : M.t ref) as x ->
    x := B
;;
[%%expect.warn {|
File "_", lines 1-2, characters 8-10:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: {contents=B}
|}]
[%%expect.type {|
|}]
