(* TEST
   oxpect;
*)

let #() = #()
let f #() = #()
let g = fun #() -> #()
let h = function #() -> #()
let i x = match x with #() -> #()
let j (#() as x) = x
let k = fun (#() as x) -> x
let l = function #() as x -> x
let m x = match x with #() -> x

[%%expect.type {|
val m : unit# -> unit#
|}]

let f (#() | #()) = #()

[%%expect.warn {|
File "_", line 1, characters 13-16:
Warning 12 [redundant-subpat]: this sub-pattern is unused.
|}]
[%%expect.type {|
val f : unit# -> unit#
|}]

let f = function #() -> #() | #() -> #() 

[%%expect.warn {|
File "_", line 1, characters 30-33:
Warning 11 [redundant-case]: this match case is unused.
|}]
[%%expect.type {|
val f : unit# -> unit#
|}]

let f = function #() -> #() | _ -> #()

[%%expect.warn {|
File "_", line 1, characters 30-31:
Warning 11 [redundant-case]: this match case is unused.
|}]
[%%expect.type {|
val f : unit# -> unit#
|}]


let f = function #(#(), _) | #(_, #()) -> #() 

[%%expect.warn {|
File "_", line 1, characters 29-38:
Warning 12 [redundant-subpat]: this sub-pattern is unused.
|}]
[%%expect.type {|
val f : #(unit# * unit#) -> unit#
|}]

let f = function #(#(), _) -> #() | #(_, #()) -> #()

[%%expect.warn {|
File "_", line 1, characters 36-45:
Warning 11 [redundant-case]: this match case is unused.
|}]
[%%expect.type {|
val f : #(unit# * unit#) -> unit#
|}]

let f = function #(#(), #()) -> #() | _ -> #()

[%%expect.warn {|
File "_", line 1, characters 38-39:
Warning 11 [redundant-case]: this match case is unused.
|}]
[%%expect.type {|
val f : #(unit# * unit#) -> unit#
|}]

let f = function #(#(), #false) -> #()

[%%expect.warn {|
File "_", line 1, characters 8-38:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: #(#(), #true)
|}]
[%%expect.type {|
val f : #(unit# * bool#) -> unit#
|}]

let f = function #(#true, #(#(), #false)) -> #() | #(#false, #(_, #true)) -> #()

[%%expect.warn {|
File "_", line 1, characters 8-80:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: #(#true, #(#(), #true))
|}]
[%%expect.type {|
val f : #(bool# * #(unit# * bool#)) -> unit#
|}]

let f () = match () with #() -> #()

[%%expect.error {|
File "_", line 1, characters 25-28:
Error: This pattern matches values of type unit#
       but a pattern was expected which matches values of type unit
|}]
[%%expect.type {|
|}]

let f #() = match #() with #() -> #()

[%%expect.type {|
val f : unit# -> unit#
|}]

let f = function #() -> #() | () -> #()

[%%expect.error {|
File "_", line 1, characters 30-32:
Error: This pattern matches values of type unit
       but a pattern was expected which matches values of type unit#
|}]
[%%expect.type {|
|}]

let f = function #() -> #() | #() -> ()

[%%expect.error {|
File "_", line 1, characters 37-39:
Error: The constructor () has type unit
       but an expression was expected of type unit#
|}]
[%%expect.type {|
|}]

