(* TEST
   oxpect;
*)
[@@@oxpect.stop_after "lambda"]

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
val f : unit# -> unit#
val g : unit# -> unit#
val h : unit# -> unit#
val i : unit# -> unit#
val j : unit# -> unit#
val k : unit# -> unit#
val l : unit# -> unit#
val m : unit# -> unit#
|}]

let f (#() | #()) = #()

[%%expect.warn {|
Line 1, characters 13-16:
1 | let f (#() | #()) = #()
                 ^^^
Warning 12 [redundant-subpat]: this sub-pattern is unused.
|}]
[%%expect.type {|
val f : unit# -> unit#
|}]

let f = function #() -> #() | #() -> #() 

[%%expect.warn {|
Line 1, characters 30-33:
1 | let f = function #() -> #() | #() -> #()
                                  ^^^
Warning 11 [redundant-case]: this match case is unused.
|}]
[%%expect.type {|
val f : unit# -> unit#
|}]

let f = function #() -> #() | _ -> #()

[%%expect.warn {|
Line 1, characters 30-31:
1 | let f = function #() -> #() | _ -> #()
                                  ^
Warning 11 [redundant-case]: this match case is unused.
|}]
[%%expect.type {|
val f : unit# -> unit#
|}]


let f = function #(#(), _) | #(_, #()) -> #() 

[%%expect.warn {|
Line 1, characters 29-38:
1 | let f = function #(#(), _) | #(_, #()) -> #()
                                 ^^^^^^^^^
Warning 12 [redundant-subpat]: this sub-pattern is unused.
|}]
[%%expect.type {|
val f : #(unit# * unit#) -> unit#
|}]

let f = function #(#(), _) -> #() | #(_, #()) -> #()

[%%expect.warn {|
Line 1, characters 36-45:
1 | let f = function #(#(), _) -> #() | #(_, #()) -> #()
                                        ^^^^^^^^^
Warning 11 [redundant-case]: this match case is unused.
|}]
[%%expect.type {|
val f : #(unit# * unit#) -> unit#
|}]

let f = function #(#(), #()) -> #() | _ -> #()

[%%expect.warn {|
Line 1, characters 38-39:
1 | let f = function #(#(), #()) -> #() | _ -> #()
                                          ^
Warning 11 [redundant-case]: this match case is unused.
|}]
[%%expect.type {|
val f : #(unit# * unit#) -> unit#
|}]

let f = function #(#(), #false) -> #()

[%%expect.warn {|
Line 1, characters 8-38:
1 | let f = function #(#(), #false) -> #()
            ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "#(#(), #true)"
|}]
[%%expect.type {|
val f : #(unit# * bool#) -> unit#
|}]

let f = function #(#true, #(#(), #false)) -> #() | #(#false, #(_, #true)) -> #()

[%%expect.warn {|
Line 1, characters 8-80:
1 | let f = function #(#true, #(#(), #false)) -> #() | #(#false, #(_, #true)) -> #()
            ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "#(#true, #(#(), #true))"
|}]
[%%expect.type {|
val f : #(bool# * #(unit# * bool#)) -> unit#
|}]

let f () = match () with #() -> #()

[%%expect.error {|
Line 1, characters 25-28:
1 | let f () = match () with #() -> #()
                             ^^^
Error: This pattern matches values of type "unit#"
       but a pattern was expected which matches values of type "unit"
|}]
[%%expect.type {|
|}]

let f #() = match #() with #() -> #()

[%%expect.type {|
val f : unit# -> unit#
|}]

let f = function #() -> #() | () -> #()

[%%expect.error {|
Line 1, characters 30-32:
1 | let f = function #() -> #() | () -> #()
                                  ^^
Error: This pattern matches values of type "unit"
       but a pattern was expected which matches values of type "unit#"
|}]
[%%expect.type {|
|}]

let f = function #() -> #() | #() -> ()

[%%expect.error {|
Line 1, characters 37-39:
1 | let f = function #() -> #() | #() -> ()
                                         ^^
Error: The constructor "()" has type "unit"
       but an expression was expected of type "unit#"
|}]
[%%expect.type {|
|}]

