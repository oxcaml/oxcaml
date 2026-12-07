(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

type 'a g_or_null =
  | Null
  | This of 'a @@ global
[@@or_null]

[%%expect.type {|
type 'a g_or_null = Null | This of 'a @@ global [@@or_null]
|}]

let f (s : string @ local) = This s

[%%expect.error {|
Line 1, characters 34-35:
1 | let f (s : string @ local) = This s
                                      ^
Error: This value is "local" to the parent region
       but is expected to be "global"
         because it is contained (via constructor "This") (with some modality) in the value at line 1, characters 29-35.
|}]
[%%expect.type {|
|}]

let f (s : string) =
  let x @ local = This s in
  match x with
  | Null -> assert false
  | This s' -> ref s'

[%%expect.type {|
val f : string -> string ref
|}]

type 'a plain_or_null =
  | Null'
  | This' of 'a
[@@or_null]

[%%expect.type {|
type 'a plain_or_null = Null' | This' of 'a [@@or_null]
|}]

let f (s : string) =
  let x @ local = This' s in
  match x with
  | Null' -> assert false
  | This' s' -> ref s'

[%%expect.error {|
Line 5, characters 20-22:
5 |   | This' s' -> ref s'
                        ^^
Error: This value is "local"
         because it is contained (via constructor "This'") in the value at line 5, characters 4-12
         which is "local".
       However, the highlighted expression is expected to be "global".
|}]
[%%expect.type {|
|}]
