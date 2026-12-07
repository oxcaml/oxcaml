(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]


(* Enable all alerts as errors, except foo (soft) and bar (disabled) *)
[@@@ocaml.alert "@all--foo-bar"];;

module X : sig
  val x: int [@@alert foo "Foo!"]
  val y: int [@@alert bar "Bar!"]
  val z: int [@@alert baz "Baz!"]
  val t: int [@@alert foo "FOO"] [@@alert bar "BAR"] [@@alert baz "BAZ"]
end = struct
  let x, y, z, t = 0, 0, 0, 0
end
[%%expect.type {|
module X : sig val x : int val y : int val z : int val t : int end
|}]

let _ = X.x;;
[%%expect.warn {|
Line 1, characters 8-11:
1 | let _ = X.x;;
            ^^^
Alert foo: X.x
Foo!
|}]
[%%expect.type {|
- : int
|}]

let _ = X.y;;
[%%expect.warn {|
Line 1, characters 8-11:
1 | let _ = X.y;;
            ^^^
Alert bar: X.y
Bar!
|}]
[%%expect.type {|
- : int
|}]

let _ = X.z;;
[%%expect.warn {|
Line 1, characters 8-11:
1 | let _ = X.z;;
            ^^^
Alert baz: X.z
Baz!
|}]
[%%expect.type {|
- : int
|}]

let _ = X.t;;
[%%expect.warn {|
Line 1, characters 8-11:
1 | let _ = X.t;;
            ^^^
Alert bar: X.t
BAR

Line 1, characters 8-11:
1 | let _ = X.t;;
            ^^^
Alert baz: X.t
BAZ

Line 1, characters 8-11:
1 | let _ = X.t;;
            ^^^
Alert foo: X.t
FOO
|}]
[%%expect.type {|
- : int
|}]


module Z1 : sig
  val x: int [@@alert foo "Foo!"] [@@alert foo2 "Foo2"]
  val y: int [@@alert bar "Bar!"]
  val z: int [@@alert baz "Baz!"]
  val t: int [@@alert foo "FOO"] [@@alert bar "BAR"] [@@alert baz "BAZ"]
end = X;;
[%%expect.type {|
module Z1 : sig val x : int val y : int val z : int val t : int end
|}]

module Z2 : sig
  val x: int
  val y: int
  val z: int
  val t: int
end = X;;
[%%expect.warn {|
Line 6, characters 6-7:
6 | end = X;;
          ^
Alert foo: x
Foo!
Line 4, characters 2-33:
4 |   val x: int [@@alert foo "Foo!"]
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Definition
Line 2, characters 2-12:
2 |   val x: int
      ^^^^^^^^^^
  Expected signature

Line 6, characters 6-7:
6 | end = X;;
          ^
Alert bar: y
Bar!
Line 5, characters 2-33:
5 |   val y: int [@@alert bar "Bar!"]
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Definition
Line 3, characters 2-12:
3 |   val y: int
      ^^^^^^^^^^
  Expected signature

Line 6, characters 6-7:
6 | end = X;;
          ^
Alert baz: z
Baz!
Line 6, characters 2-33:
6 |   val z: int [@@alert baz "Baz!"]
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Definition
Line 4, characters 2-12:
4 |   val z: int
      ^^^^^^^^^^
  Expected signature

Line 6, characters 6-7:
6 | end = X;;
          ^
Alert bar: t
BAR
Line 7, characters 2-72:
7 |   val t: int [@@alert foo "FOO"] [@@alert bar "BAR"] [@@alert baz "BAZ"]
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Definition
Line 5, characters 2-12:
5 |   val t: int
      ^^^^^^^^^^
  Expected signature

Line 6, characters 6-7:
6 | end = X;;
          ^
Alert baz: t
BAZ
Line 7, characters 2-72:
7 |   val t: int [@@alert foo "FOO"] [@@alert bar "BAR"] [@@alert baz "BAZ"]
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Definition
Line 5, characters 2-12:
5 |   val t: int
      ^^^^^^^^^^
  Expected signature

Line 6, characters 6-7:
6 | end = X;;
          ^
Alert foo: t
FOO
Line 7, characters 2-72:
7 |   val t: int [@@alert foo "FOO"] [@@alert bar "BAR"] [@@alert baz "BAZ"]
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Definition
Line 5, characters 2-12:
5 |   val t: int
      ^^^^^^^^^^
  Expected signature
|}]
[%%expect.type {|
module Z2 : sig val x : int val y : int val z : int val t : int end
|}]

(* Turn all alerts into soft mode *)
[@@@ocaml.alert "--all"];;

module Z3 : sig
  val x: int
  val y: int
  val z: int
  val t: int
end = X;;
[%%expect.warn {|
Line 8, characters 6-7:
8 | end = X;;
          ^
Alert foo: x
Foo!
Line 4, characters 2-33:
4 |   val x: int [@@alert foo "Foo!"]
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Definition
Line 4, characters 2-12:
4 |   val x: int
      ^^^^^^^^^^
  Expected signature

Line 8, characters 6-7:
8 | end = X;;
          ^
Alert bar: y
Bar!
Line 5, characters 2-33:
5 |   val y: int [@@alert bar "Bar!"]
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Definition
Line 5, characters 2-12:
5 |   val y: int
      ^^^^^^^^^^
  Expected signature

Line 8, characters 6-7:
8 | end = X;;
          ^
Alert baz: z
Baz!
Line 6, characters 2-33:
6 |   val z: int [@@alert baz "Baz!"]
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Definition
Line 6, characters 2-12:
6 |   val z: int
      ^^^^^^^^^^
  Expected signature

Line 8, characters 6-7:
8 | end = X;;
          ^
Alert bar: t
BAR
Line 7, characters 2-72:
7 |   val t: int [@@alert foo "FOO"] [@@alert bar "BAR"] [@@alert baz "BAZ"]
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Definition
Line 7, characters 2-12:
7 |   val t: int
      ^^^^^^^^^^
  Expected signature

Line 8, characters 6-7:
8 | end = X;;
          ^
Alert baz: t
BAZ
Line 7, characters 2-72:
7 |   val t: int [@@alert foo "FOO"] [@@alert bar "BAR"] [@@alert baz "BAZ"]
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Definition
Line 7, characters 2-12:
7 |   val t: int
      ^^^^^^^^^^
  Expected signature

Line 8, characters 6-7:
8 | end = X;;
          ^
Alert foo: t
FOO
Line 7, characters 2-72:
7 |   val t: int [@@alert foo "FOO"] [@@alert bar "BAR"] [@@alert baz "BAZ"]
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Definition
Line 7, characters 2-12:
7 |   val t: int
      ^^^^^^^^^^
  Expected signature
|}]
[%%expect.type {|
module Z3 : sig val x : int val y : int val z : int val t : int end
|}]


(* Disable all alerts *)
[@@@ocaml.alert "-all"];;

module Z4 : sig
  val x: int
  val y: int
  val z: int
  val t: int
end = X;;
[%%expect.warn {|
Line 8, characters 6-7:
8 | end = X;;
          ^
Alert foo: x
Foo!
Line 4, characters 2-33:
4 |   val x: int [@@alert foo "Foo!"]
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Definition
Line 4, characters 2-12:
4 |   val x: int
      ^^^^^^^^^^
  Expected signature

Line 8, characters 6-7:
8 | end = X;;
          ^
Alert bar: y
Bar!
Line 5, characters 2-33:
5 |   val y: int [@@alert bar "Bar!"]
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Definition
Line 5, characters 2-12:
5 |   val y: int
      ^^^^^^^^^^
  Expected signature

Line 8, characters 6-7:
8 | end = X;;
          ^
Alert baz: z
Baz!
Line 6, characters 2-33:
6 |   val z: int [@@alert baz "Baz!"]
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Definition
Line 6, characters 2-12:
6 |   val z: int
      ^^^^^^^^^^
  Expected signature

Line 8, characters 6-7:
8 | end = X;;
          ^
Alert bar: t
BAR
Line 7, characters 2-72:
7 |   val t: int [@@alert foo "FOO"] [@@alert bar "BAR"] [@@alert baz "BAZ"]
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Definition
Line 7, characters 2-12:
7 |   val t: int
      ^^^^^^^^^^
  Expected signature

Line 8, characters 6-7:
8 | end = X;;
          ^
Alert baz: t
BAZ
Line 7, characters 2-72:
7 |   val t: int [@@alert foo "FOO"] [@@alert bar "BAR"] [@@alert baz "BAZ"]
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Definition
Line 7, characters 2-12:
7 |   val t: int
      ^^^^^^^^^^
  Expected signature

Line 8, characters 6-7:
8 | end = X;;
          ^
Alert foo: t
FOO
Line 7, characters 2-72:
7 |   val t: int [@@alert foo "FOO"] [@@alert bar "BAR"] [@@alert baz "BAZ"]
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Definition
Line 7, characters 2-12:
7 |   val t: int
      ^^^^^^^^^^
  Expected signature
|}]
[%%expect.type {|
module Z4 : sig val x : int val y : int val z : int val t : int end
|}]


(* Multiple alert messages of the same kind *)
[@@@ocaml.alert "+all--all"]
module X : sig
  val x: int [@@alert bla "X1"] [@@alert bla "X2"] [@@alert bla "X3"]
  val y: int [@@alert bla "X1"] [@@alert bla]  [@@alert bla "X3"]
  val z: int [@@alert bla] [@@alert bla] [@@alert bla]
end = struct
  let x, y, z = 0, 0, 0
end;;
let _ = X.x
let _ = X.y
let _ = X.z
[%%expect.warn {|
Line 9, characters 8-11:
9 | let _ = X.x
            ^^^
Alert bla: X.x
X1
X2
X3

Line 10, characters 8-11:
10 | let _ = X.y
             ^^^
Alert bla: X.y
X1
X3

Line 11, characters 8-11:
11 | let _ = X.z
             ^^^
Alert bla: X.z
|}]
[%%expect.type {|
module X : sig val x : int val y : int val z : int end
- : int
- : int
- : int
|}]


(* Invalid paylods *)
module X : sig
  val x: int [@@alert 42]
  val y: int [@@alert bla 42]
  val z: int [@@alert "bla"]
end = struct
  let x, y, z = 0, 0, 0
end
[%%expect.warn {|
Line 2, characters 13-25:
2 |   val x: int [@@alert 42]
                 ^^^^^^^^^^^^
Warning 47 [attribute-payload]: illegal payload for attribute "alert".
  Invalid payload

Line 3, characters 13-29:
3 |   val y: int [@@alert bla 42]
                 ^^^^^^^^^^^^^^^^
Warning 47 [attribute-payload]: illegal payload for attribute "alert".
  Invalid payload

Line 4, characters 13-28:
4 |   val z: int [@@alert "bla"]
                 ^^^^^^^^^^^^^^^
Warning 47 [attribute-payload]: illegal payload for attribute "alert".
  Ill-formed list of alert settings
|}]
[%%expect.type {|
module X : sig val x : int val y : int val z : int end
|}]
