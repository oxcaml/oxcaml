(* TEST
 oxpect;
*)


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
File "_", line 1, characters 8-11:
Alert foo: X.x
Foo!
|}]
[%%expect.type {|
- : int
|}]

let _ = X.y;;
[%%expect.warn {|
File "_", line 1, characters 8-11:
Alert bar: X.y
Bar!
|}]
[%%expect.type {|
- : int
|}]

let _ = X.z;;
[%%expect.warn {|
File "_", line 1, characters 8-11:
Alert baz: X.z
Baz!
|}]
[%%expect.type {|
- : int
|}]

let _ = X.t;;
[%%expect.warn {|
File "_", line 1, characters 8-11:
Alert bar: X.t
BAR
File "_", line 1, characters 8-11:
Alert baz: X.t
BAZ
File "_", line 1, characters 8-11:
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
File "_", line 5, characters 6-7:
Alert foo: x
Foo!
File "_", line 1, characters 2-33:
  Definition
File "_", line 1, characters 2-12:
  Expected signature
File "_", line 5, characters 6-7:
Alert bar: y
Bar!
File "_", line 2, characters 2-33:
  Definition
File "_", line 2, characters 2-12:
  Expected signature
File "_", line 5, characters 6-7:
Alert baz: z
Baz!
File "_", line 3, characters 2-33:
  Definition
File "_", line 3, characters 2-12:
  Expected signature
File "_", line 5, characters 6-7:
Alert bar: t
BAR
File "_", line 4, characters 2-72:
  Definition
File "_", line 4, characters 2-12:
  Expected signature
File "_", line 5, characters 6-7:
Alert baz: t
BAZ
File "_", line 4, characters 2-72:
  Definition
File "_", line 4, characters 2-12:
  Expected signature
File "_", line 5, characters 6-7:
Alert foo: t
FOO
File "_", line 4, characters 2-72:
  Definition
File "_", line 4, characters 2-12:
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
File "_", line 5, characters 6-7:
Alert foo: x
Foo!
File "_", line 1, characters 2-33:
  Definition
File "_", line 1, characters 2-12:
  Expected signature
File "_", line 5, characters 6-7:
Alert bar: y
Bar!
File "_", line 2, characters 2-33:
  Definition
File "_", line 2, characters 2-12:
  Expected signature
File "_", line 5, characters 6-7:
Alert baz: z
Baz!
File "_", line 3, characters 2-33:
  Definition
File "_", line 3, characters 2-12:
  Expected signature
File "_", line 5, characters 6-7:
Alert bar: t
BAR
File "_", line 4, characters 2-72:
  Definition
File "_", line 4, characters 2-12:
  Expected signature
File "_", line 5, characters 6-7:
Alert baz: t
BAZ
File "_", line 4, characters 2-72:
  Definition
File "_", line 4, characters 2-12:
  Expected signature
File "_", line 5, characters 6-7:
Alert foo: t
FOO
File "_", line 4, characters 2-72:
  Definition
File "_", line 4, characters 2-12:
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
File "_", line 5, characters 6-7:
Alert foo: x
Foo!
File "_", line 1, characters 2-33:
  Definition
File "_", line 1, characters 2-12:
  Expected signature
File "_", line 5, characters 6-7:
Alert bar: y
Bar!
File "_", line 2, characters 2-33:
  Definition
File "_", line 2, characters 2-12:
  Expected signature
File "_", line 5, characters 6-7:
Alert baz: z
Baz!
File "_", line 3, characters 2-33:
  Definition
File "_", line 3, characters 2-12:
  Expected signature
File "_", line 5, characters 6-7:
Alert bar: t
BAR
File "_", line 4, characters 2-72:
  Definition
File "_", line 4, characters 2-12:
  Expected signature
File "_", line 5, characters 6-7:
Alert baz: t
BAZ
File "_", line 4, characters 2-72:
  Definition
File "_", line 4, characters 2-12:
  Expected signature
File "_", line 5, characters 6-7:
Alert foo: t
FOO
File "_", line 4, characters 2-72:
  Definition
File "_", line 4, characters 2-12:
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
[%%expect.warn {|
File "_", line 1, characters 8-11:
Alert bla: X.x
X1
X2
X3
|}]
let _ = X.y
[%%expect.warn {|
File "_", line 1, characters 8-11:
Alert bla: X.y
X1
X3
|}]
let _ = X.z
[%%expect.warn {|
File "_", line 1, characters 8-11:
Alert bla: X.z
|}]
[%%expect.type {|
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
File "_", line 1, characters 13-25:
Warning 47 [attribute-payload]: illegal payload for attribute alert.
  Invalid payload
File "_", line 2, characters 13-29:
Warning 47 [attribute-payload]: illegal payload for attribute alert.
  Invalid payload
File "_", line 3, characters 13-28:
Warning 47 [attribute-payload]: illegal payload for attribute alert.
  Ill-formed list of alert settings
|}]
[%%expect.type {|
module X : sig val x : int val y : int val z : int end
|}]
