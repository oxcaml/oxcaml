(* TEST
 flags = "-dshape";
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

let x = ()
[%%expect.type {|

val x : unit
|}]

external y : int -> int = "%identity"
[%%expect.type {|
external y : int -> int = "%identity"
|}]

type t = A of foo
and foo = Bar
[%%expect.type {|
type t = A of foo
and foo = Bar
|}]

module type S = sig
  type t
end
[%%expect.type {|
module type S = sig type t end
|}]

exception E
[%%expect.type {|
exception E
|}]

type ext = ..
[%%expect.type {|
type ext = ..
|}]

type ext += A | B
[%%expect.type {|
type ext += A | B

|}]

module M = struct
  type ext += C
end
[%%expect.type {|
module M : sig type ext += C end
|}]

module _ = struct
  type t = Should_not_appear_in_shape
end
[%%expect.type {|

|}]

module rec M1 : sig
  type t = C of M2.t
end = struct
  type t = C of M2.t
end

and M2 : sig
  type t
  val x : t
end = struct
  type t = T
  let x = T
end
[%%expect.type {|
module rec M1 : sig type t = C of M2.t end
and M2 : sig type t val x : t end
|}]

class c = object end
[%%expect.type {|
class c : object  end
|}]

class type c = object end
[%%expect.type {|
class type c = object  end
|}]

type u = t
[%%expect.type {|
type u = t
|}]
