(* TEST
 flags = "-dshape";
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

let x = ()
[%%expect.dump {|
{
 "x"[value] -> <.0>;
 }
|}]
[%%expect.type {|
val x : unit
|}]

external y : int -> int = "%identity"
[%%expect.dump {|
{
 "y"[value] -> <.1>;
 }
|}]
[%%expect.type {|
external y : int -> int = "%identity"
|}]

type t = A of foo
and foo = Bar
[%%expect.dump {|
{
 "foo"[type] -> {<.3>
                 "Bar"[constructor] -> {<.5>};
                 };
 "t"[type] -> {<.2>
               "A"[constructor] -> {<.4>};
               };
 }
|}]
[%%expect.type {|
type t = A of foo
and foo = Bar
|}]

module type S = sig
  type t
end
[%%expect.dump {|
{
 "S"[module type] -> <.7>;
 }
|}]
[%%expect.type {|
module type S = sig type t end
|}]

exception E
[%%expect.dump {|
{
 "E"[extension constructor] -> {<.8>};
 }
|}]
[%%expect.type {|
exception E
|}]

type ext = ..
[%%expect.dump {|
{
 "ext"[type] -> <.9>;
 }
|}]
[%%expect.type {|
type ext = ..
|}]

type ext += A | B
[%%expect.dump {|
{
 "A"[extension constructor] -> {<.10>};
 "B"[extension constructor] -> {<.11>};
 }
|}]
[%%expect.type {|
type ext += A | B
|}]

module M = struct
  type ext += C
end
[%%expect.dump {|
{
 "M"[module] -> {<.13>
                 "C"[extension constructor] -> {<.12>};
                 };
 }
|}]
[%%expect.type {|
module M : sig type ext += C end
|}]

module _ = struct
  type t = Should_not_appear_in_shape
end
[%%expect.dump {|
{}
|}]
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
[%%expect.dump {|
{
 "M1"[module] ->
   {
    "t"[type] -> {<.27>
                  "C"[constructor] -> {<.28>};
                  };
    };
 "M2"[module] ->
   {
    "t"[type] -> {<.29>
                  "T"[constructor] -> {<.30>};
                  };
    "x"[value] -> <.31>;
    };
 }
|}]
[%%expect.type {|
module rec M1 : sig type t = C of M2.t end
and M2 : sig type t val x : t end
|}]

class c = object end
[%%expect.dump {|
{
 "c"[type] -> <.32>;
 "c"[class] -> <.32>;
 "c"[class type] -> <.32>;
 }
|}]
[%%expect.type {|
class c : object  end
|}]

class type c = object end
[%%expect.dump {|
{
 "c"[type] -> <.35>;
 "c"[class type] -> <.35>;
 }
|}]
[%%expect.type {|
class type c = object  end
|}]

type u = t
[%%expect.dump {|
{
 "u"[type] -> <.36>;
 }
|}]
[%%expect.type {|
type u = t
|}]
