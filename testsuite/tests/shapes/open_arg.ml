(* TEST
 flags = "-dshape";
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

module type Make = functor (I : sig end) -> sig
  open I
end
;;
[%%expect.type {|

module type Make = functor (I : sig end) -> sig end
|}]

module Make (I : sig end) : sig
  open I
end = struct end
;;
[%%expect.type {|
module Make : functor (I : sig end) -> sig end
|}]

module type Make = functor (I : sig end) ->
module type of struct
  open I
end
[%%expect.type {|
module type Make = functor (I : sig end) -> sig end
|}]
