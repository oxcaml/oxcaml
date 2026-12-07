(* TEST
 flags = "-dshape";
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

module type Make = functor (I : sig end) -> sig
  open I
end
;;

[%%expect.dump {|
{
 "Make"[module type] -> <.1>;
 }
|}]
[%%expect.type {|
module type Make = functor (I : sig end) -> sig end
|}]

module Make (I : sig end) : sig
  open I
end = struct end
;;

[%%expect.dump {|
{
 "Make"[module] -> Abs<.3>(I, {});
 }
|}]
[%%expect.type {|
module Make : functor (I : sig end) -> sig end
|}]

module type Make = functor (I : sig end) ->
module type of struct
  open I
end

[%%expect.dump {|
{
 "Make"[module type] -> <.5>;
 }
|}]
[%%expect.type {|
module type Make = functor (I : sig end) -> sig end
|}]
