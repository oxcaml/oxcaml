(* TEST
 flags = "-dshape";
 oxpect;
*)

type t = #{ a : int; b : string }
[%%expect.dump {|
{
 "t"[type] ->
   {<.0>
    "a"[unboxed label] -> <.1>;
    "b"[unboxed label] -> <.2>;
    };
 }
|}]
[%%expect.type {|
type t = #{ a : int; b : string; }
|}]
