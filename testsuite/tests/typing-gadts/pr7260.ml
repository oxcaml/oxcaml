(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

type bar = < bar: unit >

type _ ty = Int : int ty

type dyn = Dyn : 'a ty -> dyn;;

class foo =
  object (this)
    method foo (Dyn ty) =
      match ty with
      | Int -> (this :> bar)
  end;;  (* fail, but not for scope *)

[%%expect.error {|
Lines 2-6, characters 2-5:
2 | ..object (this)
3 |     method foo (Dyn ty) =
4 |       match ty with
5 |       | Int -> (this :> bar)
6 |   end.................................
Error: This non-virtual class has undeclared virtual methods.
       The following methods were not declared : "bar"
|}]
[%%expect.type {|
|}];;
