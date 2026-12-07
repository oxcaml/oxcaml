(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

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
Lines 10-14, characters 2-5:
10 | ..object (this)
11 |     method foo (Dyn ty) =
12 |       match ty with
13 |       | Int -> (this :> bar)
14 |   end.................................
Error: This non-virtual class has undeclared virtual methods.
       The following methods were not declared : "bar"
|}]
[%%expect.type {|

type bar = < bar : unit >
type _ ty = Int : int ty
type dyn = Dyn : 'a ty -> dyn
|}];;
