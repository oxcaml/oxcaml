(* TEST
 oxpect;
*)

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
File "_", lines 1-5, characters 2-5:
Error: This non-virtual class has undeclared virtual methods.
       The following methods were not declared : bar
|}]
[%%expect.type {|
|}];;
