(* TEST
 oxpect;
*)

(* From testsuite/tests/exotic-syntax/exotic.ml: the items of it that reach
   code in typing/ that no other coverage test reaches, converted to oxpect.
   *)

(* combining language extensions (sec. 7.13 and 7.17) *)
class c5 = object method f = 1 end;;
object
  inherit c5
  method! f : type t . int = 2
end;;

(* private polymorphic method with local type *)
object method private f : type t . int = 1 end;;

(* type annotations on record fields, both in patterns and expressions, and both
   with and without punning *)
let get_int { contents : int } = contents

(* let-binding with a type coercion *)
let x :> <m:int> = object method m = 0 method n=1 end;;
