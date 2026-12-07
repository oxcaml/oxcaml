(* TEST
 flags = " -w +A -strict-sequence ";
 oxpect;
*)
[@@@oxpect.stop_after "lambda"];;

(* comment 9644 of PR#6000 *)

fun b -> if b then format_of_string "x" else "y"
[%%expect.type {|
- : bool -> ('a, 'b, 'c, 'd, 'd, 'a) format6
|}]
;;

fun b -> if b then "x" else format_of_string "y"
[%%expect.error {|
Line 1, characters 28-48:
1 | fun b -> if b then "x" else format_of_string "y"
                                ^^^^^^^^^^^^^^^^^^^^
Error: This expression has type
         "('a, 'b, 'c, 'd, 'd, 'a) format6" =
           "('a, 'b, 'c, 'd, 'd, 'a) CamlinternalFormatBasics.format6"
       but an expression was expected of type "string"
|}]
[%%expect.type {|
|}]
;;

fun b : (_,_,_) format -> if b then "x" else "y"
[%%expect.type {|
- : bool -> ('a, 'b, 'a) format
|}]
;;

(* PR#7135 *)

module PR7135 = struct
  module M : sig type t = private int end =  struct type t = int end
  include M

  let lift2 (f : int -> int -> int) (x : t) (y : t) =
    f (x :> int) (y :> int)
end;;
[%%expect.type {|
module PR7135 :
  sig
    module M : sig type t = private int end
    type t = M.t
    val lift2 : (int -> int -> int) -> t -> t -> int
  end
|}]

(* example of non-ground coercion *)

module Test1 = struct
  type t = private int
  let f x = let y = if true then x else (x:t) in (y :> int)
end;;
[%%expect.type {|
module Test1 : sig type t = private int val f : t -> int end
|}]
