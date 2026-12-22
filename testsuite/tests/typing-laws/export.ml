(* TEST
 flags = "-extension laws -dlaws";
 expect;
*)

(* At the end of type checking, the laws are prepared for testing outside of the
   file where they are written, and [-dlaws] prints them. The export is not
   implemented yet, so no law is printed. *)

let rev = List.rev
let same_list (xs : int list) ys = xs = ys
law_? rev_rev (xs : int list) : same_list (rev (rev xs)) xs
[%%expect{|
val rev : 'a list -> 'a list = <fun>
val same_list : int list -> int list -> bool = <fun>
law_? rev_rev (xs : int list) : same_list (rev (rev xs)) xs
|}]

module type S = sig
  val rev : 'a list -> 'a list
  law_? rev_rev (xs : int list) : rev (rev xs) = xs
end
[%%expect{|
module type S =
  sig
    val rev : 'a list -> 'a list
    law_? rev_rev (xs : int list) : (rev (rev xs)) = xs
  end
|}]
