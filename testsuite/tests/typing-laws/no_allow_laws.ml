(* TEST
 flags = "-extension laws";
 expect;
*)

(* With the laws extension but without [-allow-laws], laws in signatures are
   allowed, but laws in structures, which are tested, are rejected. *)

module type S = sig
  val f : int -> int
  law_? f_id (x : int) : f x = x
end
[%%expect{|
module type S = sig val f : int -> int law_? f_id (x : int) : (f x) = x end
|}]

law_? trivial (x : int) : x = x
[%%expect{|
Line 1, characters 0-31:
1 | law_? trivial (x : int) : x = x
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The flag "-allow-laws" was not passed, so laws are not allowed to appear
       in the structures of this compilation unit.
|}]

module M = struct
  law_? in_module (x : int) : x = x
end
[%%expect{|
Line 2, characters 2-35:
2 |   law_? in_module (x : int) : x = x
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The flag "-allow-laws" was not passed, so laws are not allowed to appear
       in the structures of this compilation unit.
|}]
