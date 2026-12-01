(* TEST
 flags = "-dsource";
 expect;
*)

(* Without [-allow-laws], a law is parsed, but the type checker rejects
   it. *)

law_? trivial : 1 = 1
[%%expect {|

law_? trivial : 1 = 1;;
Line 1, characters 0-21:
1 | law_? trivial : 1 = 1
    ^^^^^^^^^^^^^^^^^^^^^
Error: Laws are not allowed in this compilation unit.
       Pass "-allow-laws" to the compiler to allow them.
|}]

module type S = sig
  law_? trivial : 1 = 1
end
[%%expect {|

module type S  = sig law_? trivial : 1 = 1 end;;
Line 2, characters 2-23:
2 |   law_? trivial : 1 = 1
      ^^^^^^^^^^^^^^^^^^^^^
Error: Laws are not allowed in this compilation unit.
       Pass "-allow-laws" to the compiler to allow them.
|}]
