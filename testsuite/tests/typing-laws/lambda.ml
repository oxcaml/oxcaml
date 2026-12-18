(* TEST
   flags = "-extension laws -dlambda -dno-unique-ids";
   expect;
 *)

(* Safety markers should be removed after tlambda. *)

assume_safe_ 42
[%%expect{|
42
- : int = 42
|}]
;;
