(* TEST
   flags = "-extension proofs -dlambda -dno-unique-ids";
   expect;
 *)

(* Safety markers should be removed after tlambda. *)

assume_safe_ 42
[%%expect{|
42
- : int = 42
|}]
;;
