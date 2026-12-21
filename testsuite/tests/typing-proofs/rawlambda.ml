(* TEST
   flags = "-extension proofs -extension laws -drawlambda -dno-unique-ids";
   expect;
 *)

(* Safety markers should be removed after tlambda. *)

assume_safe_ 42
[%%expect{|
42
- : int = 42
|}]
;;

law_ proven (x : int) : x = 0 implies_ x = x
(* Implicitly followed by [()], which is the immediate [0] in lambda. *)
[%%expect{|
0
law_ proven (x : int) : x = (0) implies_ x = x
|}]
;;
