(* TEST
   flags = "-extension proofs -extension laws -drawlambda -dno-unique-ids";
   expect;
 *)

(* Safety and sealing markers should be removed during slambda after tlambda. *)

assume_safe_ 42
[%%expect{|
42
- : int = 42
|}]
;;

let module M : sig val x : int end = struct let x = 42 end in M.x
[%%expect{|
(let (M = (let (x =[value<int>] 42) (makeblock 0 x))) (field_imm 0 M))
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
