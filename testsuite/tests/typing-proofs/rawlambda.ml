(* TEST
   flags = "-extension proofs -drawlambda -dno-unique-ids";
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
