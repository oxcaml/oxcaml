(* TEST
 flags = "-extension laws -dlambda -dno-unique-ids";
 expect;
*)

(* This law should be removed during translation from tlambda to lambda,
   so the final lambda should merely be [()], which is the immediate [0]. *)
law_ trivial : 1 = 1
[%%expect {|
0
law_? trivial : (1) = (1)
|}]
