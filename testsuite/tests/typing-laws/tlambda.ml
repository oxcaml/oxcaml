(* TEST
 flags = "-extension laws -dtlambda -dno-unique-ids";
 expect;
*)

(* This law is present until translation from tlambda to lambda. *)
law_ trivial : 1 = 1
[%%expect {|
(seq (law trivial) 0)
law_? trivial : (1) = (1)
|}]
