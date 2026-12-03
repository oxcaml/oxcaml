(* The instance [Xa_mid[Xa_p:Xa_p_int]] has [module C = Xa_clk[Xa_p:Xa_p_int]]
   (see [xa_mid.ml]), with an argument that [Xa_clk] doesn't take. *)
module M = Xa_mid(Xa_p)(Xa_p_int) [@jane.non_erasable.instances]

let a = Xa_clk.greeting
let b = M.C.greeting
