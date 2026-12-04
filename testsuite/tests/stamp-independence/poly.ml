(* The row variable of the inferred result type is generalized. *)
let classify n = if n = 0 then `Zero else if n < 0 then `Neg n else `Pos n
