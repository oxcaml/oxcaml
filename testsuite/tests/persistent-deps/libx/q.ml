(* Type-checking this loads x.cmi, which leaves the imports of Y to be
   checked, and then looks Y up by its name for the type of [N.l]. *)
let v = X.v

let l = N.l
