(* Compiled with [-open-global Lib__bar]: [x] is [Lib__bar.x], but [Lib__bar]
   itself stays hidden. *)
let y = x
let z = Lib__bar.x
