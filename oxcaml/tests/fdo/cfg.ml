(* The counters in Cfg, which must be those of the Cmm it is selected from. *)

let[@inline never] side x = x * 3

(* Each outcome of a comparison has the counters of its branch. *)
let[@inline never] compare x y = if x < y then side 1 else side 2
