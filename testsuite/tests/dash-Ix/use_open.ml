open S

let use_static (_ @ static) = ()

(* The [@ static] use of [x] (bound by [open S] above) occurs far from the
   [open]. *)
let () = use_static x
