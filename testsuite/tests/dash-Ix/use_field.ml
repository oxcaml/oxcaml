let use_static (_ @ static) = ()

(* Using the value [S.x] at [@ static] requires [S] itself to be static. *)
let () = use_static S.x
