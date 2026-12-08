(* [a] is dead in this function after its first use. *)
let[@inline never] [@local never] drop_and_check (a : int array) w =
  ignore (Sys.opaque_identity a);
  Gc.full_major ();
  Weak.check w 0
