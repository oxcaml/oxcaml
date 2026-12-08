(* Another domain than the one that suspended a fiber may resume it, so the
   domain state pointer changes across calls, including those that raise. *)

external domain_index : unit -> int# = "%domain_index"

external tag_int : int# -> int = "%tag_int"

(* The index of the running domain, which C code does not read through the
   domain state pointer of OCaml code *)
external running_domain_index : unit -> int = "caml_ml_domain_index"
[@@noalloc]

(* The handler reads the domain state after [g] moved the fiber and raised. *)
let[@inline never] [@local never] domain_state_in_handler g =
  try
    g ();
    false
  with Exit -> tag_int (domain_index ()) = running_domain_index ()

let[@inline never] [@local never] sum a0 a1 a2 a3 a4 a5 a6 a7 a8 a9 a10 a11 =
  a0 + a1 + a2 + a3 + a4 + a5 + a6 + a7 + a8 + a9 + a10 + a11

(* The last arguments of [sum] are passed in the domain state, after [g] moved
   the fiber and returned. *)
let[@inline never] [@local never] sum_after g =
  g ();
  let n = Sys.opaque_identity 1 in
  sum n 2 3 4 5 6 7 8 9 10 (n + 10) (n + 11)
