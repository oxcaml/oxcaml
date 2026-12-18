(* TEST
 compile_only = "true";
 flambda2;
 setup-ocamlopt.byte-build-env;
 ocamlopt_flags = "-O3";
 ocamlopt.byte with dump-simplify;
 check-fexpr-dump;
*)

(* No allocation remains in the inner region, so it must be deleted, even though
   its parent region is kept. *)

let[@inline never] use (local_ _x) = ()

let f n =
  let local_ a = ref n in
  use a;
  for _i = 0 to n do
    let local_ b = ref n in
    ignore (Sys.opaque_identity !b)
  done;
  use a;
  ()
