(* TEST
   compile_only = "true";
   flambda2;
   ocamlopt_flags += " -O3 -flambda2-match-in-match";
   setup-ocamlopt.byte-build-env;
   ocamlopt.byte;
 *)

let[@inline never] g (x : bool) = x

let f c n =
  let b = if c then g true || true else false in
  let y = n >= 0 in
  let r = y = b in
  if b then g r else g (not r)

