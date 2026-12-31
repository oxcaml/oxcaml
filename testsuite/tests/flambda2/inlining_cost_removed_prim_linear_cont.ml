(* TEST
 compile_only = "true";
 ocamlopt_flags = "-O3 -flambda2-inline-small-function-size 0 -flambda2-inline-threshold -3.5";
 flambda2;
 setup-ocamlopt.byte-build-env;
 ocamlopt.byte with dump-simplify;
 check-fexpr-dump;
*)

let g c x = if c then x + 1 else x + 2

let call_g_true () = g true 0
