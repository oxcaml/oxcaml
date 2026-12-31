(* TEST
 compile_only = "true";
 ocamlopt_flags = "-O3 -flambda2-inline-small-function-size 0 -flambda2-inline-threshold -0.5";
 flambda2;
 setup-ocamlopt.byte-build-env;
 ocamlopt.byte with dump-simplify;
 check-fexpr-dump;
*)

let f x = x + 1

let call_f () = f 0
