(* TEST
 compile_only = "true";
 flambda2;
 setup-ocamlopt.byte-build-env;
 {
   set OCAMLPARAM = "Oclassic=1,_";
   ocamlopt_flags = "-O3";
   ocamlopt.byte with dump-simplify;
   check-fexpr-dump;
 }{
   set OCAMLPARAM = "O3=1,_";
   ocamlopt.byte with dump-simplify;
   check-fexpr-dump;
 }
*)

(* An optimization level placed before [_] in OCAMLPARAM is a default that
   the command line overrides: [Oclassic=1,_] gives way to [-O3], and
   [O3=1,_] is [-O3]. Both runs must produce what [-O3] produces, which at
   the default level differs: only with join points does Simplify see that
   the field of [y] is [x]. (The run that could end in classic mode comes
   first: classic mode writes no dump, and the dump of the other run would
   pass for its own.) *)
let f b x =
  let y = if b then Some x else None in
  match y with Some z -> z + 1 | None -> 0
