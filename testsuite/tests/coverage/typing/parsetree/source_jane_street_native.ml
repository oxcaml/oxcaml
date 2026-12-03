(* TEST
 ocamlrunparam = "b=0";
 flags = "-extension-universe alpha -w -181-220";
 setup-ocamlopt.opt-build-env;
 compile_only = "true";
 ocamlopt_opt_exit_status = "2";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* From testsuite/tests/parsetree/source_jane_street.ml (expect test): an item
   of it that reaches code that no other test in stage 1 reaches, compiled with
   ocamlopt.opt, as oxpect can't run it: the compiler fails after type checking
   it (File "source_jane_street_native.ml", line 2, characters 22-24: mode
   variables and mode bounds are not yet supported). *)

module type S_for_mode_polymorphism = sig
  val variable : 'a @ 'm -> 'a @ 'm
  val bounds : 'a @ [< 'm & 'n] -> 'a @ [> 'm | 'n]
  val constants : 'a @ [< portable many] -> 'a @ [> local once]
  val combined : 'a @ [< 'm & portable > 'n | dynamic] -> 'a @ [> 'm]
  val past : 'a @ [< past('m)] -> 'a @ [> past('m)]
  val modified :
    'a @ [< 'm mod portable contended & past('n) mod global] ->
    'a @ [> 'm mod many aliased | past('n) mod local]
  val close :
    'a @ [< 'm] ->
    ('b @ 'n -> 'a @ [> 'm]) @
      [> close('m) mod portable | close('n) | local once]
end
