(* TEST
 readonly_files = "wrong_builtin.ml";
 setup-ocamlopt.opt-build-env;
 all_modules = "wrong_builtin.ml";
 compile_only = "true";
 ocamlopt.opt;

 flags = " -O3 -I ocamlopt.opt";
 flags += " -dcmm-check-machtypes";
 expect.opt;
*)

(* The tests in this directory pass [-dcmm-check-machtypes]. This one checks
   that the flag has an effect in [expect.opt]: the Cmm type check rejects this
   function, which is accepted without the flag. *)
let store p x = Wrong_builtin.store_float p x
[%%expect{|
Line 1, characters 16-45:
1 | let store p x = Wrong_builtin.store_float p x
                    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: In the Cmm of the function camlTOP1__store_0_1_code,
       argument 2 of the operation [store int] has type float but type int was expected.
       Unless the code uses an unsafe primitive at types whose layouts differ, this is a bug in the compiler: please report it.
       (Pass -dcmm-no-check-machtypes to disable this check.)
|}]
