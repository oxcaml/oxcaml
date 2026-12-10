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
>> Fatal error: Cmm machtype check failed at :1,16--45:
  operation: store int
  argument machtypes: [int; float]
  argument 2 has machtype float but int was expected
Uncaught exception: Misc.Fatal_error

|}]
