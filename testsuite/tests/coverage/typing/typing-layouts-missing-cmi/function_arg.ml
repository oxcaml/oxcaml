(* TEST
 readonly_files = "function_a.ml function_b.ml";
 setup-ocamlc.byte-build-env;
 module = "function_a.ml";
 ocamlc.byte;
 module = "function_b.ml";
 ocamlc.byte;
 script = "rm -f function_a.cmi";
 script;
 flags += " -I ocamlc.byte";
 oxpect;
*)

(* From testsuite/tests/typing-layouts-missing-cmi/function_arg.ml (expect
   test): the items of it that reach code that no other test in stage 1 reaches,
   converted to oxpect. *)

(* This tests that sorts are correctly extracted from function types,
   even in the presence of a missing cmi file. *)

let f2 : Function_b.fun_t = fun ~arg1:_ ~arg2 () -> arg2
[%%expect.error {|
File "_", line 1, characters 28-56:
Error: Function arguments and returns must be representable.
       The layout of Function_a.t is any
         because the .cmi file for Function_a.t is missing.
       But the layout of Function_a.t must be representable
         because we must know concretely how to pass a function argument.
       No .cmi file found containing Function_a.t.
       Hint: Adding "function_a" to your dependencies might help.
|}]

let f4 (_ : Function_b.take_t) = ()
[%%expect.type {|
val f4 : Function_b.take_t -> unit
|}]
let x1 = f4 Function_b.f_opt
[%%expect.error {|
File "_", line 1, characters 12-28:
Error: Function arguments and returns must be representable.
       The layout of Function_a.t is any
         because the .cmi file for Function_a.t is missing.
       But the layout of Function_a.t must be representable
         because we must know concretely how to pass a function argument.
       No .cmi file found containing Function_a.t.
       Hint: Adding "function_a" to your dependencies might help.
|}]

