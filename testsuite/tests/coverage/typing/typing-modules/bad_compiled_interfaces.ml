(* TEST
 readonly_files = "\
   bci_dep.mli bci_dep_changed.mli bci_user.mli bci_source.mli \
   bci_rectypes.mli bci_opaque.mli bci_inconsistent_user.ml \
   bad_compiled_interfaces.inconsistent.reference \
 ";
 {
   setup-ocamlc.opt-build-env;
   module = "bci_source.mli";
   ocamlc.opt;
   script = "cp bci_source.cmi bci_renamed.cmi";
   script;
   flags = "-rectypes";
   module = "bci_rectypes.mli";
   ocamlc.opt;
   flags = "-opaque";
   module = "bci_opaque.mli";
   ocamlc.opt;
   flags = "";
   module = "bci_dep.mli";
   ocamlc.opt;
   flags += " -I ocamlc.opt";
   oxpect;
 }{
   (* Compiled with the native compiler rather than in the toplevel, as the
      bytecode compilers don't report this. *)
   setup-ocamlopt.opt-build-env;
   module = "bci_dep.mli";
   ocamlopt.opt;
   module = "bci_user.mli";
   ocamlopt.opt;
   (* [bci_dep.mli] may be a link to the source file: replace the link. *)
   script = "sh -c 'rm -f bci_dep.mli && cp bci_dep_changed.mli bci_dep.mli'";
   script;
   module = "bci_dep.mli";
   ocamlopt.opt;
   module = "bci_inconsistent_user.ml";
   compiler_output2 = "bad_compiled_interfaces.inconsistent.output";
   ocamlopt_opt_exit_status = "2";
   ocamlopt.opt;
   compiler_reference2 = "bad_compiled_interfaces.inconsistent.reference";
   check-ocamlopt.opt-output;
 }
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-modules/bad_compiled_interfaces.ml, an expect test. *)

(* Compiled interfaces that can't be used: one in a file named after
   another module, one that needs -rectypes, and two that were compiled
   against different versions of a third (the use of [Bci_user] in
   [bci_inconsistent_user.ml]). *)



module M = Bci_renamed
[%%expect.error {|
File "_", line 1, characters 11-22:
Error: Wrong file naming: ocamlc.opt/bci_renamed.cmi
       contains the compiled interface for
       Bci_source when Bci_renamed was expected
|}]


type t = Bci_rectypes.t
[%%expect.error {|
File "_", line 1, characters 9-21:
Error: Invalid import of Bci_rectypes, which uses recursive types.
       The compilation flag -rectypes is required
|}]


type t = Bci_dep.t
[%%expect.type {|
type t = Bci_dep.t
|}]


(* An interface compiled with -opaque can be used. *)
type t = Bci_opaque.t
[%%expect.type {|
type t = Bci_opaque.t
|}]

