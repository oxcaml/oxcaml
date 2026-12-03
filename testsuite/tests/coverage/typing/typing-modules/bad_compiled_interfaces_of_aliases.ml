(* TEST
 readonly_files = "\
   bci_source.mli bci_rectypes.mli bci_param.mli bci_member.mli \
   bci_alias_holder.mli bci_member_user.ml \
   bad_compiled_interfaces_of_aliases.pack.reference \
 ";
 setup-ocamlc.opt-build-env;
 module = "bci_source.mli";
 ocamlc.opt;
 script = "cp bci_source.cmi bci_renamed.cmi";
 script;
 script = "cp bci_source.mli bci_garbage.cmi";
 script;
 flags = "-rectypes";
 module = "bci_rectypes.mli";
 ocamlc.opt;
 flags = "-as-parameter";
 module = "bci_param.mli";
 ocamlc.opt;
 flags = "-for-pack Pack";
 module = "bci_member.mli";
 ocamlc.opt;
 flags = "-no-alias-deps";
 module = "bci_alias_holder.mli";
 ocamlc.opt;
 flags = "-no-alias-deps -w +no-cmi-file";
 {
   (* Compiled rather than in the toplevel, as the bytecode toplevel
      doesn't report this. *)
   module = "bci_member_user.ml";
   compiler_output2 = "bad_compiled_interfaces_of_aliases.pack.output";
   ocamlc.opt;
   compiler_reference2 = "bad_compiled_interfaces_of_aliases.pack.reference";
   check-ocamlc.opt-output;
 }{
   flags += " -I ocamlc.opt";
   oxpect;
 }
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-modules/bad_compiled_interfaces_of_aliases.ml, an expect test. *)

(* With -no-alias-deps, an alias doesn't need the compiled interface of the
   module it refers to, so an interface that can't be used only gets a
   warning (also for a member of a pack, in [bci_member_user.ml]). *)



module A = Bci_renamed
[%%expect.warn {|
File "_", line 1, characters 11-22:
Warning 49 [no-cmi-file]: no valid cmi file was found
  in path for module Bci_renamed.
   ocamlc.opt/bci_renamed.cmi contains the compiled interface for 
Bci_source when Bci_renamed was expected
|}]
[%%expect.type {|
module A = Bci_renamed
|}]


module A = Bci_garbage
[%%expect.warn {|
File "_", line 1, characters 11-22:
Warning 49 [no-cmi-file]: no valid cmi file was found
  in path for module Bci_garbage.
  Corrupted compiled interface
ocamlc.opt/bci_garbage.cmi
|}]
[%%expect.type {|
module A = Bci_garbage
|}]


module A = Bci_rectypes
[%%expect.warn {|
File "_", line 1, characters 11-23:
Warning 49 [no-cmi-file]: no valid cmi file was found
  in path for module Bci_rectypes. Bci_rectypes uses recursive types
|}]
[%%expect.type {|
module A = Bci_rectypes
|}]


module A = Bci_param
[%%expect.warn {|
File "_", line 1, characters 11-20:
Warning 49 [no-cmi-file]: no valid cmi file was found
  in path for module Bci_param. Bci_param is a parameter
|}]
[%%expect.type {|
module A = Bci_param
|}]


(* The module type of an alias to a missing module is the alias. *)
module type T = module type of Bci_alias_holder.A
[%%expect.type {|
module type T = (module Bci_missing)
|}]


module type T = module type of Bci_alias_holder.A [@remove_aliases]
[%%expect.type {|
module type T = (module Bci_missing)
|}]

