(* TEST
 readonly_files = "ext_base.ml ext_user.ml";
 setup-ocamlc.opt-build-env;
 module = "ext_base.ml";
 ocamlc.opt;
 module = "ext_user.ml";
 ocamlc.opt;
 script = "rm -f ext_base.cmi";
 script;
 (* Without a .cmx file, the native toplevel warns. *)
 flags = "-w -no-cmx-file";
 flags += " -I ocamlc.opt";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-missing-cmi/extension_of_missing_type.ml, an expect test. *)

(* An extension constructor of a type whose compiled interface is missing
   can be looked up, but its type is unknown, so its layout is [any]. *)



let f () = Ext_user.Foo
[%%expect.error {|
File "_", line 1, characters 11-23:
Error: The constructor Ext_user.Foo has type Ext_base.t
       but an expression was expected of type ('a : '_representable_layout_1)
       The layout of Ext_base.t is any
         because the .cmi file for Ext_base.t is missing.
       But the layout of Ext_base.t must be representable
         because we must know concretely how to return a function result.
       No .cmi file found containing Ext_base.t.
       Hint: Adding "ext_base" to your dependencies might help.
|}]

