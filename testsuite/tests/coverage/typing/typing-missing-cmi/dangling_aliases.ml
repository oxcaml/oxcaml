(* TEST
 readonly_files = "da_target.ml da_alias.ml da_alias2.ml";
 setup-ocamlc.opt-build-env;
 module = "da_target.ml";
 ocamlc.opt;
 flags = "-no-alias-deps";
 module = "da_alias.ml";
 ocamlc.opt;
 module = "da_alias2.ml";
 ocamlc.opt;
 script = "rm -f da_target.cmi";
 script;
 (* Without a .cmx file, the native toplevel warns. *)
 flags = "-w -no-cmx-file";
 flags += " -I ocamlc.opt";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-missing-cmi/dangling_aliases.ml, an expect test. *)

(* Aliases to a module whose compiled interface is missing can't be
   followed: the paths that use them are dangling. *)



module X = struct include Da_alias.B end
[%%expect.error {|
File "_", line 1, characters 26-36:
Error: Internal path Da_target is dangling.
       The compiled interface for module Da_target was not found.
|}]


module X = struct include Da_alias2.C end
[%%expect.error {|
File "_", line 1, characters 26-37:
Error: This is an alias for module Da_target, which is missing
|}]


type t = Da_alias.B.t
[%%expect.error {|
File "_", line 1, characters 9-19:
Error: The module Da_alias.B is an alias for module Da_target, which is missing
|}]


module Q = struct end
[%%expect.type {|
module Q : sig end
|}]
type t = Da_alias.B(Q).t
[%%expect.error {|
File "_", line 1, characters 9-19:
Error: The module Da_alias.B is an alias for module Da_target, which is missing
|}]

