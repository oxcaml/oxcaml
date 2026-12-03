(* TEST
 flags = "-annot";
 compile_only = "true";
 setup-ocamlc.opt-build-env;
 ocamlc.opt;
 output = "annot_contents.annot";
 check-program-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/tool-ocaml-annot/annot_contents.ml. *)

(* The .annot file lists, for each location (file, line, offset of the
   line, offset), the type of the expression or pattern there and, for
   identifiers, their definition and scope ("def"), the definition they
   refer to ("int_ref"), or "ext_ref" when it has no location, as for
   [self]. The structure item inside [M] is nested in [M]'s. *)
module M = struct
  let x = 1
end

class c = object (self) method m = M.x method n = self#m end

let id y = y
