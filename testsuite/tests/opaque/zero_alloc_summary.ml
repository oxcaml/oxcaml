(* TEST
 flambda2;
 setup-ocamlopt.opt-build-env;
 compile_only = "true";
 ocamlopt.opt;

 program = "zero_alloc_summary.cmx";
 output = "normal.objinfo";
 ocamlobjinfo;

 flags = "-opaque";
 ocamlopt.opt;

 output = "opaque.objinfo";
 ocamlobjinfo;

 flags = "-opaque -flambda2-reaper -lto-support";
 ocamlopt.opt;

 output = "opaque_lto.objinfo";
 ocamlobjinfo;

 stdout = "scripts.output";
 stderr = "scripts.output";
 script = "grep -q 'Function summaries' normal.objinfo";
 script;
 script = "sh -c '! grep -q Function.summaries opaque.objinfo'";
 script;
 script = "grep -q 'Function summaries' opaque_lto.objinfo";
 script;
*)

(* Zero-alloc summaries describe the implementation, so they are omitted from
   the .cmx of an opaque unit, unless it carries LTO information. *)

let[@inline never] f x = x + 1
