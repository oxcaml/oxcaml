(* TEST
 flags = "-stop-after typing";
 setup-ocamlc.opt-build-env;
 compile_only = "true";
 ocamlc.opt;
 check-ocamlc.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-misc/unusual_primitive_types.ml. *)

(* Applications of [%apply], [%revapply] and [%ignore] are typed specially
   only when the primitive has the expected type; otherwise they are typed
   as ordinary applications. *)

external apply1 : 'a -> 'b -> 'c = "%apply"
let _ = apply1 (fun x -> x) 1

external apply2 : 'a -> 'b = "%apply"
let _ = apply2 (fun x -> x) 1

external apply3 : f:'a -> 'b -> 'c = "%apply"
let _ = apply3 (fun x -> x) 1

external revapply : 'a -> 'b -> 'c = "%revapply"
let _ = revapply 1 (fun x -> x)

external ignore_poly : ('a. 'a -> 'a) -> unit = "%ignore"
let _ = ignore_poly (fun x -> x)
