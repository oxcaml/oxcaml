(* TEST
 flags = "-w +5 -keywords 5.3";
 setup-ocamlc.opt-build-env;
 compile_only = "true";
 ocamlc.opt;
 check-ocamlc.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/warnings/ignored_partial_application_branches.ml. *)

(* An ignored partial application is reported in every branch of an
   ignored [match] or [try], including effect handlers. *)

type _ Effect.t += E : int Effect.t

let f l = ignore (match l with [] -> List.map succ | _ -> List.map pred)

let g h =
  ignore (match h () with () -> List.map succ | effect E, k -> List.map pred)

let i h =
  ignore
    (try h (); List.map succ with
     | Exit -> List.map pred
     | effect E, k -> List.map pred)
