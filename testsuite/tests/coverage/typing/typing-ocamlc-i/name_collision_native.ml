(* TEST_BELOW
(* Blank lines added here to preserve locations. *)



*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-ocamlc-i/name_collision_native.ml.
   Derived from testsuite/tests/typing-ocamlc-i/pr7402.ml. *)

(* The interface printed by [-i] can't name the outer [M] inside [F], where
   the inner [M] shadows it: warning 63 says so, and where each [M] is
   defined. This is [pr7402.ml], compiled by the native [ocamlc.opt]. *)
module M: sig type t val v:t end = struct
  type t = A
  let v = A
end

module F = struct
module M = struct
    let v = M.v
  end

  let v = M.v
end

(* TEST
 flags = "-i -w +63";
 setup-ocamlc.opt-build-env;
 ocamlc.opt;
 check-ocamlc.opt-output;
*)
