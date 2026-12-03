(* TEST_BELOW
(* Blank lines added here to preserve locations. *)



*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-ocamlc-i/name_collision_native_no_warning.ml.
   Derived from testsuite/tests/typing-ocamlc-i/pr7402.ml. *)

(* As [name_collision_native.ml], with warning 63 disabled: [-i] prints the
   interface it can, without saying that it is wrong. *)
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
 flags = "-i -w -63";
 setup-ocamlc.opt-build-env;
 ocamlc.opt;
 check-ocamlc.opt-output;
*)
