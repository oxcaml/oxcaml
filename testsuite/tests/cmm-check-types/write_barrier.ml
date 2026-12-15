(* TEST
 unset OCAMLPARAM;
 arch_amd64;
 flambda;
 no-tsan;
 no-frame_pointers;
 flags = "-c -O3 -dcmm -dcmm-check-machtypes -dno-locations -dno-unique-ids";
 setup-ocamlopt.byte-build-env;
 ocamlopt.byte;
 check-ocamlopt.byte-output;
*)

(* Whether a store needs the write barrier depends on the values that the
   field can hold, not on the value that is stored: the barrier also marks the
   value that is overwritten.

   The reference is the Cmm that [-O3] gives, so this test does not take
   parameters from OCAMLPARAM. *)

type t = { mutable field : string option }

let store_tagged_int_in_pointer_field t = t.field <- None

type 'a cell = { mutable contents : 'a }

let store_in_tagged_int_field (cell : int cell) = cell.contents <- 0

let[@inline] store (cell : 'a cell) (x : 'a) = cell.contents <- x

let store_known_tagged_int_in_any_field (cell : Obj.t cell) =
  store cell (Obj.repr 0)
