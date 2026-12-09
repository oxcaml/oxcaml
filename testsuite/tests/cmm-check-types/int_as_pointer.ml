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

(* The result of [%int_as_pointer] is a pointer outside the heap, or null. In
   Cmm it is a value of a class that the GC can ignore, so it is in a register
   that the GC does not scan: it is never a GC root. In [across_call] the
   variable that is live across the call has that class.

   The reference is the Cmm that [-O3] gives, so this test does not take
   parameters from OCAMLPARAM. *)

external int_as_pointer : int -> 'a = "%int_as_pointer"

let[@inline never] as_pointer (n : int) : string = int_as_pointer n

let[@inline never] across_call (n : int) (f : string -> unit) : string =
  let pointer : string = int_as_pointer n in
  f pointer;
  pointer
