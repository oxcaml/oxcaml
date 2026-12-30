(* TEST *)

(* A read from a bigarray of complex numbers loads both halves and allocates the
   result. The loads must come first: a GC during the allocation may free the
   bigarray, if the read is its last use. *)

open Bigarray

(* Make the test fail even if freeing the memory leaves its contents as they
   were. *)
let overwrite_when_unreachable a =
  Gc.finalise (fun a -> Array1.fill a Complex.zero) a

let[@inline never] complex32_round_trip x =
  let a = Array1.create complex32 c_layout 1 in
  a.{0} <- x;
  overwrite_when_unreachable a;
  a.{0}

let[@inline never] complex64_round_trip x =
  let a = Array1.create complex64 c_layout 1 in
  a.{0} <- x;
  overwrite_when_unreachable a;
  a.{0}

let () =
  (* Run a full collection at each allocation. *)
  let collect _ =
    Gc.full_major ();
    None
  in
  let tracker = { Gc.Memprof.null_tracker with alloc_minor = collect } in
  let x = { Complex.re = 1.; im = 2. } in
  let (_ : Gc.Memprof.t) = Gc.Memprof.start ~sampling_rate:1. tracker in
  let c32 = complex32_round_trip x in
  let c64 = complex64_round_trip x in
  Gc.Memprof.stop ();
  Printf.printf "complex32: %g %g\n" c32.re c32.im;
  Printf.printf "complex64: %g %g\n" c64.re c64.im
