(* TEST
 flat-float-array;
 stack-allocation;
 flags = "-O3 -g";
 native;
*)

(* Reading a float from a flat float array or record allocates a box. If the
   read is local and the float's type does not cross locality, the box is on the
   stack, so the read is zero_alloc. See [float_read_boxing_fail.ml] for the
   reads that box on the heap. *)

external iget :
  ('a iarray[@local_opt]) -> int -> ('a[@local_opt]) = "%array_safe_get"

type r = { x : float; y : float }

let[@zero_alloc] local_float_iarray (a : float iarray @ local) =
  exclave_ iget a 0

let[@zero_alloc] local_field (r : r @ local) = exclave_ r.x
