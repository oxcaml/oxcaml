(* TEST
 flat-float-array;
 stack-allocation;
 setup-ocamlopt.opt-build-env;
 flags = "-O3 -g -flambda2-expert-shorten-symbol-names";
 ocamlopt_opt_exit_status = "2";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* Reading a float from a flat float array or record allocates a box. The box
   must be on the heap if the read value can be used beyond its region, even if
   the read is local, so these reads are not zero_alloc. See
   [float_read_boxing.ml] for the reads that box on the stack. *)

type 'a g = { g : 'a @@ global } [@@unboxed]

external iget :
  ('a iarray[@local_opt]) -> int -> ('a[@local_opt]) = "%array_safe_get"

type r = { a : float g; b : float }

(* The element type crosses locality. *)
let[@zero_alloc] crossing_float_iarray (a : float g iarray @ local) =
  exclave_ iget a 0

(* The element type is not known, so it might cross locality. *)
let[@zero_alloc] generic_iarray (a : 'a iarray @ local) = exclave_ iget a 0

(* The field type crosses locality. *)
let[@zero_alloc] crossing_field (r : r @ local) = exclave_ r.a
