(* TEST
 modules = "cross_unit_lib.mli cross_unit_lib.ml";
 flags = "-O3 -dcmm-check-machtypes";
 native;
*)

(* Calls between this unit, where the arguments are known to be integers, and
   a unit that sees them at an abstract or polymorphic type. Both units must
   use the same [caml_apply] and [caml_curry] functions. *)

module Lib = Cross_unit_lib

let[@inline never] add_ints (x : int) (y : int) = x + y

let[@inline never] add_ints3 (x : int) (y : int) (z : int) = x + y + z

let[@inline never] rec sum_to (f : int -> int -> int) n acc =
  if n = 0 then acc else sum_to f (n - 1) (f acc n)

let () =
  let one = Lib.of_int 1 in
  let two = Lib.of_int 2 in
  (* Direct calls at an abstract type *)
  Printf.printf "%d\n" (Lib.to_int (Lib.add one two));
  (* An indirect call of a function of the other unit *)
  let add = Sys.opaque_identity Lib.add in
  Printf.printf "%d\n" (Lib.to_int (add one two));
  (* Partial applications, completed in either unit *)
  let add_one = Sys.opaque_identity (Lib.add one) in
  Printf.printf "%d\n" (Lib.to_int (add_one two));
  let add_one_two = Sys.opaque_identity (Lib.add3 one two) in
  Printf.printf "%d\n" (Lib.to_int (Lib.id add_one_two one));
  Printf.printf "%d\n" (Lib.apply2 (add_ints3 1) 2 3);
  (* A polymorphic function of the other unit calls functions on integers *)
  Printf.printf "%d\n" (Lib.apply2 add_ints 3 4);
  Printf.printf "%d\n" (Lib.fold add_ints 0 [1; 2; 3; 4]);
  (* Tail calls *)
  Printf.printf "%d\n" (sum_to (Sys.opaque_identity add_ints) 10 0);
  (* [%identity] and polymorphic results, used as integers *)
  Printf.printf "%d\n" (Lib.id 7 + 1);
  let x, y = Lib.pair 8 "nine" in
  Printf.printf "%d %s\n" (x + 1) y
