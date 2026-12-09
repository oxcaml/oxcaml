(* TEST
 flags = "-O3 -dcmm-check-machtypes";
 native;
*)

(* The result of [%int_as_pointer] may point to a block in the heap: it is a
   value like any other, which the GC updates when the block moves. *)

external int_as_pointer : int -> 'a = "%int_as_pointer"

(* The integer whose representation is the address of [x] with the low bit
   set, which [int_as_pointer] turns back into [x]. *)
let[@inline] int_of_pointer (x : string) : int =
  (Obj.magic x : int) lor Sys.opaque_identity 0

let[@inline never] across_gc (x : string) : string =
  let pointer : string = int_as_pointer (int_of_pointer x) in
  Gc.full_major ();
  pointer

let[@inline never] one_of flag (x : string) (y : string) : string =
  let pointer : string =
    if flag then x else int_as_pointer (int_of_pointer y)
  in
  Gc.full_major ();
  pointer

let () =
  (* A string in the minor heap, which the GC moves. *)
  let fresh_string n = String.make 3 (Char.chr (Char.code 'a' + n)) in
  let x = across_gc (fresh_string 0) in
  let y = one_of false (fresh_string 1) (fresh_string 2) in
  let z = one_of true (fresh_string 3) (fresh_string 4) in
  let other_strings = Array.init 100 fresh_string in
  Printf.printf "%s %s %s %d\n" x y z (Array.length other_strings)
