(* TEST
 flambda2;
 flags = "-dflambda-invariants";
 {
   ocamlopt_flags = "-Oclassic";
   native;
 }{
   ocamlopt_flags = "-O3";
   native;
 }
*)

(* [a] is made to hold only tagged integers. It is viewed as an [iarray], which
   is widened to an element type that has blocks, and that [iarray] is viewed
   as a mutable array again, with no copy. A block in the minor heap is then
   stored in the array, which is in the major heap. The store must call
   [caml_modify], or the next minor collection frees the block. *)

external freeze : 'a array -> 'a iarray = "%array_to_iarray"

external thaw : 'a iarray -> 'a array = "%array_of_iarray"

type small =
  [ `A
  | `B ]

type big =
  [ `A
  | `B
  | `C of string ]

let[@inline never] fresh i = Sys.opaque_identity (string_of_int i)

let[@inline never] store (a : small array) (x : big) =
  let b : big array = thaw (freeze a :> big iarray) in
  b.(0) <- x

let[@inline never] load (a : small array) : big =
  let b : big array = thaw (freeze a :> big iarray) in
  b.(0)

let () =
  let a : small array = Array.make 1 `A in
  (* Promote the array before it is given a block in the minor heap. *)
  Gc.full_major ();
  let ok = ref true in
  for i = 0 to 999 do
    store a (`C (fresh i));
    Gc.minor ();
    (* Allocate over the block, if the collection freed it. *)
    ignore (Sys.opaque_identity (List.init 100 string_of_int));
    match load a with
    | `C s -> if not (String.equal s (string_of_int i)) then ok := false
    | `A | `B -> ok := false
  done;
  print_endline (if !ok then "ok" else "wrong")
