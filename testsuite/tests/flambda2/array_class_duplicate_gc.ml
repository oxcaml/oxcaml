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

(* A mutable array of more than four constants is a copy of an immutable array.
   Here that immutable array holds no block, and the copy is then given blocks
   in the minor heap. Each store to a copy that is in the major heap must call
   [caml_modify], or the next minor collection frees the block.

   The front end gives the immutable array and its copy the same array kind,
   so this test passes whether the copy takes its element kind from its own
   kind or from the array that it copies. It guards the run-time behavior;
   [array_class_duplicate.fl] has the case where the two kinds differ. *)

let[@inline never] fresh i = Sys.opaque_identity (string_of_int i)

let options () : string option array = [| None; None; None; None; None; None |]

let or_nulls () : string or_null array =
  [| Null; Null; Null; Null; Null; Null |]

let[@inline] fill a ~f =
  (* Promote the array before it is given blocks in the minor heap. *)
  Gc.minor ();
  for i = 0 to Array.length a - 1 do
    a.(i) <- f (fresh i)
  done;
  Gc.minor ();
  Gc.compact ()

let () =
  let a = options () in
  fill a ~f:(fun s -> Some s);
  Array.iter (function None -> print_string "None " | Some s -> print_string s)
    a;
  print_newline ();
  let b = or_nulls () in
  fill b ~f:(fun s -> This s);
  Array.iter (function Null -> print_string "Null " | This s -> print_string s)
    b;
  print_newline ()
