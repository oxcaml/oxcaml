(* TEST
 flags = "-upstream-source";
 native;
*)

(* Partial applications of functions with local parameters are heap-allocated
   closures: they outlive the frame that made them. *)

let saved : (string -> unit) list ref = ref []

let b = Buffer.create 16

let[@inline never] stash () =
  saved := Sys.opaque_identity (Buffer.add_string b) :: !saved

let[@inline never] rec clobber n =
  if n = 0 then 0 else 1 + clobber (n - 1) + String.length (string_of_int n)

let table = [ "add", Buffer.add_string; "also", Buffer.add_string ]

let () =
  stash ();
  ignore (Sys.opaque_identity (clobber 10_000));
  Gc.full_major ();
  List.iter (fun f -> f "a") !saved;
  (List.assoc "add" table) b "b";
  List.iter (Buffer.add_string b) [ "c"; "d" ];
  Fun.protect ~finally:(fun () -> Buffer.add_string b "!") (fun () -> ());
  print_endline (Buffer.contents b)
