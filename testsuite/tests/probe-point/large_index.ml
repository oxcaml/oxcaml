(* TEST
 {
   bytecode;
 }{
   flags = "-no-probes";
   native;
 }
*)

(* Without native probes, the counts are a fresh array of the right length,
   even for the largest index. *)

let f () = [%probe_point "large" 1048575]

let () =
  f ();
  let counts : int array = Obj.magic_uncontended [%probe_point_counts "large"] in
  Printf.printf "%d %d\n" (Array.length counts) counts.(1048575)
