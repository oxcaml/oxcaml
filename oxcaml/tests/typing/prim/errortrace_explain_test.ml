(* [Errortrace.explain] finds the first element of a trace that has an
   explanation, given the previous element; the compiler never asks for an
   explanation of an empty trace. *)

let explain l =
  Errortrace.explain l (fun ~prev x ->
      if x mod 2 = 0
      then
        Some
          (Printf.sprintf "%d after %s" x
             (match prev with None -> "nothing" | Some p -> string_of_int p))
      else None)

let show l =
  Printf.printf "[%s]: %s\n"
    (String.concat "; " (List.map string_of_int l))
    (match explain l with None -> "none" | Some s -> s)

let () =
  show [];
  show [1];
  show [2];
  show [1; 3; 4; 5]
