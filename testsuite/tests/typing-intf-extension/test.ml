(* TEST
 modules = "lib.mli lib.ml with_payload.mli with_payload.ml";
 {
   bytecode;
 }{
   native;
 }
*)

let () =
  print_endline (Lib.Show_id.to_string 42);
  print_endline (Lib.show_named (1, "one"));
  Printf.printf "%g %g\n" (Lib.area (Circle 1.)) (Lib.area (Square 2.));
  print_int (Lib.count (Node (Node (Leaf, Leaf), Leaf)));
  print_newline ();
  print_endline (String.concat "," Lib.names)

module M = With_payload.Make (struct let weight (t : With_payload.t) = t.id end)

let () =
  print_endline (With_payload.to_string { id = 3; name = "x" });
  print_int (M.total [ { id = 1; name = "a" }; { id = 2; name = "b" } ]);
  print_newline ()
