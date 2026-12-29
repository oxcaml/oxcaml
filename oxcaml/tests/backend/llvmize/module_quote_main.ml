let () =
  List.iter (Printf.printf "%d\n") (Module_quote'.f 10);
  Gc.compact ();
  List.iter (Printf.printf "%d\n") (Module_quote'.f 20)
