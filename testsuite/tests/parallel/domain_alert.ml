(* TEST
 flags += "-alert +use_multicore";
 multicore;
 { bytecode; }
 { native; }
*)

let _ = Domain.Safe.spawn (fun () -> ())
