(* TEST
 probes;
 flags = "-extension layout_poly_alpha";
 {
   native;
 }{
   flags = "-extension layout_poly_alpha -no-probes-optimized";
   native;
 }
*)

(* Probe handlers in layout-polymorphic functions can refer to variables of
   the polymorphic layout. *)

external box_float : float# -> float = "%box_float"

let poly_ trace use x = [%probe "trace" ~enabled_at_init:true (use x)]

let () =
  trace print_int 1;
  print_newline ();
  trace (fun x -> print_float (box_float x)) #2.5;
  print_newline ()
