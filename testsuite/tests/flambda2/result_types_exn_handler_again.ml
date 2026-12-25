(* TEST
 flambda2;
 flags = "-O2 -flambda2-result-types-all-functions";
 native;
*)

(* The result types of [f] say that if [f] returns then [x = true]. This must
   not be assumed in the exception handler. *)

let f x y = #(x || raise Exit, y)
[@@inline never]

let g b = let _ = if b then f false None else #(false, Some (Sys.opaque_identity 0)) in ()
let () = match g (Sys.opaque_identity true) with () -> () | exception Exit -> print_endline "caught"

