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

(* The empty array has no element, so an access to it is invalid. A checked
   access must still fail its bounds check and raise, rather than be treated
   as code that is never run. *)

let[@inline] get a i = a.(i)

let[@inline] set a i x = a.(i) <- x

let check name f =
  match f () with
  | () -> Printf.printf "%s: no exception\n" name
  | exception Invalid_argument msg ->
    Printf.printf "%s: Invalid_argument %S\n" name msg

let () =
  check "get int" (fun () ->
      let (_ : int) = Sys.opaque_identity (get [||] 0) in
      ());
  check "set int" (fun () -> set [||] 0 1);
  check "get string" (fun () ->
      let (_ : string) = Sys.opaque_identity (get [||] 0) in
      ());
  check "set string" (fun () -> set [||] 0 "a");
  check "get at unknown index" (fun () ->
      let (_ : string) =
        Sys.opaque_identity (get [||] (Sys.opaque_identity 0))
      in
      ());
  check "set at unknown index" (fun () ->
      set [||] (Sys.opaque_identity 0) "a");
  let a : string array = if Sys.opaque_identity true then [||] else [||] in
  check "get after a join" (fun () ->
      let (_ : string) = Sys.opaque_identity (get a 0) in
      ());
  check "set after a join" (fun () -> set a 0 "a")
