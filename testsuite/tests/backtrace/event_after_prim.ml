(* TEST_BELOW
(* Blank lines added here to preserve locations. *)
*)

let f n b =
  let arr = Array.make n 42 in
  if b then (arr, [| |]) else ([| |], arr)

let () =
  Printexc.record_backtrace true;
  match Sys.opaque_identity f (-1) true with
  | _ -> assert false
  | exception _ ->
    Printexc.print_backtrace stdout

(* Unlike [Array.make], this primitive specializes to an integer array. *)
external make : int -> 'a -> 'a array = "%makearray_dynamic"

let make_int_array n = make n 42

let () =
  match Sys.opaque_identity make_int_array (-1) with
  | _ -> assert false
  | exception Invalid_argument _ -> Printexc.print_backtrace stdout

(* TEST
 flags = "-g";
 {
   bytecode;
 }{
   native;
 }
*)
