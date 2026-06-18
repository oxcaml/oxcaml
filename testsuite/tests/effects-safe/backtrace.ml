(* TEST_BELOW
(* Blank lines added here to preserve locations. *)



*)

open Effect
open Effect.Deep
open Effect.Deep.Safe

let rec foo i =
  if i = 0 then ()
  else begin
    ignore (failwith "exn");
    foo i
  end
  [@@inline never]

let rec bar i =
  if i = 0 then ()
  else begin
    foo i;
    bar i
  end
  [@@inline never]

type _ t += Wait : unit t

let task1 () =
  try
    bar 42; None
  with e ->
    Some (e, Printexc.get_raw_backtrace ())

let rec task2 h i =
  if i = 0 then ()
  else begin
    Effect.Safe.perform h Wait;
    task2 h i
  end
  [@@inline never]

let main () =
  let (x, bt) = Option.get (task1 ()) in
  match_with (fun h i -> task2 h i) 42
  { retc = (fun _h x -> x);
    exnc = (fun _h e ->
      let open Printexc in
      print_raw_backtrace stdout (get_raw_backtrace ()));
    effc = fun (type a) _h (e : a t) ->
      match e with
      | Wait -> Some (fun (k : (a, _) continuation) ->
          discontinue_with_backtrace k x bt)
      | _ -> None }

let _ = main ()

(* TEST
 flags = "-g";
 (* Turn off optimizations so inlining is consistent *)
 set OCAMLPARAM = "_,";
 ocamlrunparam += ",b=1";
 runtime5;
 {
   reference="${test_source_directory}/backtrace.byte.reference";
   bytecode;
 }
 { native; }
*)
