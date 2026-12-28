(* TEST
   no-address-sanitizer;
   no-tsan;
   { ocamlrunparam += ",Xidle_stacks=1,Xfiber_stack_size=1048576";
     arguments = "60000";
     native; }
   { ocamlrunparam += ",Xidle_stacks=1,Xfiber_stack_size=200000";
     arguments = "95000";
     native; }
   { ocamlrunparam += ",Xidle_stacks=1,Xfiber_stack_size=130000";
     arguments = "45000";
     native; }
   { ocamlrunparam += ",Xidle_stacks=1,Xfiber_stack_size=1000";
     arguments = "300";
     native; }
*)

(* Regression test for stack coloring with Xidle_stacks=1 near size rounding
   boundaries.

   Colored stacks of the same size class have the same virtual memory mapping
   size, but carry different amounts of padding at the high end of the mapping.
   A continuation idled from a stack with less padding may wake onto a stack
   with more. If its frames do not fit below the new stack's handler,
   [stack_wake] must drop that padding.

   To exercise this case, the test suspends deep fibers near mapping-size
   boundaries and resumes them onto differently colored stacks of the same
   size class. *)

open Effect
open Effect.Deep

type _ Effect.t += Yield : unit Effect.t

let rec descend n =
  if n = 0 then (perform Yield; 0)
  else 1 + descend (n - 1)

let run_wave ~count ~depth =
  let q : (unit -> unit) Queue.t = Queue.create () in
  let finished = ref 0 in
  for _ = 1 to count do
    match_with
      (fun () ->
        perform Yield;
        let r = descend depth in
        assert (r = depth);
        incr finished)
      ()
      { retc = Fun.id;
        exnc = raise;
        effc =
          (fun (type a) (e : a Effect.t) ->
            match e with
            | Yield ->
              Some (fun (k : (a, _) continuation) ->
                Queue.push (fun () -> continue k ()) q)
            | _ -> None) }
  done;
  (* Step 1: resume all fibers so they descend and suspend deep on their
     colored stacks. *)
  let first_wave = List.of_seq (Queue.to_seq q) in
  Queue.clear q;
  List.iter (fun resume -> resume ()) first_wave;
  (* Step 2: minor GC idles all deep suspended stacks and recycles their
     guarded mappings into the stack cache. *)
  Gc.minor ();
  (* Step 3: resume all idled deep continuations in reverse order so they
     wake onto differently colored stacks of the same size class. *)
  let second_wave = List.rev (List.of_seq (Queue.to_seq q)) in
  Queue.clear q;
  List.iter (fun resume -> resume ()) second_wave;
  assert (!finished = count)

let () =
  let depth =
    if Array.length Sys.argv > 1 then int_of_string Sys.argv.(1) else 400
  in
  run_wave ~count:64 ~depth;
  print_endline "ok"
