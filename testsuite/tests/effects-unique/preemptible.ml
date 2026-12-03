(* TEST
   include unix;
   hasunix;
   poll_insertion;
   flags += "-alert -unsafe_multidomain";
   { native; }
*)

open Effect

type _ t += Go : int t

let test_normal_effect_in_preemptible () =
  let res =
    Deep.Preemptible.try_with
      ~on_tick:(fun () -> failwith "Should not tick")
      (fun () -> perform Go + 1)
      ()
      { effc = fun (type a) (e : a t) ->
          match e with
          | Go -> This (fun (k : (a, _) Deep.continuation @ unique) ->
              Deep.continue k 41)
          | _ -> Null }
  in
  assert (res = 42);
  print_endline "normal_effect ok"

let test_preempt_and_gc () =
  let preempted = ref 0 in
  let res =
    Deep.Preemptible.match_with
      (fun () ->
        let young_arr = Array.init 16 (fun i -> (i + 10, string_of_int i)) in
        let start = Sys.time () in
        while !preempted < 3 do
          if Sys.time () -. start > 5.0 then failwith "Timed out waiting for preemption"
        done;
        fst young_arr.(5) + int_of_string (snd young_arr.(7)))
      ()
      { retc = Fun.id;
        exnc = raise;
        tickc = This (fun () -> Preempt);
        effc = fun (type a) (e : a t) ->
          match e with
          | Preemption ->
            This (fun (k : (a, _) Deep.continuation @ unique) ->
              incr preempted;
              Gc.minor ();
              Gc.full_major ();
              Gc.compact ();
              Deep.continue k ())
          | _ -> Null }
  in
  assert (res = 15 + 7);
  assert (!preempted >= 3);
  print_endline "preempt_and_gc ok"

let test_unhandled_preemption_resumes () =
  let ticked = ref 0 in
  let res =
    Deep.Preemptible.match_with
      (fun () ->
        let start = Sys.time () in
        while !ticked < 2 do
          if Sys.time () -. start > 5.0 then failwith "Timed out waiting for tick"
        done;
        77)
      ()
      { retc = Fun.id;
        exnc = raise;
        tickc = This (fun () -> incr ticked; Preempt);
        effc = fun (type a) (_ : a t) -> Null }
  in
  assert (res = 77);
  print_endline "unhandled_preemption ok"

let test_shallow_preemptible () =
  let preempted = ref 0 in
  let k =
    Shallow.Preemptible.fiber (fun () ->
      let start = Sys.time () in
      while !preempted < 2 do
        if Sys.time () -. start > 5.0 then failwith "Timed out"
      done;
      123)
  in
  let rec run (k : (unit, int) Shallow.Preemptible.continuation @ unique) =
    Shallow.Preemptible.continue_with k ()
      { retc = Fun.id;
        exnc = raise;
        tickc = This (fun () -> Preempt);
        effc = fun (type a) (e : a t) ->
          match e with
          | Preemption ->
            This (fun (k : (a, _) Shallow.Preemptible.continuation @ unique) ->
              incr preempted;
              Gc.minor ();
              run k)
          | _ -> Null }
  in
  let res = run k in
  assert (res = 123);
  print_endline "shallow_preemptible ok"

let () =
  test_normal_effect_in_preemptible ();
  Domain.Tick.with_ ~interval_usec:1_000 (fun _ ->
    test_preempt_and_gc ();
    test_unhandled_preemption_resumes ();
    test_shallow_preemptible ())
