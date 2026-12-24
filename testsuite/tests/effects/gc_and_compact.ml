(* TEST
   { bytecode; }
   { native; }
   { ocamlrunparam += ",Xidle_stacks=1"; native; }
*)

open Effect
open Effect.Deep

type _ t +=
  | Suspend : int -> int t
  | Outer : int -> int t

let make_young n =
  Array.init 16 (fun i -> (n + i, string_of_int (n + i)))

(* 1. Minor GC, major GC, and compaction while a fiber is suspended with
      young and major heap values live on its stack. *)
let test_gc_while_suspended () =
  let res =
    try_with
      (fun () ->
        let a = make_young 100 in
        let x = perform (Suspend 1) in
        let b = make_young 200 in
        let y = perform (Suspend 2) in
        fst a.(5) + fst b.(7) + x + y + int_of_string (snd a.(3)))
      ()
      { effc = fun (type a) (e : a t) ->
          match e with
          | Suspend n ->
            Some (fun (k : (a, _) continuation) ->
              Gc.minor ();
              Gc.full_major ();
              Gc.compact ();
              continue k (n * 10))
          | _ -> None }
  in
  assert (res = 105 + 207 + 10 + 20 + 103);
  print_endline "gc_while_suspended ok"

(* 2. Reperform across a minor GC: inner handler allocates young data and runs
      Gc.minor () before reperforming to outer handler, which then runs
      Gc.minor () and Gc.compact () before resuming. *)
let test_reperform_across_gc () =
  let res =
    try_with
      (fun () ->
        try_with
          (fun () ->
            let inner = make_young 50 in
            let v = perform (Outer 7) in
            fst inner.(2) + v)
          ()
          { effc = fun (type a) (e : a t) ->
              match e with
              | Suspend _ -> assert false
              | _ ->
                let _noise = make_young 999 in
                Gc.minor ();
                None })
      ()
      { effc = fun (type a) (e : a t) ->
          match e with
          | Outer n ->
            Some (fun (k : (a, _) continuation) ->
              Gc.minor ();
              Gc.full_major ();
              Gc.compact ();
              continue k (n + 100))
          | _ -> None }
  in
  assert (res = 52 + 107);
  print_endline "reperform_across_gc ok"

(* 3. Abandoned continuations (dropped without resuming) followed by GC/compact *)
let test_abandoned () =
  for i = 1 to 20 do
    let r =
      try_with
        (fun () ->
          let a = make_young i in
          let _ = perform (Suspend i) in
          fst a.(0))
        ()
        { effc = fun (type a) (e : a t) ->
            match e with
            | Suspend n -> Some (fun (_k : (a, _) continuation) -> n)
            | _ -> None }
    in
    assert (r = i)
  done;
  Gc.minor ();
  Gc.full_major ();
  Gc.compact ();
  print_endline "abandoned ok"

(* 4. Oversized stack suspended, resumed, freed, and then minor GC (exercises
      deferred_free_stacks so dirty_suspended_stacks never sees unmapped mem). *)
let rec deep_rec n =
  if n = 0 then perform (Suspend 42)
  else 1 + Sys.opaque_identity (deep_rec (n - 1))

let test_oversized_deferred_free () =
  let r =
    try_with deep_rec 5000
      { effc = fun (type a) (e : a t) ->
          match e with
          | Suspend n ->
            Some (fun (k : (a, _) continuation) -> continue k n)
          | _ -> None }
  in
  assert (r = 5042);
  Gc.minor ();
  Gc.full_major ();
  print_endline "oversized_deferred_free ok"

let () =
  test_gc_while_suspended ();
  test_reperform_across_gc ();
  test_abandoned ();
  test_oversized_deferred_free ()
