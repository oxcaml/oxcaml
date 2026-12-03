(* TEST
   { native; }
*)

open Effect
open Effect.Deep

type _ t += Park : int t

(* 1. Weak array holding an unreachable embedded continuation must be cleared
      after major GC. *)
let test_weak_unmarked () =
  let w : (int, int) continuation Weak.t = Weak.create 1 in
  let r =
    try_with
      (fun () ->
        let x = Array.make 16 42 in
        let v = perform Park in
        x.(0) + v)
      ()
      { effc = fun (type a) (e : a t) ->
          match e with
          | Park -> This (fun (k : (a, _) continuation @ unique) ->
              Weak.set w 0 (Some k);
              0)
          | _ -> Null }
  in
  assert (r = 0);
  Gc.full_major ();
  Gc.full_major ();
  assert (Weak.get w 0 = None);
  print_endline "weak_unmarked ok"

(* 2. Ephemeron keyed on an unreachable embedded continuation must be cleared
      after major GC. *)
let test_ephe_unmarked () =
  let e = Obj.Ephemeron.create 1 in
  let _ =
    try_with
      (fun () ->
        let _ = perform Park in
        0)
      ()
      { effc = fun (type a) (eff : a t) ->
          match eff with
          | Park -> This (fun (k : (a, _) continuation @ unique) ->
              Obj.Ephemeron.set_key e 0 (Obj.repr k);
              Obj.Ephemeron.set_data e (Obj.repr (ref 123));
              0)
          | _ -> Null }
  in
  Gc.full_major ();
  Gc.full_major ();
  assert (not (Obj.Ephemeron.check_key e 0));
  print_endline "ephe_unmarked ok"

(* 3. Two-phase compaction: allocate multiple chunks, fragment early chunks so
      phase two evacuates pools referenced only from a suspended embedded
      continuation. *)
let test_two_phase_compact () =
  let chunks = Array.init 80 (fun c ->
    Array.init 8_000 (fun i -> (c * 10000 + i, i + 1, i + 2)))
  in
  Gc.minor ();
  let res =
    try_with
      (fun () ->
        let kept = Array.init 20 (fun j -> chunks.(60 + j).(j * 17)) in
        for c = 0 to 79 do
          if c < 55 then chunks.(c) <- [||]
          else
            for i = 0 to 7_999 do
              if i mod 19 <> 0 then chunks.(c).(i) <- (0, 0, 0)
            done
        done;
        let v = perform Park in
        let sum = ref v in
        for j = 0 to 19 do
          let (a, b, c) = kept.(j) in
          assert (b = j * 17 + 1);
          assert (c = j * 17 + 2);
          sum := !sum + a
        done;
        !sum)
      ()
      { effc = fun (type a) (e : a t) ->
          match e with
          | Park -> This (fun (k : (a, _) continuation @ unique) ->
              Gc.compact ();
              let _ = Sys.opaque_identity (Array.init 50_000 (fun i -> (i, i, i))) in
              Gc.full_major ();
              continue k 1)
          | _ -> Null }
  in
  let expected = ref 1 in
  for j = 0 to 19 do
    expected := !expected + ((60 + j) * 10000 + j * 17)
  done;
  assert (res = !expected);
  print_endline "two_phase_compact ok"

let () =
  test_weak_unmarked ();
  test_ephe_unmarked ();
  test_two_phase_compact ()
