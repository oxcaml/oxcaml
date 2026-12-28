(* TEST
   flags += "-keywords 5.3";
   { bytecode; }
   { native; }
*)

open Effect

type _ t += Park : int t

(* Minimal raw [@ unique] effects wrapper so the GC and marking tests below
   exercise embedded [Cont_tag] continuations directly rather than the
   [Stdlib.Effect] atomic shim. *)
module Raw = struct
  type (-'a, 'x, +'b) cont : value mod non_float
  type last_fiber [@@immediate]
  type ('a, 'x, 'b) effc =
    'a t -> ('a, 'x, 'b) cont @ unique -> last_fiber -> 'b

  external continue : ('a, _, 'b) cont @ unique -> 'a -> 'b = "%continue"
  external reperform :
    'a t -> ('a, 'x, 'b) cont @ unique -> last_fiber -> 'c = "%reperform"
  external with_stack :
    ('x -> 'b) ->
    (exn -> 'b) ->
    ('a . ('a, 'x, 'b) effc) ->
    ('d -> 'x) ->
    'd ->
    'b = "%with_stack"

  type 'b handler =
    { effc : 'a 'x. 'a t -> (('a, 'x, 'b) cont @ unique -> 'b) or_null }

  let try_with comp arg handler =
    let effc eff (k @ unique) last_fiber =
      match handler.effc eff with
      | This f -> f k
      | Null -> reperform eff k last_fiber
    in
    with_stack (fun x -> x) (fun e -> raise e) effc comp arg
end

(* 1. Weak array holding an unreachable raw embedded continuation must be
      cleared after major GC. *)
let test_weak_unmarked () =
  let w : Obj.t Weak.t = Weak.create 1 in
  let r =
    Raw.try_with
      (fun () ->
        let x = Array.make 16 42 in
        let v = perform Park in
        x.(0) + v)
      ()
      { effc = fun (type a x) (e : a t) ->
          match e with
          | Park -> This (fun (k : (a, x, _) Raw.cont @ unique) ->
              Weak.set w 0 (Some (Obj.repr k));
              0)
          | _ -> Null }
  in
  assert (r = 0);
  Gc.full_major ();
  Gc.full_major ();
  assert (Weak.get w 0 = None);
  print_endline "weak_unmarked ok"

(* 2. Ephemeron keyed on an unreachable raw embedded continuation must be
      cleared after major GC. *)
let test_ephe_unmarked () =
  let e = Obj.Ephemeron.create 1 in
  let _ =
    Raw.try_with
      (fun () ->
        let _ = perform Park in
        0)
      ()
      { effc = fun (type a x) (eff : a t) ->
          match eff with
          | Park -> This (fun (k : (a, x, _) Raw.cont @ unique) ->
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
    Raw.try_with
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
      { effc = fun (type a x) (e : a t) ->
          match e with
          | Park -> This (fun (k : (a, x, _) Raw.cont @ unique) ->
              Gc.compact ();
              let _ =
                Sys.opaque_identity (Array.init 50_000 (fun i -> (i, i, i)))
              in
              Gc.full_major ();
              Raw.continue k 1)
          | _ -> Null }
  in
  let expected = ref 1 in
  for j = 0 to 19 do
    expected := !expected + ((60 + j) * 10000 + j * 17)
  done;
  assert (res = !expected);
  print_endline "two_phase_compact ok"

(* 4. Direct unhandled perform and unhandled reperform during major marking. *)
let test_unhandled_during_marking () =
  let garbage = Array.init 200 (fun i -> Array.make 200 i) in
  ignore (Sys.opaque_identity garbage);
  for _ = 1 to 20 do
    ignore (Gc.major_slice 1);
    (match perform Park with
     | _ -> assert false
     | exception Unhandled _ -> ());
    (match
       Raw.try_with (fun () -> perform Park) ()
         { effc = fun (type a x) (_ : a t) -> Null }
     with
     | _ -> assert false
     | exception Unhandled _ -> ())
  done;
  print_endline "unhandled_during_marking ok"

(* 5. Resumed [Stdlib.Effect] continuation still rejects Marshal (including
      Closures) and hashes cleanly. *)
let test_resumed_marshal () =
  let open Effect.Deep in
  let saved : (int, int) continuation option ref = ref None in
  let r =
    try_with (fun () -> perform Park + 1) ()
      { effc = fun (type a) (e : a t) ->
          match e with
          | Park -> Some (fun (k : (a, _) continuation) ->
              saved := Some k;
              continue k 41)
          | _ -> None }
  in
  assert (r = 42);
  let k = Option.get !saved in
  (match Marshal.to_string k [] with
   | _ -> assert false
   | exception Invalid_argument _ -> ());
  (match Marshal.to_string k [Marshal.Closures] with
   | _ -> assert false
   | exception Invalid_argument _ -> ());
  ignore (Hashtbl.hash k);
  print_endline "resumed_marshal ok"

(* 6. Effect syntax when-guard fallthrough reperforms cleanly. *)
let test_when_guard_fallthrough () =
  let open Effect.Deep in
  let flag = ref false in
  let r =
    match
      match perform Park with
      | v -> v
      | effect Park, k when !flag -> continue k 100
    with
    | v -> v
    | effect Park, k -> continue k 7
  in
  assert (r = 7);
  print_endline "when_guard_fallthrough ok"

(* 7. Resuming promoted raw continuations during major marking with live
      ephemerons must not prevent the mark phase from finishing. *)
type any_park_cont = Pack : (int, 'x, int) Raw.cont -> any_park_cont [@@unboxed]

let test_ephe_resumes_during_marking () =
  let ephes =
    Array.init 64 (fun i ->
      let e = Obj.Ephemeron.create 1 in
      let key = ref i in
      Obj.Ephemeron.set_key e 0 (Obj.repr key);
      Obj.Ephemeron.set_data e (Obj.repr (ref (i + 1)));
      (e, key))
  in
  let pending : any_park_cont Queue.t = Queue.create () in
  for i = 1 to 200 do
    let v =
      Raw.try_with (fun () -> perform Park + i) ()
        { effc = fun (type a x) (e : a t) ->
            match e with
            | Park -> This (fun (k : (a, x, int) Raw.cont @ unique) ->
                Queue.push (Pack k) pending;
                0)
            | _ -> Null }
    in
    ignore v;
    if i mod 10 = 0 then begin
      Gc.minor ();
      ignore (Gc.major_slice 10);
      while not (Queue.is_empty pending) do
        let Pack k = Queue.pop pending in
        ignore (Raw.continue (Obj.magic_unique k) 1)
      done
    end
  done;
  Gc.full_major ();
  ignore (Sys.opaque_identity ephes);
  print_endline "ephe_resumes_during_marking ok"

(* 8. Gc.finalise / Gc.finalise_last must reject raw embedded continuations
      since stack_info may be recycled or unmapped on resume. *)
let test_finalise_raw_cont () =
  let r =
    Raw.try_with (fun () -> perform Park + 1) ()
      { effc = fun (type a x) (e : a t) ->
          match e with
          | Park -> This (fun (k : (a, x, int) Raw.cont @ unique) ->
              let rejected f =
                match f () with
                | () -> false
                | exception Invalid_argument _ -> true
              in
              assert (rejected (fun () -> Gc.finalise (fun _ -> ()) k));
              assert (rejected (fun () -> Gc.finalise_last (fun () -> ()) k));
              Raw.continue (Obj.magic_unique k) 41)
          | _ -> Null }
  in
  assert (r = 42);
  print_endline "finalise_raw_cont ok"

let () =
  test_weak_unmarked ();
  test_ephe_unmarked ();
  test_two_phase_compact ();
  test_unhandled_during_marking ();
  test_resumed_marshal ();
  test_when_guard_fallthrough ();
  test_ephe_resumes_during_marking ();
  test_finalise_raw_cont ()
