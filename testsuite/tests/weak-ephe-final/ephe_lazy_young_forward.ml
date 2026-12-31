(* TEST
 multicore;
 native;
*)

(* Ephemerons keyed on lazy values in the major heap. A second domain
   forces the lazy values, which leaves each as a major [Forward_tag]
   block pointing to a young result, while the domain that owns the
   ephemerons terminates and so marks or cleans them. The ephemeron
   code must not leave a pointer to the young result in a key slot
   unless the minor GC knows about it. The keys stay alive throughout,
   so all keys and data must survive.
   Failure modes: lost or corrupt keys or data, or a debug-runtime
   assertion. *)

let batch = 5_000
let rounds = 40

(* An ephemeron whose only key is an unreachable block in the major heap. *)
let[@inline never] make_probe () =
  let probe = Obj.Ephemeron.create 1 in
  let key = ref 0 in
  Obj.Ephemeron.set_key probe 0 (Obj.repr key);
  Gc.minor ();
  ignore (Sys.opaque_identity key);
  probe

let small_slice () = ignore (Gc.major_slice 1_000)

(* Run small major slices until the GC is sweeping ephemerons: only
   then does [check_key] clear a dead key. The other domains must run
   slices too, or the major cycle cannot advance. *)
let drive_to_ephe_sweep () =
  let probe = make_probe () in
  while Obj.Ephemeron.check_key probe 0 do small_slice () done

let worker lazies sweeping ready () =
  let ephes =
    Array.mapi (fun i l ->
      let e = Obj.Ephemeron.create 1 in
      Obj.Ephemeron.set_key e 0 (Obj.repr l);
      Obj.Ephemeron.set_data e (Obj.repr (Array.make 8 i));
      e) lazies
  in
  (* Terminate either while marking or while sweeping ephemerons. *)
  if sweeping then drive_to_ephe_sweep ();
  Atomic.set ready true;
  ephes

let forcer lazies sweeping ready stop () =
  while not (Atomic.get ready) do
    if sweeping then small_slice () else Domain.cpu_relax ()
  done;
  let i = ref 0 in
  while not (Atomic.get stop) do
    if !i < batch then begin
      ignore (Sys.opaque_identity (Lazy.force lazies.(!i)));
      incr i
    end;
    for _ = 1 to 10 do Domain.cpu_relax () done
  done

let fail msg = print_endline msg; exit 42

let check lazies ephes =
  for i = 0 to batch - 1 do
    (match Obj.Ephemeron.get_key ephes.(i) 0 with
     | Some k ->
       (* [k] is the lazy value or, if short-circuited, its result *)
       let l : int ref Lazy.t = Obj.obj k in
       if !(Lazy.force l) <> i then fail "CORRUPT KEY"
     | None -> fail "LOST KEY");
    (match Obj.Ephemeron.get_data ephes.(i) with
     | Some d ->
       let a : int array = Obj.obj d in
       if not (Array.length a = 8 && a.(0) = i) then fail "CORRUPT DATA"
     | None -> fail "LOST DATA");
    if !(Lazy.force lazies.(i)) <> i then fail "CORRUPT LAZY"
  done

let () =
  for round = 1 to rounds do
    let lazies =
      Array.init batch (fun i -> lazy (ref (Sys.opaque_identity i))) in
    Gc.minor ();  (* the lazy blocks are now in the major heap *)
    let ready = Atomic.make false and stop = Atomic.make false in
    let sweeping = round land 1 = 0 in
    let f = Domain.spawn (forcer lazies sweeping ready stop) in
    let w = Domain.spawn (worker lazies sweeping ready) in
    if sweeping then
      while not (Atomic.get ready) do small_slice () done;
    let ephes = Domain.join w in
    Atomic.set stop true;
    Domain.join f;
    (* Reuse the minor heaps, to expose any stale pointer into them. *)
    Gc.full_major ();
    check lazies ephes
  done;
  print_endline "ok"
