(* TEST
 flags = "-extension-universe alpha";
 include stdlib_alpha;
 {
   bytecode;
 }{
   native;
 }{
   ocamlrunparam += ",Xidle_stacks=1";
   native;
 }{
   flags += " -runtime-variant=d";
   ocamlrunparam += ",V=1";
   native;
 }{
   flags += " -runtime-variant=d";
   ocamlrunparam += ",V=1,Xidle_stacks=1";
   native;
 }
*)

(* A concurrent scope whose context is a local value of the parent, on a
   scheduler with one domain. The parent's fiber is suspended while its
   children use the context. *)

module Stack_ptr = Stdlib_alpha.Stack_ptr

type _ Effect.t +=
  | Yield : unit Effect.t
  | Suspend : ((unit -> unit) -> unit) -> unit Effect.t

let run_queue : (unit -> unit) Queue.t = Queue.create ()
let yield () = Effect.perform Yield
let suspend f = Effect.perform (Suspend f)

let fiber f =
  Effect.Deep.match_with f ()
    { retc = (fun () -> ());
      exnc = raise;
      effc = (fun (type a) (e : a Effect.t) ->
        match e with
        | Yield ->
          Some (fun (k : (a, _) Effect.Deep.continuation) ->
            Queue.push (fun () -> Effect.Deep.continue k ()) run_queue)
        | Suspend register ->
          Some (fun k ->
            register (fun () ->
              Queue.push (fun () -> Effect.Deep.continue k ()) run_queue))
        | _ -> None) }

let run f =
  Queue.push (fun () -> fiber f) run_queue;
  while not (Queue.is_empty run_queue) do
    (Queue.pop run_queue) ()
  done

module Scope = struct
  type 'a t =
    { context : 'a Stack_ptr.t;
      mutable children : int;
      mutable wake_parent : unit -> unit }

  let with_ context ~f =
    Stack_ptr.expose context ~f:(fun context ->
      let t = { context; children = 0; wake_parent = ignore } in
      f t;
      if t.children > 0 then suspend (fun wake -> t.wake_parent <- wake))

  let spawn t f =
    t.children <- t.children + 1;
    Queue.push
      (fun () ->
        fiber (fun () ->
          Stack_ptr.use t.context ~f;
          t.children <- t.children - 1;
          if t.children = 0 then t.wake_parent ()))
      run_queue
end

(* Garbage collections, between which other fibers run *)
let gcs =
  [ "minor", Gc.minor; "major slice", (fun () -> ignore (Gc.major_slice 0));
    "full major", Gc.full_major; "compact", Gc.compact ]

let test name f =
  List.iter
    (fun (gc_name, gc) ->
      let gc () = gc (); yield (); gc () in
      run (fun () -> f gc);
      Printf.printf "%s, %s: ok\n%!" name gc_name)
    gcs

let[@inline never] fresh i = [ Sys.opaque_identity i ]
let sum l = List.fold_left ( + ) 0 l

type cell =
  { mutable plain : int list;
    mutable atomic : int list [@atomic];
    fixed : int list @@ global }

let[@inline never] make_cell i = exclave_ stack_
  { plain = fresh i; atomic = fresh i; fixed = fresh i }

let () =
  test "mutation" (fun gc ->
    let cell = make_cell 0 in
    Scope.with_ cell ~f:(fun scope ->
      for i = 1 to 10 do
        Scope.spawn scope (fun cell ->
          gc ();
          assert (sum cell.fixed = 0);
          cell.plain <- i :: cell.plain;
          gc ();
          cell.atomic <- i :: cell.atomic;
          gc ())
      done);
    assert (sum cell.plain = 55);
    assert (sum cell.atomic = 55);
    assert (sum cell.fixed = 0))

(* The context is only written after the parent is old, and the scope then
   ends before the next GC. *)
let () =
  test "end while dirty" (fun gc ->
    for i = 1 to 10 do
      let cell = make_cell 0 in
      Scope.with_ cell ~f:(fun scope ->
        Scope.spawn scope (fun cell -> gc (); cell.plain <- fresh i));
      let l = cell.plain in
      gc ();
      assert (sum l = i)
    done)

(* Arrays with local elements *)
external array_of_iarray : 'a iarray @ local -> 'a array @ local = "%opaque"
external get : ('a array[@local_opt]) -> int -> ('a[@local_opt])
  = "%array_safe_get"
external set : ('a array[@local_opt]) -> int -> ('a[@local_opt]) -> unit
  = "%array_safe_set"

(* A child takes the only pointer to one of the parent's local blocks. *)
let () =
  test "unreachable from parent" (fun gc ->
    let first = make_cell 1 in
    let second = make_cell 2 in
    let cells = array_of_iarray (stack_ [: first; second :]) in
    Scope.with_ cells ~f:(fun scope ->
      Scope.spawn scope (fun cells ->
        gc ();
        let first = get cells 0 in
        set cells 0 (get cells 1);
        first.plain <- fresh 10;
        gc ();
        assert (sum first.plain = 10);
        assert (sum first.fixed = 1);
        first.plain <- fresh 20;
        gc ();
        assert (sum first.plain = 20)));
    assert (sum (get cells 0).fixed = 2))

(* Dead blocks older than the exposure may hold stale pointers. *)
let[@inline never] use_block (block @ local) = assert (sum block.plain = 3)

let () =
  test "dead blocks" (fun gc ->
    let dead = make_cell 3 in
    use_block dead;
    gc ();
    let cell = make_cell 4 in
    Scope.with_ cell ~f:(fun scope ->
      Scope.spawn scope (fun cell ->
        gc ();
        cell.plain <- fresh 5;
        gc ();
        assert (sum cell.plain = 5)));
    assert (sum cell.plain = 5))

(* A grandchild mutates blocks of its parent and of its grandparent. *)
let () =
  test "nested" (fun gc ->
    let outer = make_cell 0 in
    Scope.with_ outer ~f:(fun scope ->
      for _ = 1 to 3 do
        Scope.spawn scope (fun outer ->
          let inner = make_cell 0 in
          let pair = stack_ (outer, inner) in
          Scope.with_ pair ~f:(fun scope ->
            for i = 1 to 3 do
              Scope.spawn scope (fun (outer, inner) ->
                gc ();
                outer.plain <- i :: outer.plain;
                inner.plain <- i :: inner.plain;
                gc ())
            done);
          assert (sum inner.plain = 6))
      done);
    assert (sum outer.plain = 18))

(* Each fiber uses the contexts of all of its ancestors. Finding the oldest
   must not take exponential time. *)
let () =
  test "many uses" (fun gc ->
    let rec with_all ptrs f =
      match ptrs with
      | [] -> f ()
      | ptr :: ptrs -> Stack_ptr.use ptr ~f:(fun _ -> with_all ptrs f)
    in
    let rec go depth root ptrs =
      let cell = make_cell 0 in
      Scope.with_ cell ~f:(fun scope ->
        let root = Option.value root ~default:scope.context in
        let ptrs = scope.context :: ptrs in
        Scope.spawn scope (fun _ ->
          with_all ptrs (fun () ->
            Stack_ptr.use root ~f:(fun cell ->
              gc ();
              cell.plain <- depth :: cell.plain;
              gc ());
            if depth > 1 then go (depth - 1) (Some root) ptrs)));
      if Option.is_none root then assert (sum cell.plain = 40 * 41 / 2)
    in
    go 40 None [])

(* Enough local allocation to use several arenas. *)
let () =
  test "several arenas" (fun gc ->
    let rec go depth (outer @ local) =
      let cell = make_cell depth in
      if depth > 0 then go (depth - 1) (stack_ (cell :: outer))
      else
        Scope.with_ outer ~f:(fun scope ->
          Scope.spawn scope (fun outer ->
            let rec incr_all : cell list @ local -> unit = function
              | [] -> ()
              | cell :: cells ->
                cell.plain <- fresh (sum cell.plain + 1);
                incr_all cells
            in
            gc ();
            incr_all outer;
            gc ();
            incr_all outer));
      gc ();
      assert (sum cell.plain = if depth = 0 then 0 else depth + 2);
      ()
    in
    go 1000 [])

external blit
  : 'a array @ local -> int -> 'a array @ local -> int -> int -> unit
  = "caml_array_blit"
external fill : 'a array @ local -> int -> int -> 'a -> unit
  = "caml_array_fill"

let () =
  test "arrays" (fun gc ->
    let array = stack_ [| fresh 0; fresh 0; fresh 0 |] in
    Scope.with_ array ~f:(fun scope ->
      Scope.spawn scope (fun array ->
        gc ();
        blit [| fresh 1; fresh 2; fresh 3 |] 0 array 0 3;
        gc ();
        blit array 0 array 1 2;
        assert (sum array.(0) = 1 && sum array.(1) = 1 && sum array.(2) = 2);
        gc ();
        fill array 0 2 (fresh 7);
        gc ();
        assert (sum array.(0) = 7 && sum array.(1) = 7 && sum array.(2) = 2)));
    assert (sum array.(0) = 7 && sum array.(1) = 7 && sum array.(2) = 2))

(* The owner declines an effect after writing to its own exposed block. That
   adds the owner to the performer's continuation, which is already on the
   major heap, so the next minor GC does not scan the owner's stack. *)
let () =
  test "reperform" (fun gc ->
    let cell = make_cell 0 in
    Stack_ptr.expose cell ~f:(fun ptr ->
      Effect.Deep.try_with
        (fun () -> Stack_ptr.use ptr ~f:(fun cell ->
           gc ();
           cell.atomic <- fresh 2))
        ()
        { effc = (fun (type a) (_ : a Effect.t) ->
            Gc.minor ();
            Stack_ptr.use ptr ~f:(fun cell -> cell.plain <- fresh 1);
            (* Runs while the owner is suspended *)
            Queue.push
              (fun () ->
                Gc.minor ();
                ignore (Sys.opaque_identity (List.init 10_000 (fun i -> -i))))
              run_queue;
            None) });
    gc ();
    assert (sum cell.plain = 1 && sum cell.atomic = 2))

(* Exceptions end uses and exposures. *)
let () =
  test "exceptions" (fun gc ->
    let cell = make_cell 0 in
    (match
       Stack_ptr.expose cell ~f:(fun ptr ->
         match
           Stack_ptr.use ptr ~f:(fun cell -> cell.plain <- fresh 1; raise Exit)
         with
         | () -> assert false
         | exception Exit -> gc (); raise Not_found)
     with
     | () -> assert false
     | exception Not_found -> ());
    gc ();
    let other = make_cell 2 in
    gc ();
    assert (sum cell.plain = 1 && sum other.plain = 2))
