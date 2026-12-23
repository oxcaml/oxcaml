(* TEST
 flags = "-extension-universe alpha -alert -unsafe_multidomain";
 include stdlib_alpha;
 multicore;
 {
   bytecode;
 }{
   native;
 }{
   ocamlrunparam += ",Xidle_stacks=1";
   native;
 }{
   flags += " -runtime-variant=d";
   native;
 }{
   flags += " -runtime-variant=d";
   ocamlrunparam += ",Xidle_stacks=1";
   native;
 }
*)

(* Fibers on several domains mutate a tree of local contexts, while the fibers
   which own the contexts migrate between domains, and are suspended and
   collected. *)

module Stack_ptr = Stdlib_alpha.Stack_ptr

type _ Effect.t +=
  | Yield : unit Effect.t
  | Suspend : ((unit -> unit) -> unit) -> unit Effect.t

(* One queue, shared by all domains *)
let lock = Mutex.create ()
let run_queue : (unit -> unit) Queue.t = Queue.create ()
let push job = Mutex.protect lock (fun () -> Queue.push job run_queue)
let pop () = Mutex.protect lock (fun () -> Queue.take_opt run_queue)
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
            push (fun () -> Effect.Deep.continue k ()))
        | Suspend register ->
          Some (fun k ->
            register (fun () -> push (fun () -> Effect.Deep.continue k ())))
        | _ -> None) }

module Scope = struct
  (* [pending] counts the children, and the parent until it is suspended. *)
  type 'a t =
    { context : 'a Stack_ptr.t;
      pending : int Atomic.t;
      wake_parent : (unit -> unit) Atomic.t }

  let finish t =
    if Atomic.fetch_and_add t.pending (-1) = 1
    then (Atomic.get t.wake_parent) ()

  let with_ context ~f =
    Stack_ptr.expose context ~f:(fun context ->
      let t =
        { context;
          pending = Atomic.make 1;
          wake_parent = Atomic.make (fun () -> assert false) }
      in
      f t;
      suspend (fun wake ->
        Atomic.set t.wake_parent wake;
        finish t))

  let spawn t f =
    Atomic.incr t.pending;
    push (fun () ->
      fiber (fun () ->
        Stack_ptr.use t.context ~f;
        finish t))
end

type cell =
  { mutable total : int list [@atomic];
    (* Children move the values from here to [taken] *)
    mutable box : int ref [@atomic] }

let rec add (cell @ local) i =
  let old = cell.total in
  if not (Atomic.Loc.compare_and_set [%atomic.loc cell.total] old (i :: old))
  then add cell i

let sum l = List.fold_left ( + ) 0 l

let maybe_gc state =
  match Random.State.int state 400 with
  | 0 -> Gc.full_major ()
  | 1 | 2 | 3 | 4 | 5 | 6 | 7 | 8 -> Gc.minor ()
  | n when n < 100 -> ignore (Gc.major_slice 1000)
  | _ -> ()

let pause state =
  maybe_gc state;
  if Random.State.bool state then yield ();
  (* Garbage to overwrite anything which is freed too early *)
  for i = 0 to 20 do ignore (Sys.opaque_identity (ref (-i))) done;
  maybe_gc state

(* Each level has [width] children, which mutate the contexts of all of their
   ancestors. *)
let width = 4

let rec node ~seed ~depth (ancestors : cell list @ local) =
  let state = Random.State.make [| seed; depth |] in
  let rec add_all : cell list @ local -> unit = function
    | [] -> ()
    | cell :: cells ->
      add cell 1;
      (* Take the only pointer to a block, then use it after a GC. *)
      let box = Atomic.Loc.exchange [%atomic.loc cell.box] (ref 42) in
      pause state;
      assert (!box = 42);
      add_all cells
  in
  pause state;
  add_all ancestors;
  if depth > 0 then begin
    let cell = stack_ { total = []; box = ref 42 } in
    Scope.with_ (stack_ (cell :: ancestors)) ~f:(fun scope ->
      for i = 1 to width do
        Scope.spawn scope (fun cells ->
          node ~seed:(seed * width + i) ~depth:(depth - 1) cells)
      done;
      pause state);
    let rec nodes depth =
      if depth = 0 then 0 else width * (1 + nodes (depth - 1))
    in
    assert (sum cell.total = nodes depth);
    assert (!(cell.box) = 42)
  end

let () =
  let roots = 12 in
  let remaining = Atomic.make roots in
  for seed = 1 to roots do
    push (fun () ->
      fiber (fun () ->
        node ~seed ~depth:3 [];
        Atomic.decr remaining))
  done;
  let rec work () =
    if Atomic.get remaining > 0 then begin
      (match pop () with
       | Some job -> job ()
       | None -> Domain.cpu_relax ());
      work ()
    end
  in
  let domains = List.init 3 (fun _ -> Domain.spawn work) in
  work ();
  List.iter Domain.join domains;
  print_endline "ok"
