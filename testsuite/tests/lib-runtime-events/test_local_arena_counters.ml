(* TEST
 {
   include runtime_events;
   (* Pin the fiber stack size: the fiber recurses deeply, and the
      default size follows the C library's default thread stack, which
      is only 128KiB on musl. 131072 words is 1MiB. *)
   ocamlrunparam += ",Xfiber_stack_size=131072";
   native;
 }
*)

(* Local arena counters: a fiber which needs more local memory emits
   LOCAL_ARENA_CREATED for each new arena, and each arena is four
   times the size of the one before; freeing the fiber's stack emits
   LOCAL_ARENA_FREED for each of its arenas. *)

open Runtime_events

type chain =
  | Nil
  | Cons of int * chain

let rec sum (c @ local) acc =
  match c with
  | Nil -> acc
  | Cons (n, rest) -> sum rest (acc + n)

(* Each level puts one local [Cons] above the caller's. *)
let rec go n (c @ local) =
  if n = 0 then sum c 0
  else go (n - 1) (stack_ (Cons (n, c))) [@nontail]

let created = ref []
let freed = ref []

let runtime_counter _domain_id _ts counter value =
  match counter with
  | EV_C_LOCAL_ARENA_CREATED -> created := value :: !created
  | EV_C_LOCAL_ARENA_FREED -> freed := value :: !freed
  | _ -> ()

let count v l = List.length (List.filter (Int.equal v) l)

let () =
  start ();
  let cursor = create_cursor None in
  let callbacks = Callbacks.create ~runtime_counter () in
  (* Deep enough for the fiber to need several arenas. *)
  let depth = 10_000 in
  let total =
    Effect.Deep.match_with (fun () -> go depth Nil) ()
      { retc = Fun.id; exnc = raise; effc = (fun _ -> None) }
  in
  assert (total = depth * (depth + 1) / 2);
  ignore (read_poll cursor callbacks None);
  (* The fiber's stack has been freed, and so have all of its arenas:
     the largest, and at least two more, each a quarter of the size of
     the next. Other stacks may have created and freed arenas too. *)
  let freed = !freed in
  let largest = List.fold_left Int.max 0 freed in
  assert (List.mem (largest / 4) freed);
  assert (List.mem (largest / 16) freed);
  assert (List.for_all (fun v -> count v !created >= count v freed) freed);
  print_endline "ok"
