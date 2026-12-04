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

(* Trimming local arenas: each major cycle frees the local arenas of a
   stack which hold no allocated block. Check this on the main stack,
   with and without allocated blocks, and on the stack of a suspended
   fiber; and check that each stack can use local memory again
   afterwards. *)

open Runtime_events

type chain =
  | Nil
  | Cons of int * chain

let rec sum (c @ local) acc =
  match c with
  | Nil -> acc
  | Cons (n, rest) -> sum rest (acc + n)

(* Each level puts one local [Cons] above the caller's. This makes no
   heap allocation, so it cannot start a collection. *)
let rec go n (c @ local) =
  if n = 0 then sum c 0
  else go (n - 1) (stack_ (Cons (n, c))) [@nontail]

(* Deep enough to need four arenas. *)
let depth = 10_000
let expected = depth * (depth + 1) / 2

let created = ref []
let freed = ref []

let runtime_counter _domain_id _ts counter value =
  match counter with
  | EV_C_LOCAL_ARENA_CREATED -> created := value :: !created
  | EV_C_LOCAL_ARENA_FREED -> freed := value :: !freed
  | _ -> ()

let cursor = ref None

(* Read the pending events, and return the sizes of the arenas created
   and freed since the last call, smallest first. *)
let poll () =
  let cursor = Option.get !cursor in
  let callbacks = Callbacks.create ~runtime_counter () in
  ignore (read_poll cursor callbacks None);
  let result = List.sort Int.compare !created, List.sort Int.compare !freed in
  created := [];
  freed := [];
  result

(* The stack has a block in its oldest arena ([before]) and one in its
   newest ([after]) at the collection, which must free only the arenas
   between them. *)
let[@inline never] pinned () =
  let before = stack_ (Cons (Sys.opaque_identity 1, Nil)) in
  let total = go depth before in
  assert (total = expected + 1);
  let after = stack_ (Cons (Sys.opaque_identity 2, before)) in
  Gc.full_major ();
  let created, freed = poll () in
  let largest = List.fold_left Int.max 0 created in
  assert (List.mem (largest / 64) created);
  assert (freed = [ largest / 16; largest / 4 ]);
  (* The largest arena is still there to use. *)
  let total = go depth after in
  assert (total = expected + 3);
  let created, freed = poll () in
  assert (created = [] && freed = []);
  assert (sum after 0 = 3);
  largest

type _ Effect.t += Park : unit Effect.t

let fiber () =
  let total = go depth Nil in
  assert (total = expected);
  Effect.perform Park;
  let total = go depth Nil in
  assert (total = expected)

let () =
  start ();
  cursor := Some (create_cursor None);
  let largest = pinned () in
  (* No block of [pinned] is left, so its largest arena can go. *)
  Gc.full_major ();
  let _, freed = poll () in
  assert (List.mem largest freed);
  let total = go depth Nil in
  assert (total = expected);
  ignore (poll ());
  (* A suspended fiber with no allocated block loses all its arenas
     when a minor collection promotes its continuation, and makes new
     ones when it continues. *)
  Effect.Deep.match_with fiber ()
    { retc = Fun.id;
      exnc = raise;
      effc =
        (fun (type a) (e : a Effect.t) ->
          match e with
          | Park ->
            Some
              (fun (k : (a, _) Effect.Deep.continuation) ->
                Gc.minor ();
                let _, freed = poll () in
                assert (List.mem largest freed);
                assert (List.mem (largest / 64) freed);
                Effect.Deep.continue k ())
          | _ -> None) };
  let created, freed = poll () in
  assert (List.mem largest created);
  assert (List.mem largest freed);
  print_endline "ok"
