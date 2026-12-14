(* TEST
 {
   include runtime_events;
   (* Pin the fiber stack size: the fiber recurses deeply, and the
      default size follows the C library's default thread stack, which
      is only 128KiB on musl. 131072 words is 1MiB. *)
   ocamlrunparam += ",Xmadvise_local_arenas=1,Xfiber_stack_size=131072";
   linux;
   native;
 }
*)

(* The madvise_local_arenas tweak: each major cycle returns the unused
   pages of the newest local arena of a stack to the operating system,
   and does not return the same pages twice. Check this on the main
   stack and on the stack of a suspended fiber; and check that each
   stack can use the memory again afterwards. *)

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
let trimmed = ref []

let runtime_counter _domain_id _ts counter value =
  match counter with
  | EV_C_LOCAL_ARENA_CREATED -> created := value :: !created
  | EV_C_LOCAL_ARENA_TRIMMED -> trimmed := value :: !trimmed
  | _ -> ()

let cursor = ref None

(* Read the pending events, and return the sizes of the arenas created
   and the numbers of bytes returned since the last call. *)
let poll () =
  let cursor = Option.get !cursor in
  let callbacks = Callbacks.create ~runtime_counter () in
  ignore (read_poll cursor callbacks None);
  let result = !created, !trimmed in
  created := [];
  trimmed := [];
  result

(* Use local memory as far as [depth], and return the size of the
   largest arena which that creates. A block which the caller then
   allocates is in that arena. *)
let[@inline never] fill () =
  ignore (poll ());
  let total = go depth Nil in
  assert (total = expected);
  let created, _ = poll () in
  List.fold_left Int.max 0 created

(* [Gc.full_major] runs several major cycles. Only the first returns
   pages of the largest arena, whose size is [largest]. The result is
   the number of bytes returned. *)
let[@inline never] collect largest =
  ignore (poll ());
  Gc.full_major ();
  let _, trimmed = poll () in
  let returned = List.fold_left Int.max 0 trimmed in
  assert (largest / 4 < returned && returned < largest);
  assert (returned mod 4096 = 0);
  assert (List.length (List.filter (fun v -> v > largest / 4) trimmed) = 1);
  returned

let[@inline never] main_stack () =
  let largest = fill () in
  let pin = stack_ (Cons (Sys.opaque_identity 1, Nil)) in
  let returned = collect largest in
  (* The pages are there to use again, with no new arena. *)
  let total = go depth pin in
  assert (total = expected + 1);
  let created, _ = poll () in
  assert (created = []);
  (* They have been used, so the next cycle returns them again. *)
  assert (collect largest <= returned);
  assert (sum pin 0 = 1)

type _ Effect.t += Park : int -> unit Effect.t

let fiber () =
  let largest = fill () in
  let pin = stack_ (Cons (Sys.opaque_identity 1, Nil)) in
  Effect.perform (Park largest);
  let total = go depth pin in
  assert (total = expected + 1);
  let created, _ = poll () in
  assert (created = []);
  assert (sum pin 0 = 1)

let () =
  start ();
  cursor := Some (create_cursor None);
  main_stack ();
  (* No block of [main_stack] is left, so its arenas are freed. *)
  Gc.full_major ();
  Effect.Deep.match_with fiber ()
    { retc = Fun.id;
      exnc = raise;
      effc =
        (fun (type a) (e : a Effect.t) ->
          match e with
          | Park largest ->
            Some
              (fun (k : (a, _) Effect.Deep.continuation) ->
                ignore (collect largest);
                (* The fiber has not run, so there is nothing to return. *)
                Gc.full_major ();
                let _, trimmed = poll () in
                assert (List.for_all (fun v -> v <= largest / 4) trimmed);
                Effect.Deep.continue k ())
          | _ -> None) };
  print_endline "ok"
