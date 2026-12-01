(* One function per action of the metadata (see [Fdo_metadata_format]), whose
   metadata the decoder prints. *)

let[@inline never] side x = x * 3

(* [Count_executed] at the entry of each function, and [Count_taken] and
   [Count_fallthrough] on the edges of a conditional branch. *)
let[@inline never] branch b x = if b then side x else x + 1

(* [Count_call] on the inner call, which returns here, and [Count_tail_call] on
   the outer one, which does not. *)
let[@inline never] calls x = side (side x)

type t =
  | A
  | B
  | C
  | D
  | E

(* [Count_indirect_jump] for each target of a jump table. *)
let[@inline never] jump_table v =
  match v with
  | A -> side 1
  | B -> side 2
  | C -> side 3
  | D -> side 4
  | E -> side 5

let[@inline never] raise_exit () = raise Exit

(* [Unwind_to_handler] at the exception handler. *)
let[@inline never] handler () = try raise_exit () with Exit -> 0

(* The counters of an inlined body have the call site as inlining context. *)
let[@inline always] inlined b = if b then side 1 else 2

let[@inline never] inlines b = inlined b + 1

(* A self tail call becomes a jump, which has no counter: its counter is
   dropped. *)
let[@inline never] rec count_down n = if n <= 0 then n else count_down (n - 1)
