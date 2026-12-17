module State : sig
  (** The state [t] is morally the variant:
      - [Fresh]: not held yet, but live
      - [Held n]: [n] suspensions have acquired the guard
      - [Released]: the guard is dead *)
  type t [@@immediate]

  val fresh : t

  val released : t

  val is_live : t -> bool

  (** @raise Fatal_error if [Released]. *)
  val acquire : t -> t

  (** @raise Fatal_error if not [Held]. *)
  val release : t -> t
end = struct
  type t = int

  let fresh = 0

  let released = -1

  let[@inline] is_live t = t <> released

  let[@inline] acquire t =
    if t = released then Misc.fatal_error "Typing_guard.acquire: released";
    t + 1

  let[@inline] release t =
    if t <= 0 then Misc.fatal_error "Typing_guard.release: not held";
    if t = 1 then released else t - 1
end

module Var = Defined_later.Type.Make ()

type t =
  { mutable state : State.t;
    mutable vars : Var.t list;  (** The variables that [t] guards. *)
    stamp : int  (** See [With_backtracking.Stamp]. *)
  }

module Change = struct
  (** The previous state of a guard. *)
  type nonrec t = State of t * State.t

  let undo (State (t, state)) = t.state <- state
end

include With_backtracking.Make (Change)

(* Never mutated, so never logged. *)
let none = { state = State.released; vars = []; stamp = -1 }

let create () =
  { state = State.fresh; vars = []; stamp = With_backtracking.Stamp.fresh () }

let[@inline] set_state t state =
  if With_backtracking.Stamp.needs_log t.stamp then log (State (t, t.state));
  t.state <- state

let is_live t = State.is_live t.state

let release_var_later = Defined_later.Fun.create ~name:"Btype.release_var"

let release_var v = Defined_later.Fun.get release_var_later v

let add_var t v = if is_live t then t.vars <- v :: t.vars

let acquire t = if not (t == none) then set_state t (State.acquire t.state)

let release t =
  if not (t == none)
  then (
    set_state t (State.release t.state);
    if not (is_live t) then List.iter release_var t.vars)

module Set = struct
  type guard = t

  (* Without duplicates. Small, so a list. *)
  type nonrec t = guard list

  let empty = []

  let is_empty t = List.is_empty t

  let mem guard t = List.memq guard t

  let add guard t = if mem guard t then t else guard :: List.filter is_live t

  let iter_live f t = List.iter (fun guard -> if is_live guard then f guard) t

  let is_live t = List.exists is_live t
end
