(* The interface that upstream code writes for [include Lib]. *)

val add : Lib.acc -> string -> unit

val add_sub : Lib.acc -> string -> int -> int -> unit

val atomic_add : int Atomic.t -> int -> unit

val staged : string -> unit -> int

module Sub : sig
  type t

  val make : string -> int -> t

  val get : t -> int
end
