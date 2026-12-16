external (=) : int -> int -> bool = "%equal"

module type EquivalentPair = sig
  type t
  val lhs : t
  val rhs : t
  val equal : t -> t -> bool
  law_ lhs_eq_rhs : equal lhs rhs
end

module Unit : EquivalentPair = struct
  type t = unit
  let lhs = ()
  let rhs = ()
  let equal () () = true
  law_ lhs_eq_rhs : equal lhs rhs
end

module Int : EquivalentPair = struct
  type t = int
  let lhs = 42
  let rhs = 42
  let equal = (=)
  law_ lhs_eq_rhs : equal lhs rhs
end

module Condition : sig
  val either : bool
end = struct
  let either = true (* secretly *)
end

let () =
  let module M : EquivalentPair =
    (val
       (if Condition.either
        then (module Int : EquivalentPair)
        else (module Unit : EquivalentPair)))
  in
  let module _ = struct
    law_ lhs_eq_rhs : M.equal M.lhs M.rhs
  end in
  ()
