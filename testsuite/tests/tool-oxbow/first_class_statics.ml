module type No_public_names = sig end

let () =
  let _no_public_names = (module
    struct
      module type EquivalentPair = sig
        type t
        val lhs : t
        val rhs : t
        val equal : t -> t -> bool
        law_ lhs_eq_rhs : equal lhs rhs
      end

      module Unit : EquivalentPair = struct
        type t = unit
        let lhs : t = ()
        let rhs : t = ()
        let equal : t -> t -> bool = fun () () -> true
        law_ lhs_eq_rhs : equal lhs rhs
      end

      module LeftOrRight : EquivalentPair = struct
        type t = Left | Right
        let lhs : t = Left
        let rhs : t = Left
        let equal (lhs : t) (rhs : t) : bool =
          match lhs, rhs with
          | Left, Left | Right, Right -> true
          | Left, Right | Right, Left -> false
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
              then (module LeftOrRight : EquivalentPair)
              else (module Unit : EquivalentPair)))
        in
        let this_type_is_difficult_to_name : M.t = M.lhs in
        let module _ = struct
          law_ lhs_eq_rhs : M.equal M.lhs M.rhs
        end in
        ()
    end : No_public_names)
  in
  ()
