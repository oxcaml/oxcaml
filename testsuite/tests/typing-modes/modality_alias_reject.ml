(* Unlike [modality_alias_crash.ml], the aliased library here contains a
   function, which does not cross portability. This is still accepted:
   [Inner] is an alias to a module from another compilation unit, which
   carries no modality and is not a runtime component of [Outer], so the
   [@@ portable] claim on [Outer_alias] holds. *)

module Outer = struct
  module Inner = Modality_alias_np_lib
end

module Outer_alias = Outer
