open! Unused_dep

val x : Type_dep.t

module M = Alias_dep

type f = Functor_dep.Make(Arg_dep).t

type b : immutable_data with Bound_dep.t

type k : Kind_dep.k

(* [Hidden_dep] is not mentioned here, but the kind computed for [i] refers to
   it. *)
type i = { i : Indirect_dep.t }
