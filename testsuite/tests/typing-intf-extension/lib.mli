(* What [%intf] keeps: module types with a definition, type abbreviations,
   module aliases, and submodules made only of those. *)
module type S = sig
  type t

  val to_string : t -> string
end

type id = int
type named = id * string
type ints = int list
and tree = Leaf | Node of tree * tree

(* Dropped: nominal, abstract and private types, values, functors, and items
   that mention them. *)
type shape = Circle of float | Square of float
type secret
type priv = private int
type shapes = shape list
module type Shape_printer = sig val print : shape -> string end

module Types : sig
  type name = string
  module Inner : sig type names = name list end
end

module L = Stdlib.List

module Show_id : S with type t = id
val show_named : named -> string
val area : shape -> float
val count : tree -> int
val names : Types.Inner.names
