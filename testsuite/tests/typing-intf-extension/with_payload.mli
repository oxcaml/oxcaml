type id = int
type t = { id : id; name : string }
type ts = t list
module type S = sig val weight : t -> int end
module Make (X : S) : sig val total : ts -> int end
val to_string : t -> string
