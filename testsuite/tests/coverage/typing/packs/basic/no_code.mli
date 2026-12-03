type t = int
external id : int -> int = "%identity"
module type S = sig end
class type ct = object end
module M : sig type u end
module A = M
