module type S = sig
  type key
  type 'a t
  val find : key -> 'a t -> 'a
end

module Make (X : sig type t end) : S with type key = X.t
