(* TEST
 expect;
*)

module type L = sig module type V end
[%%expect{|
module type L = sig module type V end
|}]

(* Instantiation in the signature of a recursive module. *)
module rec C : sig
  module I : sig module type X end with module type X = L
end = C
and D : sig end = D
[%%expect{|
module rec C : sig module I : sig module type X = L end end
and D : sig end
|}]
