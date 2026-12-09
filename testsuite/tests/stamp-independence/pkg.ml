module type S = sig type t end
let x : (module S with type t = int) = (module struct type t = int end)
module M = (val x)
