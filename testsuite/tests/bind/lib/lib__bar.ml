type t = T

let x = T

module Inner = struct
  type u = U
end

type v = Inner.u

let c : v = Inner.U
