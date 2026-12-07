(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

type 'a seq = 'a list

module Make (A : sig type t end) = struct
  type t = A.t seq
end

module H = Make (struct type t end)

[%%expect.type {|
module H : sig type t : value non_float end
|}]
