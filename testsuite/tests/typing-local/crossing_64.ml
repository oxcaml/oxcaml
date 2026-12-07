(* TEST
 arch64;
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

(* Mode crossing works on immediate64 types *)
module F (M : sig type t [@@immediate64] end) = struct
  let f : M.t @ local -> _ = fun t -> t
end

[%%expect.type {|
module F :
  functor (M : sig type t : immediate64 end) ->
    sig val f : M.t @ local -> M.t end
|}]
