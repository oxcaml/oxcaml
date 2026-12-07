(* TEST
 flags = "-dshape";
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

module type S = sig
  module M: sig
    (** A module M *)
  end

  module type T = module type of struct include M end
end

[%%expect.dump {|
{
 "S"[module type] -> <.2>;
 }
|}]
[%%expect.type {|
module type S = sig module M : sig end module type T = sig end end
|}]
