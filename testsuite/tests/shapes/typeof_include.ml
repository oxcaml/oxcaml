(* TEST
 flags = "-dshape";
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

module type S = sig
  module M: sig
    (** A module M *)
  end

  module type T = module type of struct include M end
end
[%%expect.type {|

module type S = sig module M : sig end module type T = sig end end
|}]
