(* TEST
 ocamlc_byte_exit_status = "0";
 setup-ocamlc.byte-build-env;
 ocamlc.byte;
 check-ocamlc.byte-output;
*)

(* Markers in the supported places are not reported as unused *)
module type S = sig type t end
module F (X : S) = struct type t = X.t end [@@pure]
module G = functor [@pure] (X : S) -> struct type t = X.t end
module type T = sig
  module F (X : S) : S [@@pure]
  module G : functor [@pure] (X : S) -> S
  module H : (S -> S) [@pure]
end
module type U = functor (X : S) -> S [@@pure]
module H (P : functor [@pure] (X : S) -> S) = struct end

(* Misplaced markers are *)
let x = 1 [@pure]
module M = struct end [@@pure]
module Gen () = struct end [@@pure]
module type V = sig end [@@pure]
module A = F [@@pure]
