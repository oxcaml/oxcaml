(* TEST
   flags = " -typing-recovery";
   ocamlc_byte_exit_status = "2";
   setup-ocamlc.byte-build-env;
   compile_only = "true";
   ocamlc.byte;
   check-ocamlc.byte-output;
*)

module type T = sig type t end
module type Empty = sig end
module F (X : sig type t end) = struct type u = X.t end
module FT (X : T) = struct type u = X.t end
module F2 (X : T) (Y : T) = struct type v = X.t * Y.t end
module FC (X : T) = struct type c = int end
module F2C (X : T) (Y : T) = struct type c = int end
module W = struct type w end
module E = struct type t = int end

module A : sig type t val x : t end = struct type t = int end

module B : T = W

module G = FC (struct type w end)

module H = FT (W)

module K = F2 (E) (W)

module K' = F2C (struct type t end) (struct type w end)

module U = FC (struct end)

module U' = F2C (struct end) (E)

module U'' = F2C () (E)

type a = FT(W).u

type a' = F(W).u

module N : sig module I : sig type t val v : t end end = struct
  module I = struct type t = int end
end

module P : sig module Q : functor (X : sig end) -> sig end end = struct
  module Q (X : sig type t end) = struct end
end

module MT : sig module type S = sig type 'a t end end = struct
  module type S = sig type t end
end

let () =
  let module FE (X : Empty) = struct end in
  let module M @ local = struct end in
  let module _ = FE (M) in
  ()

let p = (module W : T)

let _ : A.t = A.x
open A
include N
module R = FT (A)
type g = G.c
type h = H.u
type k = K.v
type k' = K'.c
let _ : I.t = I.v
module S = struct include G include H end

let x : int = "not an int"
