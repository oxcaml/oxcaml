(* TEST
   flags = " -typing-recovery -extension layout_poly_alpha";
   ocamlc_byte_exit_status = "2";
   setup-ocamlc.byte-build-env;
   compile_only = "true";
   ocamlc.byte;
   check-ocamlc.byte-output;
*)

module Plain : sig val f : int -> float end = struct let f x = x end
let _ : float = Plain.f 1

module Any : sig val f : ('a : any). 'a -> 'a end = struct let f x = x end
let _ = Any.f

module type Id = sig val poly_ id : 'a -> 'a end

module Not_poly : Id = struct let id x = x end
let _ = Not_poly.id

module F_bits64_gen (M : sig val f : ('a : bits64). 'a -> 'a end) : sig
  val f : layout_ x. ('a : x). 'a -> 'a
end = M

module Eq = struct
  let poly_ k x y =
    let ignore _ = () in
    ignore x; ignore y;
    x
end

module type Id_prod = module type of struct
  let poly_ id x =
    let _ = (fun a b -> Eq.k #(a, b) x) in
    x
end

module Prod : Id_prod = struct let id x = x end
let _ = Prod.id

module Portable : sig val f : unit -> unit @@ portable end = struct
  let r = ref 0
  let f () = incr r
end
let () = Portable.f ()

module Apply (X : sig val f : int -> int end) = struct let g = X.f end
module Applied = Apply (struct let f x = x +. 1. end)
let _ : int = Applied.g 1

let r = ref []
module Weak : sig val x : 'a list ref end = struct let x = r end
let () = r := [1]

let weak_fixed y =
  let module M : Id = struct let id = y end in
  ignore (y : float# -> float#)

let weak_generalized y =
  let module M : sig val f : 'a @ unique -> 'a end = struct let f = y end in
  fun x -> y x

let poly_ weak_sort_result x =
  let module M : sig val f : ('a : bits64). 'a -> 'a end = struct
    let f _ = x
  end in
  x

module Swapped : sig
  val f : ('a : bits64) ('b : float64). 'a -> 'b -> 'a
end = struct
  let f (x : (_ : float64)) (_ : (_ : bits64)) = x
end
let _ = Swapped.f

module Bounds : sig
  val f : ('a : value mod portable) ('b : value mod contended). 'a -> 'b -> 'a
end = struct
  let f (x : (_ : value mod portable))
        (_ : (_ : value mod portable contended)) = x
end
let _ = Bounds.f

module Nested_product : sig
  val f : ('a : value & (bits64 & float64)). 'a -> 'a
end = struct
  let f (x : (_ : (value & bits64) & float64)) = x
end
let _ = Nested_product.f

module Abstract_kind (K : sig kind_ k end) : sig
  type ('a : any) t
  val f : ('a : K.k). 'a t -> 'a t
end = struct
  type ('a : any) t
  let f (x : (_ : K.k mod portable) t) = x
end

module Poly_param : sig
  val f : ('b : float64). (('a : bits64). 'a -> 'b) -> 'b
end = struct
  let f (type b : bits64) (g : ('a : bits64). 'a -> b) : b = assert false
end
let _ = Poly_param.f

module Layout_bound (M : sig
  val f : layout_ l. ('a : l mod contended) ('b : bits64). 'a -> 'b -> 'a
end) : sig
  val f : layout_ l. ('a : l) ('b : bits64). 'a -> 'b -> 'a
end = M

module Shared_layout (M : sig
  val f : layout_ l. ('a : l) ('b : l). 'a -> 'b -> 'a
end) : sig
  val f : layout_ l l'. ('a : l) ('b : l'). 'a -> 'b -> 'a
end = M

module Result : sig
  val f : ('a : bits64) ('b : value & float64). 'a -> 'b -> int
end = struct
  let f (_ : (_ : bits64)) (_ : (_ : value & float64)) = "hello"
end
let _ = Result.f

let t : string = 10
