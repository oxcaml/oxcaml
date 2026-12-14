(* TEST
 readonly_files = "lib.mli lib.ml";
 setup-ocamlc.byte-build-env;
 module = "lib.mli";
 ocamlc.byte;
 module = "lib.ml";
 ocamlc.byte;
 flags = "-upstream-source -I ocamlc.byte ocamlc.byte/lib.cmo";
 expect;
*)

(* A module is coerced to a signature whose values have the types of their
   eta-expansions. *)

module M : sig
  val add : Lib.acc -> string -> unit
  val add_sub : Lib.acc -> string -> int -> int -> unit
  val find : ?from:int -> string -> char -> int
  val callback : string -> int -> int
end = Lib
[%%expect{|
module M :
  sig
    val add : Lib.acc -> string -> unit
    val add_sub : Lib.acc -> string -> int -> int -> unit
    val find : ?from:int -> string -> char -> int
    val callback : string -> int -> int
  end
|}]

(* Primitives too. *)

module P : sig
  val length : string -> int
  val atomic_add : int Atomic.t -> int -> unit
end = Lib
[%%expect{|
module P :
  sig
    val length : string -> int
    val atomic_add : int Atomic.t -> int -> unit
  end
|}]

(* The module may be included, aliased, or the argument of a functor. *)

module I : sig
  val add : Lib.acc -> string -> unit
  module Sub : sig
    type t = Lib.Sub.t
    val make : string -> int -> t
  end
end = struct
  include Lib
end
[%%expect{|
module I :
  sig
    val add : Lib.acc -> string -> unit
    module Sub : sig type t = Lib.Sub.t val make : string -> int -> t end
  end
|}]

module A : sig
  module Sub : sig
    type t
    val make : string -> int -> t
  end
end = struct
  module Sub = Lib.Sub
end
[%%expect{|
module A : sig module Sub : sig type t val make : string -> int -> t end end
|}]

module F (X : sig val add : Lib.acc -> string -> unit end) = struct
  let add = X.add
end
module Applied = F (Lib)
[%%expect{|
module F :
  functor (X : sig val add : Lib.acc -> string -> unit end) ->
    sig val add : Lib.acc -> string -> unit end
module Applied : sig val add : Lib.acc -> string -> unit end
|}]

(* [module type of] gives values the types of their eta-expansions, so a
   module can define some of them itself. The original module still matches. *)

module T : sig end = struct
  module type S = module type of Lib

  module Redefined : S = struct
    include Lib
    let add acc s = Lib.add acc (s ^ s)
  end

  module Constrained = (Lib : S)

  module Included : S = struct include Lib end

  module G (X : S) = struct let add = X.add end

  module Applied = G (Lib)
end
[%%expect{|
module T : sig end
|}]

(* The result of a functor keeps its type equalities when it is included. *)

module R = struct
  include Lib.Make (struct end)
  let n = get (Sub.make "x" 1)
end
[%%expect{|
module R :
  sig
    module Sub : sig type t val make : string @ local -> int -> t end
    val get : Sub.t -> int
    val n : int
  end
|}]

(* A value that cannot be used at legacy modes is not coerced. *)

module N : sig
  val returns_local : string -> string
end = struct
  let returns_local = Lib.returns_local
end
[%%expect{|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   let returns_local = Lib.returns_local
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig val returns_local : string @ local -> string @ local end
       is not included in
         sig val returns_local : string -> string end
       Values do not match:
         val returns_local : string @ local -> string @ local
       is not included in
         val returns_local : string -> string
       The type "string @ local -> string @ local"
       is not compatible with the type "string -> string"
       The return mode was expected to be "global" but is "local"
|}]

(* Module type declarations must be equal: they are not coerced. *)

module E : sig
  module type Output = sig val output : Lib.acc -> string -> unit end
end = struct
  module type Output = Lib.Output
end
[%%expect{|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   module type Output = Lib.Output
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig module type Output = Lib.Output end
       is not included in
         sig
           module type Output =
             sig val output : Lib.acc -> string -> unit end
         end
       Module type declarations do not match:
         module type Output = Lib.Output
       does not match
         module type Output = sig val output : Lib.acc -> string -> unit end
       The second module type is not included in the first
       At position "module type Output = <here>"
       Module types do not match:
         sig val output : Lib.acc -> string -> unit end
       is not equal to
         Lib.Output
       At position "module type Output = <here>"
       Values do not match:
         val output : Lib.acc -> string -> unit
       is not included in
         val output : Lib.acc @ local -> string -> unit
       The type "Lib.acc -> string -> unit" is not compatible with the type
         "Lib.acc @ local -> string -> unit"
       The argument mode was expected to be "global" but is "local"
       File "lib.mli", line 64, characters 2-44: Expected declaration
|}]

(* An alert on an included value is reported where the value is used. *)

module D : sig end = struct
  include Lib
  let old = old
end
[%%expect{|
Line 3, characters 12-15:
3 |   let old = old
                ^^^
Alert deprecated: old
use [find]

module D : sig end
|}]
