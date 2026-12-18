(* TEST
 readonly_files = "lib.mli lib.ml";
 setup-ocamlc.byte-build-env;
 flags = "-extension layout_poly_alpha";
 module = "lib.mli";
 ocamlc.byte;
 module = "lib.ml";
 ocamlc.byte;
 flags = "-extension-universe upstream -I ocamlc.byte ocamlc.byte/lib.cmo";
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

(* [with module] gives a module the signature that [module type of] gives it,
   so a module that is only known through such a signature matches. *)

module W : sig end = struct
  module type S = module type of Lib

  module Copy : S with type Sub.t = Lib.Sub.t = Lib

  module Constrained : S with module Sub = Lib.Sub = Copy
end
[%%expect{|
module W : sig end
|}]

module type Has_sub = sig
  module Sub : module type of Lib.Sub
end

module type Sub_is_lib = Has_sub with module Sub = Lib.Sub
[%%expect{|
module type Has_sub =
  sig
    module Sub :
      sig type t val make : string -> int -> t val get : t -> int end
  end
module type Sub_is_lib =
  sig
    module Sub :
      sig
        type t = Lib.Sub.t
        val make : string -> int -> t
        val get : t -> int
      end
  end
|}]

(* A signature that has modes of its own keeps them. *)

module Named (A : Lib.Adder) = struct
  module type Has_adder = sig
    module A : Lib.Adder
  end

  module type T = Has_adder with module A = A
end
[%%expect{|
module Named :
  functor (A : Lib.Adder) ->
    sig
      module type Has_adder = sig module A : Lib.Adder end
      module type T =
        sig
          module A :
            sig
              val add : Lib.acc @ local -> string @ local -> unit
              val atomic_add : int Atomic.t @ local -> int -> unit
            end
        end
    end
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

(* Nothing typechecks the wrapper that a coercion builds, so a value is not
   coerced while one of its modes is still being inferred. [run] needs a
   portable [f]: that mode is not decided yet when [run] is compared with the
   signature. *)

module Undecided : sig
  val run : (unit -> unit) -> Lib.acc -> string -> unit
end = struct
  let run f = Lib.register f; Lib.sink.write
end
[%%expect{|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   let run f = Lib.register f; Lib.sink.write
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig
           val run :
             (unit -> unit) @ portable ->
             Lib.acc @ local -> string @ local -> unit
         end
       is not included in
         sig val run : (unit -> unit) -> Lib.acc -> string -> unit end
       Values do not match:
         val run :
           (unit -> unit) @ portable ->
           Lib.acc @ local -> string @ local -> unit
       is not included in
         val run : (unit -> unit) -> Lib.acc -> string -> unit
       The type
         "(unit -> unit) @ portable ->
         Lib.acc @ local -> string @ local -> unit"
       is not compatible with the type
         "(unit -> unit) -> Lib.acc -> string -> unit"
       Type "Lib.acc @ local -> string @ local -> unit"
       is not compatible with type "Lib.acc -> string -> unit"
       The return mode was expected to be "global" but is "local"
|}]

(* [module type of] leaves such a value alone as well. Its uses are
   typechecked. *)

module Inferred = struct
  let run f = Lib.register f; Lib.sink.write
end
module Same : module type of Inferred = Inferred
let counter = ref 0
let () = Same.run (fun () -> incr counter) (Lib.create ()) ""
[%%expect{|
module Inferred :
  sig
    val run :
      (unit -> unit) @ portable -> Lib.acc @ local -> string @ local -> unit
  end
module Same :
  sig
    val run :
      (unit -> unit) @ portable -> Lib.acc @ local -> string @ local -> unit
  end
val counter : int ref = {contents = 0}
Line 6, characters 34-41:
6 | let () = Same.run (fun () -> incr counter) (Lib.create ()) ""
                                      ^^^^^^^
Error: This value is "contended"
         because it is used inside the function at line 6, characters 18-42
         which is expected to be "portable".
       However, the highlighted expression is expected to be "uncontended".
|}]

(* This also rejects code that the eta-expansion written by hand,
   [let ignore_first _ acc s = Lib.sink.write acc s], makes correct. *)

module Sound : sig
  val ignore_first : int -> Lib.acc -> string -> unit
end = struct
  let ignore_first (_ : int) = Lib.sink.write
end
[%%expect{|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   let ignore_first (_ : int) = Lib.sink.write
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig
           val ignore_first :
             int -> Lib.acc @ local -> string @ local -> unit
         end
       is not included in
         sig val ignore_first : int -> Lib.acc -> string -> unit end
       Values do not match:
         val ignore_first : int -> Lib.acc @ local -> string @ local -> unit
       is not included in
         val ignore_first : int -> Lib.acc -> string -> unit
       The type "int -> Lib.acc @ local -> string @ local -> unit"
       is not compatible with the type "int -> Lib.acc -> string -> unit"
       Type "Lib.acc @ local -> string @ local -> unit"
       is not compatible with type "Lib.acc -> string -> unit"
       The return mode was expected to be "global" but is "local"
|}]

(* The wrapper allocates when it is partially applied, so it does not stand
   for a value that must not allocate, and [module type of] drops the
   guarantee of a value that needs the wrapper. A value with one erased arrow
   does not need it: [len] keeps its guarantee. *)

module Z : sig
  val no_alloc : string -> int -> int [@@zero_alloc arity 1]
end = Lib.Zero
[%%expect{|
Line 3, characters 6-14:
3 | end = Lib.Zero
          ^^^^^^^^
Error: Signature mismatch:
       Modules do not match:
         sig
           val no_alloc : string @ local -> int -> int [@@zero_alloc arity 1]
           val len : string @ local -> int [@@zero_alloc]
         end
       is not included in
         sig val no_alloc : string -> int -> int [@@zero_alloc arity 1] end
       Values do not match:
         val no_alloc : string @ local -> int -> int [@@zero_alloc arity 1]
       is not included in
         val no_alloc : string -> int -> int [@@zero_alloc arity 1]
       The type "string @ local -> int -> int" is not compatible with the type
         "string -> int -> int"
       The return mode was expected to be "global" but is "local"
       File "lib.mli", line 57, characters 2-68: Actual declaration
|}]

module type Zero = module type of Lib.Zero
module Kept : Zero = Lib.Zero
[%%expect{|
module type Zero =
  sig
    val no_alloc : string -> int -> int
    val len : string -> int [@@zero_alloc]
  end
module Kept : Zero
|}]

(* A layout-polymorphic value is not coerced, and [module type of] leaves it
   alone. *)

module L : sig
  val f : ('a -> 'a) -> string -> int -> int
end = Lib.Layout_poly
[%%expect{|
Line 3, characters 6-21:
3 | end = Lib.Layout_poly
          ^^^^^^^^^^^^^^^
Error: Signature mismatch:
       Modules do not match:
         sig val poly_ f : ('a -> 'a) -> string @ local -> int -> int end
       is not included in
         sig val f : ('a -> 'a) -> string -> int -> int end
       Values do not match:
         val poly_ f : ('a -> 'a) -> string @ local -> int -> int
       is not included in
         val f : ('a -> 'a) -> string -> int -> int
       The type "('a -> 'a) -> string @ local -> int -> int"
       is not compatible with the type "('a -> 'a) -> string -> int -> int"
       Type "string @ local -> int -> int" is not compatible with type
         "string -> int -> int"
       The return mode was expected to be "global" but is "local"
       File "lib.mli", line 53, characters 2-58: Actual declaration
|}]

module L : module type of Lib.Layout_poly = Lib.Layout_poly
[%%expect{|
module L : sig val poly_ f : ('a -> 'a) -> string @ local -> int -> int end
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
       File "lib.mli", line 99, characters 2-44: Expected declaration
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

(* [with module] reports an alert once, although it may check the inclusion
   of two signatures. *)

module Deprecated : sig
  val x : int [@@deprecated "use y"]
  val z : string
end = struct
  let x = 1
  let z = ""
end
module type Has_a = sig module A : sig val x : int val z : int end end
module type T = Has_a with module A = Deprecated
[%%expect{|
module Deprecated : sig val x : int val z : string end
module type Has_a = sig module A : sig val x : int val z : int end end
Line 9, characters 16-48:
9 | module type T = Has_a with module A = Deprecated
                    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Alert deprecated: x
use y
Line 2, characters 2-36:
2 |   val x : int [@@deprecated "use y"]
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Definition
Line 8, characters 39-50:
8 | module type Has_a = sig module A : sig val x : int val z : int end end
                                           ^^^^^^^^^^^
  Expected signature

Line 9, characters 16-48:
9 | module type T = Has_a with module A = Deprecated
                    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: In this "with" constraint, the new definition of "A"
       does not match its original definition in the constrained signature:
       Modules do not match:
         sig val x : int val z : string end
       is not included in
         sig val x : int val z : int end
       Values do not match: val z : string is not included in val z : int
       The type "string" is not compatible with the type "int"
|}]
