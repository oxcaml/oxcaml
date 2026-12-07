(* TEST
    flags += "-extension mode_alpha -w -220";
    oxpect;
*)
[@@@oxpect.stop_after "lambda"]

(* Including module type with modalities *)
module type S = sig
  val foo : 'a -> 'a

  val bar : 'a -> 'a @@ nonportable

  val baz : 'a -> 'a @@ portable
end
[%%expect.type {|
module type S =
  sig
    val foo : 'a -> 'a
    val bar : 'a -> 'a
    val baz : 'a -> 'a @@ portable
  end
|}]

module type S' = sig
  include S @@ portable
end
[%%expect.type {|
module type S' =
  sig
    val foo : 'a -> 'a @@ portable
    val bar : 'a -> 'a @@ portable
    val baz : 'a -> 'a @@ portable
  end
|}]

module type S' = sig
  include S @@ nonportable
end
[%%expect.type {|
module type S' =
  sig
    val foo : 'a -> 'a
    val bar : 'a -> 'a
    val baz : 'a -> 'a @@ portable
  end
|}]

(* Include functor module types with modalities *)
module type S = functor (_ : sig end) -> sig
  val foo : 'a -> 'a

  val bar : 'a -> 'a @@ nonportable

  val baz : 'a -> 'a @@ portable
end
[%%expect.type {|
module type S =
  sig end ->
    sig
      val foo : 'a -> 'a
      val bar : 'a -> 'a
      val baz : 'a -> 'a @@ portable
    end
|}]

module type S' = sig
  include functor S @@ portable
end
[%%expect.type {|
module type S' =
  sig
    val foo : 'a -> 'a @@ portable
    val bar : 'a -> 'a @@ portable
    val baz : 'a -> 'a @@ portable
  end
|}]

module type S' = sig
  include functor S @@ nonportable
end
[%%expect.type {|
module type S' =
  sig
    val foo : 'a -> 'a
    val bar : 'a -> 'a
    val baz : 'a -> 'a @@ portable
  end
|}]

(* CR zqian: add tests of recursive modules & include w/ modalties, once
   modules can have modes. *)

module type S = sig
  val bar : 'a -> 'a
  module M : sig
    val foo : 'a -> 'a
  end
end
[%%expect.type {|
module type S =
  sig val bar : 'a -> 'a module M : sig val foo : 'a -> 'a end end
|}]

module type S' = sig
  include S @@ portable
end
[%%expect.type {|
module type S' =
  sig
    val bar : 'a -> 'a @@ portable
    module M : sig val foo : 'a -> 'a @@ portable end
  end
|}]

module type S' = sig
  include [@no_recursive_modalities] S @@ portable
end
[%%expect.type {|
module type S' =
  sig
    val bar : 'a -> 'a @@ portable
    module M : sig val foo : 'a -> 'a end
  end
|}]

module type T = sig
  val baz : 'a -> 'a
  module M : S
end
[%%expect.type {|
module type T = sig val baz : 'a -> 'a module M : S end
|}]

module type T' = sig
  include T @@ portable
end
[%%expect.type {|
module type T' =
  sig
    val baz : 'a -> 'a @@ portable
    module M :
      sig
        val bar : 'a -> 'a @@ portable
        module M : sig val foo : 'a -> 'a @@ portable end
      end
  end
|}]

module type T' = sig
  include [@no_recursive_modalities] T @@ portable
end
[%%expect.type {|
module type T' = sig val baz : 'a -> 'a @@ portable module M : S end
|}]

(* submodule whose type is in the signature *)
module type S = sig
  module type MT = sig
    val foo : 'a -> 'a
  end
  module M : MT
end

module type S' = sig
  include S @@ portable
end
[%%expect.type {|
module type S =
  sig module type MT = sig val foo : 'a -> 'a end module M : MT end
module type S' =
  sig
    module type MT = sig val foo : 'a -> 'a end
    module M : sig val foo : 'a -> 'a @@ portable end
  end
|}]

(* and this works deeply *)
module type S = sig
  module type MT = sig
    val foo : 'a -> 'a
  end
  module M : sig
    module N : MT
  end
end
module type S' = sig
    include S @@ portable
end
[%%expect.type {|
module type S =
  sig
    module type MT = sig val foo : 'a -> 'a end
    module M : sig module N : MT end
  end
module type S' =
  sig
    module type MT = sig val foo : 'a -> 'a end
    module M : sig module N : sig val foo : 'a -> 'a @@ portable end end
  end
|}]

(* submodule whose type is not in the signature but inside a module *)
module M = struct
  module type Foo = sig
    val foo : 'a -> 'a
  end
  module type Foo' = Foo
  module type S = sig
    module N : Foo'
  end
end
module type S' = sig
  include M.S @@ portable
end
[%%expect.type {|
module M :
  sig
    module type Foo = sig val foo : 'a -> 'a end
    module type Foo' = Foo
    module type S = sig module N : Foo' end
  end
module type S' = sig module N : sig val foo : 'a -> 'a @@ portable end end
|}]

(* include abstract module type is still not allowed *)
module type S = sig
  module type MT
  include MT @@ portable
end
[%%expect.error {|
Line 3, characters 10-12:
3 |   include MT @@ portable
              ^^
Error: This module type is not a signature
|}]
[%%expect.type {|
|}]

(* submodule of abstract type is affected by the modality *)
module type MT
module type S = sig
  module M : MT
end
module type S' = sig
  include S @@ portable
end
[%%expect.type {|
module type MT
module type S = sig module M : MT end
module type S' = sig module M : MT @@ portable end
|}]

(* strenghtened module type *)
module type S = sig
  module type T = sig
    type a
    val baz : a
    val foo : a -> a
  end
  module MT : T
  module M : T with MT
end
module type S' = sig
  include S @@ portable
end
[%%expect.type {|
module type S =
  sig
    module type T = sig type a val baz : a val foo : a -> a end
    module MT : T
    module M : sig type a = MT.a val baz : a val foo : a -> a end
  end
module type S' =
  sig
    module type T = sig type a val baz : a val foo : a -> a end
    module MT :
      sig type a val baz : a @@ portable val foo : a -> a @@ portable end
    module M :
      sig
        type a = MT.a
        val baz : a @@ portable
        val foo : a -> a @@ portable
      end
  end
|}]

(* default modalities affect include modalities, which is deep. *)
module type T = sig
  module M : sig
    val foo : 'a -> 'a
  end
end
[%%expect.type {|
module type T = sig module M : sig val foo : 'a -> 'a end end
|}]

module type T = sig @@ portable
  include T
end
[%%expect.type {|
module type T = sig module M : sig val foo : 'a -> 'a @@ portable end end
|}]

(* signature with default modality, include with a different axis *)
module type S = sig @@ portable
  val foo : 'a -> 'a
end

module type S' = sig
  include S @@ contended
end
[%%expect.type {|
module type S = sig val foo : 'a -> 'a @@ portable end
module type S' = sig val foo : 'a -> 'a @@ portable contended end
|}]

(* signature with default modality, include does not override it *)
module type S = sig @@ portable
  val foo : 'a -> 'a
end

module type S' = sig
  include S @@ nonportable contended
end
[%%expect.type {|
module type S = sig val foo : 'a -> 'a @@ portable end
module type S' = sig val foo : 'a -> 'a @@ portable contended end
|}]

(* signature S' with default modality, include adds modality on different axis *)
module type S = sig
  val foo : 'a -> 'a
end

module type S' = sig @@ portable
  include S @@ contended
end
[%%expect.type {|
module type S = sig val foo : 'a -> 'a end
module type S' = sig val foo : 'a -> 'a @@ portable contended end
|}]

(* signature S' with default modality, include overrides it *)
module type S' = sig @@ portable
  include S @@ nonportable contended
end
[%%expect.type {|
module type S' = sig val foo : 'a -> 'a @@ contended end
|}]
