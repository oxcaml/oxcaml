(* TEST
 flags = "-extension module_strengthening";
 oxpect;
*)

(* From testsuite/tests/typing-modules/strengthening.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

module type S1 = sig
  module type T
  module M : T
  module N : T with M
  module F(X:T) : T
  module O : T with F(M)
end
[%%expect.type {|
module type S1 =
  sig
    module type T
    module M : T
    module N : (T with M)
    module F : functor (X : T) -> T
    module O : (T with F(M))
  end
|}]


module type S2 = sig
  module type T
  module M : sig end
  module N : T with M
end
[%%expect.error {|
File "_", line 3, characters 13-21:
Error: In this strengthened module type, the type of M
       does not match the underlying type
       Modules do not match: sig end is not included in T
|}]


module Expand_destructive_with = struct
  module type S = sig
    module type T = sig type t val foo : t -> t end
    module M : T
    module N : T with M
  end

  module F(X:S with type M.t := int) = struct
    let bar = X.N.foo 1
  end
end
[%%expect.type {|
module Expand_destructive_with :
  sig
    module type S =
      sig
        module type T = sig type t val foo : t -> t end
        module M : T
        module N : sig type t = M.t val foo : t -> t end
      end
    module F :
      functor
        (X : sig
               module type T = sig type t val foo : t -> t end
               module M : sig val foo : int -> int end
               module N : sig type t = int val foo : t -> t end
             end)
        -> sig val bar : X.N.t end
  end
|}]


module Destructive_with2 = struct
  module type S = sig module A : sig type t end end

  module type T = sig
    module M : S
    module N : S with M
  end

  module F(X : S) : T with module M := X = struct
    module N = X
  end
end
[%%expect.error {|
File "_", lines 8-10, characters 43-5:
Error: Signature mismatch:
       Modules do not match:
         sig module N : sig module A : sig type t = X.A.t end end end
       is not included in
         sig module N : sig module A = X.A end end
       In module N:
       Modules do not match:
         sig module A = N.A end
       is not included in
         sig module A = X.A end
       In module N.A:
       Module X.A cannot be aliased
|}]


module Destructive_with3 = struct
  module type S

  module type T = sig
    module M : S
    module N : S with M
  end

  module F(X : S) : T with module M := X = struct
    module N = X
  end
end
[%%expect.error {|
File "_", lines 8-10, characters 43-5:
Error: Signature mismatch:
       Modules do not match:
         sig module N : (S with X) end
       is not included in
         sig module N : (S with X) end
       In module N:
       Module X cannot be aliased
|}]


module Recursive = struct
  module rec M : sig end with N = N
  and N : sig end = struct end
end
[%%expect.error {|
File "_", line 1, characters 30-31:
Error: This module type is recursive. This use of the recursive module N
       within the definition of the module M
       makes the module type of M depend on the module type of N.
       Such recursive definitions of module types are not allowed.
|}]

