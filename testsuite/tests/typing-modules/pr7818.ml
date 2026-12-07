(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

(* cannot_alias.ml *)
module Termsig = struct
  module Term0 = struct
    module type S = sig
      module Id : sig end
    end
  end
  module Term = struct
    module type S = sig
      module Term0 : Term0.S
      module T = Term0
    end
  end
end;;
[%%expect.type {|
|}]

module Make1 (T' : Termsig.Term.S) = struct
  module T = struct
    include T'.T
    let u = 1
  end
end;;
[%%expect.type {|
|}]

module Make2 (T' : Termsig.Term.S) = struct
  module T = struct
    include T'.T
    module Id2 = Id
    let u = 1
  end
end;;
[%%expect.type {|
|}]

module Make3 (T' : Termsig.Term.S) = struct
  module T = struct
    include T'.T
    module Id2 = Id
    let u = 1
    let u = 1
  end
end;;
[%%expect.type {|
|}]

(* cannot_alias2.ml *)
module type S = sig
  module Term0 : sig module Id : sig end end
  module T = Term0
end;;

module Make1 (T' : S)  = struct
  module Id = T'.T.Id
  module Id2 = Id
end;;
[%%expect.type {|
|}]

module Make2 (T' : S) : sig module Id : sig end module Id2 = Id end
                        with module Id := T'.Term0.Id  = struct
  module Id = T'.T.Id
  module Id2 = Id
end;;
[%%expect.error {|
Lines 2-5, characters 57-3:
2 | .........................................................struct
3 |   module Id = T'.T.Id
4 |   module Id2 = Id
5 | end..
Error: Signature mismatch:
       Modules do not match:
         sig module Id : sig end module Id2 = Id end
       is not included in
         sig module Id2 = T'.Term0.Id end
       In module "Id2":
       Module "T'.Term0.Id" cannot be aliased
|}]
[%%expect.type {|
|}]

module Make3 (T' : S) = struct
  module T = struct
    module Id = T'.T.Id
    module Id2 = Id
    let u = 1
    let u = 1
  end
end;;
[%%expect.type {|
|}]

(* unsoundness if Make1 returned an Id.x field *)
module M = Make1 (struct module Term0 =
  struct module Id = struct let x = "a" end end module T = Term0 end);;
M.Id.x;;
[%%expect.error {|
Line 1, characters 0-6:
1 | M.Id.x;;
    ^^^^^^
Error: Unbound value "M.Id.x"
|}]
[%%expect.type {|
|}]


(* cannot_alias3.ml *)
module MkT(X : sig end) = struct type t end
module type S = sig
  module Term0 : sig module Id : sig end end
  module T = Term0
  type t = MkT(T).t
end;;

module Make1 (T' : S)  = struct
  module Id = T'.T.Id
  module Id2 = Id
  type t = T'.t
end;;

module IS = struct
  module Term0 = struct module Id = struct let x = "a" end end
  module T = Term0
  type t = MkT(T).t
end;;

module M = Make1(IS);;
[%%expect.type {|
|}]


(* cannot_alias4.ml *)
(* Can be used to break module abstraction *)
(* Still sound ? *)
(* It seems to only work if Term0 and Term contain identical types *)
(* It may also be possible to do the same thing using
   Mtype.nondep_supertype anyway *)
type (_,_) eq = Eq : ('a,'a) eq
module MkT(X : Set.OrderedType) = Set.Make(X)
[%%expect.error {|
Line 1, characters 0-45:
1 | module MkT(X : Set.OrderedType) = Set.Make(X)
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Illegal shadowing of included module "MkT/2" by "MkT/1".
Line 1, characters 0-43:
1 | module MkT(X : sig end) = struct type t end
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Module "MkT/2" came from this include.
Lines 1-5, characters 0-3:
1 | module Make1 (T' : S)  = struct
2 |   module Id = T'.T.Id
3 |   module Id2 = Id
4 |   type t = T'.t
5 | end..
  The module "Make1" has no valid type if "MkT/2" is shadowed.
|}]
module type S = sig
  module Term0 : Set.OrderedType with type t = int
  module T = Term0
  type t = E of (MkT(T).t,MkT(T).t) eq
  type u = t = E of (MkT(Term0).t,MkT(T).t) eq
end;;
module F(X:S) = X;;
module rec M : S = M;;
module M' = F(M);;
module type S' = module type of M';;
module Asc = struct type t = int let compare x y = x - y end;;
module Desc = struct type t = int let compare x y = y - x end;;
module rec M1 : S' with module Term0 := Asc and module T := Desc = M1
[%%expect.error {|
Line 1, characters 0-69:
1 | module rec M1 : S' with module Term0 := Asc and module T := Desc = M1
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This variant or record definition does not match that of type "M.t"
       Constructors do not match:
         "E of (MkT(M.T).t, MkT(M.T).t) eq"
       is not the same as:
         "E of (MkT(Desc).t, MkT(Desc).t) eq"
       The type "(MkT(M.T).t, MkT(M.T).t) eq" is not equal to the type
         "(MkT(Desc).t, MkT(Desc).t) eq"
       Type "MkT(M.T).t" = "Set.Make(M.Term0).t" is not equal to type
         "MkT(Desc).t" = "Set.Make(Desc).t"
|}];;
(* And now we have a witness of MkT(Asc).t = MkT(Desc).t ... *)
let (E eq : M1.u) = (E Eq : M1.t);;
[%%expect.error {|
Line 1, characters 12-14:
1 | let (E eq : M1.u) = (E Eq : M1.t);;
                ^^
Error: Unbound module "M1"
|}]
[%%expect.type {|
|}]
