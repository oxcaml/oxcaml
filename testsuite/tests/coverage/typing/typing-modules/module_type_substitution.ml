(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-modules/module_type_substitution.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(** nested *)

module type ENDO = sig
  module Inner:
  sig
    module type T
    module F: T -> T
  end
end
[%%expect.type {|
module type ENDO =
  sig module Inner : sig module type T module F : T -> T end end
|}]
module type ENDO_2 = ENDO with module type Inner.T = ENDO
[%%expect.type {|
module type ENDO_2 =
  sig module Inner : sig module type T = ENDO module F : T -> T end end
|}]
module type ENDO_2' = ENDO with module type Inner.T := ENDO
[%%expect.type {|
module type ENDO_2' = sig module Inner : sig module F : ENDO -> ENDO end end
|}]

module type base = sig type t = X of int | Y of float end
[%%expect.type {|
module type base = sig type t = X of int | Y of float end
|}]

module type u = sig
  type x
  type y
  module type t = sig type t = X of x | Y of y end
  module M: t
end
[%%expect.type {|
module type u =
  sig
    type x
    type y
    module type t = sig type t = X of x | Y of y end
    module M : t
  end
|}]

module type r =
  u with type x = int
     and type y = float
     and module type t = base
[%%expect.type {|
module type r =
  sig type x = int type y = float module type t = base module M : t end
|}]

(** error *)

module type r =
  u with module type t := base
[%%expect.error {|
File "_", line 1, characters 2-30:
Error: In this with constraint, the new definition of t
       does not match its original definition in the constrained signature:
       At position module type t = <here>
       Module types do not match:
         sig type t = X of x | Y of y end
       is not equal to
         base
       At position module type t = <here>
       Type declarations do not match:
         type t = X of x | Y of y
       is not included in
         type t = X of int | Y of float
       1. Constructors do not match:
         X of x
       is not the same as:
         X of int
       The type x is not equal to the type int
       2. Constructors do not match:
         Y of y
       is not the same as:
         Y of float
       The type y is not equal to the type float
       File "<phrase_4>", line 1, characters 23-53: Expected declaration
       File "<phrase_5>", line 3, characters 22-46: Actual declaration
|}]

(** First class module types require an identity *)

module type fst = sig
  module type t
  val x: (module t)
end
[%%expect.type {|
module type fst = sig module type t val x : (module t) end
|}]

module type ext
[%%expect.type {|
module type ext
|}]
module type fst_ext = fst with module type t = ext
module type fst_ext = fst with module type t := ext
[%%expect.type {|
module type fst_ext = sig val x : (module ext) end
|}]

module type fst_erased = fst with module type t := sig end
[%%expect.error {|
File "_", line 1, characters 25-58:
Error: This with constraint t := sig end makes a packed module ill-formed.
       (see manual section 12.7.3)
|}]

module type fcm_signature = sig
  module type t := sig end
  val x: (module t)
end
[%%expect.error {|
File "_", line 2, characters 2-19:
Error: The module type t is not a valid type for a packed module:
       it is defined as a local substitution (temporary name)
       for an anonymous module type. (see manual section 12.7.3)
|}]

(** Approximation and substitutions **)

(* Approximating a signature with a constraint should merge the approximated
   constraint (abstract, non destructive case) *)
module type Test_Abstract = sig
  module type S := sig
    module type A
    module X' : A
  end

  module rec X : (S with module type A = sig type t end)
  and Y : sig type u = X.X'.t end
end
[%%expect.type {|
module type Test_Abstract =
  sig
    module rec X : sig module type A = sig type t end module X' : A end
    and Y : sig type u = X.X'.t end
  end
|}]
