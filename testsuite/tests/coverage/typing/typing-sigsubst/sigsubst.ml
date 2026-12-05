(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-sigsubst/sigsubst.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

module type Sunderscore = sig
  type (_, _) t
end with type (_, 'a) t = int * 'a
[%%expect.type {|
module type Sunderscore = sig type (_, 'a) t = int * 'a end
|}]

module type S = sig type 'a t val map : ('a -> 'b) -> 'a t -> 'b t end
[%%expect.type {|
module type S = sig type 'a t val map : ('a -> 'b) -> 'a t -> 'b t end
|}]
module type S1 = S with type 'a t := 'a list
[%%expect.type {|
module type S1 = sig val map : ('a -> 'b) -> 'a list -> 'b list end
|}]

module type S2 = S with type 'a t := (string * 'a) list
[%%expect.type {|
module type S2 =
  sig val map : ('a -> 'b) -> (string * 'a) list -> (string * 'b) list end
|}]

module type S = sig
  type t = [ `Foo ]
  type s = private [< t ]
end with type t := [ `Foo ]
[%%expect.type {|
module type S = sig type s = private [< `Foo ] end
|}]

(* but not when replacing a path by a type expression *)
type 'a t constraint 'a = 'b list
[%%expect.type {|
type 'a t constraint 'a = 'b list
|}]
module type S = sig
  type 'a t2 constraint 'a = 'b list
  type 'a mylist = 'a list
  val x : int mylist t2
end with type 'a t2 := 'a t * bool
[%%expect.error {|
File "_", lines 1-4, characters 16-34:
Error: Destructive substitutions are not supported for constrained 
       types (other than when replacing a type constructor with 
       a type constructor with the same arguments).
|}]

(* Issue where the typer weakens an alias, which breaks the typing of the rest
   of the signature. (MPR#7723)*)
module type S = sig
  module M1 : sig type t = int end
  module M2 = M1
  module M3 : sig module M = M2 end
  module F(X : sig module M = M1 end) : sig type t end
  type t = F(M3).t
end with type M2.t = int
[%%expect.type {|
module type S =
  sig
    module M1 : sig type t = int end
    module M2 = M1
    module M3 : sig module M = M2 end
    module F : functor (X : sig module M = M1 end) -> sig type t end
    type t = F(M3).t
  end
|}]

type (_, _) eq = Refl : ('a, 'a) eq
[%%expect.type {|
type (_, _) eq = Refl : ('a, 'a) eq
|}]

module Equal (M : Set.OrderedType) (N : Set.OrderedType with type t = M.t) : sig
  val eq : (Set.Make(M).t, Set.Make(N).t) eq
end = struct
  type meq = Eq of (Set.Make(M).t, Set.Make(M).t) eq
  module type S = sig
    module N = M
    type neq = meq = Eq of (Set.Make(M).t, Set.Make(N).t) eq
  end
  module type T = S with type N.t = M.t with module N := N;;
  module rec T : T = T
  let eq =
    let T.Eq eq = Eq Refl in
    eq
end
[%%expect.error {|
File "_", line 5, characters 4-16:
Error: Functor arguments, such as M, cannot be aliased
|}]
