(* TEST
 flags = "-extension laws";
 expect;
*)

(* This file tests when two paths in a law count as the same value. *)


(* A law is specific to modules and their value fields: [A] and [B] have the
   same signature, but [A.x = 0] holds where [B.x = 0] does not. We must not
   allow [A.x] and [B.x] to unify. *)

module type Int = sig val x : int end
module A : Int = struct let x = 0 end
module B : Int = struct let x = 1 end
module Different_modules : sig
  law_? same : A.x = 0
end = struct
  law_? same : B.x = 0
end
[%%expect {|
module type Int = sig val x : int end
module A : Int
module B : Int
Lines 6-8, characters 6-3:
6 | ......struct
7 |   law_? same : B.x = 0
8 | end
Error: Signature mismatch:
       Modules do not match:
         sig law_? same : B.x = (0) end
       is not included in
         sig law_? same : A.x = (0) end
       Laws do not match:
         law_? same : B.x = (0)
       is not included in
         law_? same : A.x = (0)
       The clauses of the two laws differ: "B.x = (0)" is not the same as
       "A.x = (0)".
|}]


(* The paths of a clause are compared up to module aliases, so below [Alias.f]
   and [Outer.f] are the same value. *)

module Outer = struct
  let f x = x
end
module Alias = Outer
module Through_alias : sig
  law_? l (x : int) : Outer.f x = x
end = struct
  law_? l (x : int) : Alias.f x = x
end
[%%expect {|
module Outer : sig val f : 'a -> 'a end
module Alias = Outer
module Through_alias : sig law_? l (x : int) : (Outer.f x) = x end
|}]

(* Including a module does not create new values, so below [Copy.f] and
   [Outer.f] are the same value. *)

module Copy = struct include Outer end
module Through_include : sig
  law_? l (x : int) : Outer.f x = x
end = struct
  law_? l (x : int) : Copy.f x = x
end
[%%expect {|
module Copy : sig val f : 'a -> 'a end
module Through_include : sig law_? l (x : int) : (Outer.f x) = x end
|}]

(* A definition that shadows an included value is a new value: [Shadowing.f]
   is not [Outer.f]. *)

module Shadowing = struct
  include Outer
  let f x = x + 1
end
module Through_shadowing : sig
  law_? l (x : int) : Outer.f x = x
end = struct
  law_? l (x : int) : Shadowing.f x = x
end
[%%expect {|
module Shadowing : sig val f : int -> int end
Lines 7-9, characters 6-3:
7 | ......struct
8 |   law_? l (x : int) : Shadowing.f x = x
9 | end
Error: Signature mismatch:
       Modules do not match:
         sig law_? l (x : int) : (Shadowing.f x) = x end
       is not included in
         sig law_? l (x : int) : (Outer.f x) = x end
       Laws do not match:
         law_? l (x : int) : (Shadowing.f x) = x
       is not included in
         law_? l (x : int) : (Outer.f x) = x
       The clauses of the two laws differ: "(Shadowing.f x) = x" is not the
       same as "(Outer.f x) = x".
|}]

(* As for abstract types, abstraction in a signature can cause the type
   system to forget aliasing constraints. Below, the signature hides the
   information that [Outer'.f] is the same as [Outer.f]. *)

module Outer' : sig val f : int -> int end = Outer
module Constrained : sig
  law_? l (x : int) : Outer.f x = x
end = struct
  law_? l (x : int) : Outer'.f x = x
end
[%%expect {|
module Outer' : sig val f : int -> int end
Lines 4-6, characters 6-3:
4 | ......struct
5 |   law_? l (x : int) : Outer'.f x = x
6 | end
Error: Signature mismatch:
       Modules do not match:
         sig law_? l (x : int) : (Outer'.f x) = x end
       is not included in
         sig law_? l (x : int) : (Outer.f x) = x end
       Laws do not match:
         law_? l (x : int) : (Outer'.f x) = x
       is not included in
         law_? l (x : int) : (Outer.f x) = x
       The clauses of the two laws differ: "(Outer'.f x) = x" is not the same
       as "(Outer.f x) = x".
|}]

(* A signature does not say which values a module consists of, even when it
   is derived from a module with [module type of]. We use [Copy] rather than
   [Outer] because [Copy.f] has an alias to [Outer.f] that [module type of]
   must remove. *)

module Typeof : module type of Copy = struct let f x = x end
module Through_typeof : sig
  law_? l (x : int) : Outer.f x = x
end = struct
  law_? l (x : int) : Typeof.f x = x
end
[%%expect {|
module Typeof : sig val f : 'a -> 'a @@ stateless end
Lines 4-6, characters 6-3:
4 | ......struct
5 |   law_? l (x : int) : Typeof.f x = x
6 | end
Error: Signature mismatch:
       Modules do not match:
         sig law_? l (x : int) : (Typeof.f x) = x end
       is not included in
         sig law_? l (x : int) : (Outer.f x) = x end
       Laws do not match:
         law_? l (x : int) : (Typeof.f x) = x
       is not included in
         law_? l (x : int) : (Outer.f x) = x
       The clauses of the two laws differ: "(Typeof.f x) = x" is not the same
       as "(Outer.f x) = x".
|}]

(* Strengthening a signature ([Int with A]) does not make its values the
   values of [A]: [Strengthened.x] is [1]. *)

module Strengthened : Int with A = struct let x = 1 end
module Through_strengthening : sig
  law_? same : A.x = 0
end = struct
  law_? same : Strengthened.x = 0
end
[%%expect {|
module Strengthened : sig val x : int end
Lines 4-6, characters 6-3:
4 | ......struct
5 |   law_? same : Strengthened.x = 0
6 | end
Error: Signature mismatch:
       Modules do not match:
         sig law_? same : Strengthened.x = (0) end
       is not included in
         sig law_? same : A.x = (0) end
       Laws do not match:
         law_? same : Strengthened.x = (0)
       is not included in
         law_? same : A.x = (0)
       The clauses of the two laws differ: "Strengthened.x = (0)" is not the
       same as "A.x = (0)".
|}]

(* Likewise, the constraint [with module N = A] does not make
   [With_module.N.x] the value [A.x]. *)

module With_module : sig module N : Int end with module N = A = struct
  module N = struct let x = 1 end
end
module Through_with_module : sig
  law_? same : A.x = 0
end = struct
  law_? same : With_module.N.x = 0
end
[%%expect {|
module With_module : sig module N : sig val x : int end end
Lines 6-8, characters 6-3:
6 | ......struct
7 |   law_? same : With_module.N.x = 0
8 | end
Error: Signature mismatch:
       Modules do not match:
         sig law_? same : With_module.N.x = (0) end
       is not included in
         sig law_? same : A.x = (0) end
       Laws do not match:
         law_? same : With_module.N.x = (0)
       is not included in
         law_? same : A.x = (0)
       The clauses of the two laws differ: "With_module.N.x = (0)" is not the
       same as "A.x = (0)".
|}]

(* Destructive substitution turns the alias [Y = Source] into a signature.
   [Replaced.Y.x] can then differ from [Source.x]. *)

module Source = struct type t = int let x = 0 end
module type Replaced_type = sig module Y = Source end with type Y.t := int
module Replaced : Replaced_type = struct
  module Y = struct let x = 1 end
end
module Through_substitution : sig
  law_? same : Source.x = Replaced.Y.x
end = struct
  law_? same : Source.x = Source.x
end
[%%expect {|
module Source : sig type t = int val x : int end
module type Replaced_type = sig module Y : sig val x : int end end
module Replaced : Replaced_type
Lines 8-10, characters 6-3:
 8 | ......struct
 9 |   law_? same : Source.x = Source.x
10 | end
Error: Signature mismatch:
       Modules do not match:
         sig law_? same : Source.x = Source.x end
       is not included in
         sig law_? same : Source.x = Replaced.Y.x end
       Laws do not match:
         law_? same : Source.x = Source.x
       is not included in
         law_? same : Source.x = Replaced.Y.x
       The clauses of the two laws differ: "Source.x = Source.x" is not the
       same as "Source.x = Replaced.Y.x".
|}]

(* A law in an inner module ([N] below) can refer to a value of an enclosing
   module ([M] below). *)

module M = struct
  let f x = x
  module N = struct
    law_? l (x : int) : f x = x
  end
end
[%%expect {|
module M :
  sig val f : 'a -> 'a module N : sig law_? l (x : int) : (f x) = x end end
|}]

(* [M] also matches a signature where the law of [N] refers to the [f] of the
   enclosing signature. *)

module type T = sig
  val f : int -> int
  module N : sig
    law_? l (x : int) : f x = x
  end
end
module M' : T = M
[%%expect {|
module type T =
  sig val f : int -> int module N : sig law_? l (x : int) : (f x) = x end end
module M' : T
|}]

(* [Idem] requires a law about the module's own [f]. [Not_own] states the
   law about [Other.f] instead, so it does not match [Idem]. *)

module type Idem = sig
  val f : int -> int
  law_? idem (x : int) : f (f x) = f x
end
module Other = struct let f x = x end
module Not_own = struct
  let f x = x
  law_? idem (x : int) : Other.f (Other.f x) = Other.f x
end
module Not_own_checked : Idem = Not_own
[%%expect {|
module type Idem =
  sig val f : int -> int law_? idem (x : int) : (f (f x)) = (f x) end
module Other : sig val f : 'a -> 'a end
module Not_own :
  sig
    val f : 'a -> 'a
    law_? idem (x : int) : (Other.f (Other.f x)) = (Other.f x)
  end
Line 10, characters 32-39:
10 | module Not_own_checked : Idem = Not_own
                                     ^^^^^^^
Error: Signature mismatch:
       Modules do not match:
         sig
           val f : 'a -> 'a
           law_? idem (x : int) : (Other.f (Other.f x)) = (Other.f x)
         end
       is not included in
         Idem
       Laws do not match:
         law_? idem (x : int) : (Other.f (Other.f x)) = (Other.f x)
       is not included in
         law_? idem (x : int) : (f (f x)) = (f x)
       The clauses of the two laws differ:
       "(Other.f (Other.f x)) = (Other.f x)" is not the same as
       "(f (f x)) = (f x)".
|}]

(* Rebinding a functor parameter [module Alias = X] preserves the identity of
   its values: [Alias.f] is [X.f]. *)

module Through_parameter_alias (X : sig val f : int -> int end) : sig
  law_? l (x : int) : X.f x = x
end = struct
  module Alias = X
  law_? l (x : int) : Alias.f x = x
end
[%%expect {|
module Through_parameter_alias :
  functor (X : sig val f : int -> int end) ->
    sig law_? l (x : int) : (X.f x) = x end
|}]

(* The alias [N = M] is removed from the functor parameter, so a caller
   can supply [M = A] and [N = B], with different values of [x]. *)

module Through_parameter (X : sig module M : Int module N = M end) : sig
  law_? same : X.M.x = X.N.x
end = struct
  law_? same : X.M.x = X.M.x
end
[%%expect {|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   law_? same : X.M.x = X.M.x
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig law_? same : X.M.x = X.M.x end
       is not included in
         sig law_? same : X.M.x = X.N.x end
       Laws do not match:
         law_? same : X.M.x = X.M.x
       is not included in
         law_? same : X.M.x = X.N.x
       The clauses of the two laws differ: "X.M.x = X.M.x" is not the same as
       "X.M.x = X.N.x".
|}]

(* Aliasing information is not preserved across let bindings. *)

let g = Outer.f
module Through_value : sig
  law_? l (x : int) : Outer.f x = x
end = struct
  law_? l (x : int) : g x = x
end
[%%expect {|
val g : 'a -> 'a = <fun>
Lines 4-6, characters 6-3:
4 | ......struct
5 |   law_? l (x : int) : g x = x
6 | end
Error: Signature mismatch:
       Modules do not match:
         sig law_? l (x : int) : (g x) = x end
       is not included in
         sig law_? l (x : int) : (Outer.f x) = x end
       Laws do not match:
         law_? l (x : int) : (g x) = x
       is not included in
         law_? l (x : int) : (Outer.f x) = x
       The clauses of the two laws differ: "(g x) = x" is not the same as
       "(Outer.f x) = x".
|}]
