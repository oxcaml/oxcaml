(* TEST
 flags = "-extension laws -allow-laws -dlaws";
 expect;
*)

(* At the end of type checking, the laws are prepared for testing outside of the
   file where they are written. This test covers the export check and ensures
   that it works correctly. Where the export succeeded, [-dlaws] prints the
   version that we export (which has, e.g., the paths remapped).

   This test uses the toplevel entry point, so the exported laws are not
   prefixed with a unit name. [export_unit] handles the normal entry point. The
   majority of tests are here, because they are easier to read. *)

(*********************)
(* The exported form *)

(* The export turns a law into its name, its parameters, and its clauses. *)

let rev = List.rev
let same_list (xs : int list) ys = xs = ys
law_? rev_rev (xs : int list) : same_list (rev (rev xs)) xs
[%%expect{|
val rev : 'a list -> 'a list = <fun>
val same_list : int list -> int list -> bool = <fun>
law rev_rev:
  parameters: (xs : int list)
  conclusion: same_list (rev (rev xs)) xs
law_? rev_rev (xs : int list) : same_list (rev (rev xs)) xs
|}]

(* The export lists the type variables of the parameter types, because a test
   must choose a type for each. It writes every path in full (e.g.,
   [Stdlib.List.length] instead of [List.length]), so the exported law does not
   depend on anything introduced via [open]. *)

law_? rev_length (xs : 'a list) : List.length (rev xs) = List.length xs
[%%expect{|
law rev_length:
  type variables: 'a
  parameters: (xs : 'a list)
  conclusion:
    Stdlib.(=) (Stdlib.List.length (rev xs)) (Stdlib.List.length xs)
law_? rev_length (xs : 'a list) : (List.length (rev xs)) = (List.length xs)
|}]

(* The export records the kind of type variable of non-default kind, because
   tests must choose a type of that kind. *)

let first (x : ('a : immediate)) (_ : ('b : float64)) = x
law_? kinds (x : ('a : immediate)) (y : ('b : float64)) : first x y = x
[%%expect{|
val first : ('a : immediate) ('b : float64). 'a -> 'b -> 'a = <fun>
law kinds:
  type variables: ('a : immediate) ('b : float64)
  parameters: (x : ('a : immediate)) (y : ('b : float64))
  conclusion: Stdlib.(=) (first x y) x
law_? kinds (x : ('a : immediate)) (y : ('b : float64)) : (first x y) = x
|}]

(* The export expands kind abbreviations. *)

kind_ k = immediate
law_? kind_abbreviation (x : ('a : k)) : (x : ('a : k)) = x
[%%expect{|
kind_ k = immediate
law kind_abbreviation:
  type variables: ('a : immediate)
  parameters: (x : ('a : immediate))
  conclusion: Stdlib.(=) (x : ('a : immediate)) x
law_? kind_abbreviation (x : ('a : immediate)) : x = x
|}]

(* Only type variable bound by the law become type variables of the law. In
   particular, the export does not list the variable of an alias ([as 'a]), or a
   universally quantified variable of a method type. *)

let is_list (_ : ([ `Nil | `Cons of int * 'a ] as 'a)) = true
let test (_ : < id : 'a. 'a -> 'a >) = true
law_? recursive (l : ([ `Nil | `Cons of int * 'a ] as 'a)) : is_list l
law_? poly (x : ('a : immediate)) (o : < id : 'a. 'a -> 'a >) : test o
[%%expect{|
val is_list : ([ `Cons of int * 'a | `Nil ] as 'a) -> bool = <fun>
val test : < id : 'a. 'a -> 'a > -> bool = <fun>
law recursive:
  parameters: (l : [ `Nil  | `Cons of (int * 'a) ] as 'a)
  conclusion: is_list l
law_? recursive (l : [ `Cons of int * 'a | `Nil ] as 'a) : is_list l
law poly:
  type variables: ('a : immediate)
  parameters: (x : ('a : immediate)) (o : < id: ('a : value) . 'a -> 'a   > )
  conclusion: test o
law_? poly (x : ('a : immediate)) (o : < id : 'a0. 'a0 -> 'a0 >) : test o
|}]

(* The export lists the laws in source order, including where the type checker
   reorders subexpressions, as it does for labelled arguments. *)

let consume ~a:() ~b:() = ()
let () =
  consume
    ~b:(let module B = struct law_? first (x : int) : x = x end in ())
    ~a:(let module A = struct law_? second (x : int) : x = x end in ())
[%%expect{|
val consume : a:unit -> b:unit -> unit = <fun>
law first:
  parameters: (x : int)
  conclusion: Stdlib.(=) x x
law second:
  parameters: (x : int)
  conclusion: Stdlib.(=) x x
|}]

(************************************)
(* Specialization of type variables *)

(* The export checks that the clauses do not specialize the type variables of
   the parameters, because a test instantiates them. It accepts a type variable
   that stays abstract, and it rejects a type variable that unifies.
   [ensure_generalization.ml] extends this test to the other ways in which the
   clauses can specialize a type variable. *)

law_? stays_abstract (x : 'a) : x = x
[%%expect{|
law stays_abstract:
  type variables: 'a
  parameters: (x : 'a)
  conclusion: Stdlib.(=) x x
law_? stays_abstract (x : 'a) : x = x
|}]

law_? unifies_with_int (x : 'a) : x + 1 = x
[%%expect{|
Line 1, characters 0-43:
1 | law_? unifies_with_int (x : 'a) : x + 1 = x
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The law "unifies_with_int" cannot be exported for testing.
       It would be exported as the law:
         law_? unifies_with_int (x : 'a) : Stdlib.(=) (Stdlib.(+) x 1) x
       Tests use the parameter types verbatim to instantiate the parameters.
       However, the clauses of the exported law specialize these types during
       type checking. It becomes:
         law_? unifies_with_int (x : int) : (x + (1)) = x
Hint: Annotate the parameters with the specialized types.
|}]


(**********************************)
(* Paths to laws from the outside *)

(* Each exported law records the modules that lead to it from the outside. A
   test generator uses this path to name the test of the law. The path is an
   approximation. The tests show where it is exact and where it is not. *)

(* The path lists the named modules around the law, outermost first. *)

module M = struct
  module N = struct
    law_? nested (x : int) : x = x
  end
end
[%%expect{|
law M.N.nested:
  parameters: (x : int)
  conclusion: Stdlib.(=) x x
module M : sig module N : sig law_? nested (x : int) : x = x end end
|}]

(* An [include] adds nothing to the path, because the law is an item of the
   including module. *)

module Including = struct
  include struct
    law_? l (x : int) : x = x
  end
end
[%%expect{|
law Including.l:
  parameters: (x : int)
  conclusion: Stdlib.(=) x x
module Including : sig law_? l (x : int) : x = x end
|}]

(* The path skips structures that have no name: [open struct], anonymous
   modules, [module type of struct], and local modules. The law is not an item
   at this path. *)

module Unnamed = struct
  open struct
    law_? in_open (x : int) : x = x
  end
  module _ = struct
    law_? in_anonymous_module (x : int) : x = x
  end
  module type T = module type of struct
    law_? in_module_type (x : int) : x = x
  end
  let () =
    let module Local = struct
      law_? in_local_module (x : int) : x = x
    end in
    ()
end
[%%expect{|
law Unnamed.in_open:
  parameters: (x : int)
  conclusion: Stdlib.(=) x x
law Unnamed.in_anonymous_module:
  parameters: (x : int)
  conclusion: Stdlib.(=) x x
law Unnamed.in_module_type:
  parameters: (x : int)
  conclusion: Stdlib.(=) x x
law Unnamed.in_local_module:
  parameters: (x : int)
  conclusion: Stdlib.(=) x x
module Unnamed :
  sig module type T = sig law_? in_module_type (x : int) : x = x end end
|}]

(* The path names a generative functor like a module. The export gives the law
   no scope, because scopes are for applicative functors (see below). *)

module Generative () = struct
  law_? in_generative_functor (x : int) : x = x
end
[%%expect{|
law Generative.in_generative_functor:
  parameters: (x : int)
  conclusion: Stdlib.(=) x x
module Generative :
  functor () -> sig law_? in_generative_functor (x : int) : x = x end
|}]

(* The path names the module or the functor whose definition contains the law,
   also when the law is in a functor argument or in the module type of a
   parameter. *)

module Ignore (X : sig end) = struct end
module Argument = Ignore (struct
  law_? in_argument (x : int) : x = x
end)
module Parameter
    (X : module type of struct
       law_? in_parameter (x : int) : x = x
     end) =
struct end
[%%expect{|
module Ignore : functor (X : sig end) -> sig end
law Argument.in_argument:
  parameters: (x : int)
  conclusion: Stdlib.(=) x x
module Argument : sig end
law Parameter.in_parameter:
  parameters: (x : int)
  conclusion: Stdlib.(=) x x
module Parameter :
  functor (X : sig law_? in_parameter (x : int) : x = x end) -> sig end
|}]

(*******************)
(* Rewriting paths *)

(* To correctly export a law, we must rewrite identifiers inside to their paths
   when accessing the file from the outside, including through modules and
   submodules. *)

(* The export rewrites a value to its path through the modules around it. The
   law can refer to a value of its own module or of a submodule. *)

module Values = struct
  let outer (x : int) = x
  module Sub = struct
    let inner (x : int) = x
    law_? in_submodule (x : int) : inner x = x
  end
  law_? in_module (x : int) : outer (Sub.inner x) = x
end
[%%expect{|
law Values.Sub.in_submodule:
  parameters: (x : int)
  conclusion: Stdlib.(=) (Values.Sub.inner x) x
law Values.in_module:
  parameters: (x : int)
  conclusion: Stdlib.(=) (Values.outer (Values.Sub.inner x)) x
module Values :
  sig
    val outer : int -> int
    module Sub :
      sig
        val inner : int -> int
        law_? in_submodule (x : int) : (inner x) = x
      end
    law_? in_module (x : int) : (outer (Sub.inner x)) = x
  end
|}]

(* The export rewrites types in the same way, in the types of the parameters
   and in the type annotations of the clauses. *)

module Types = struct
  type t = int
  module Sub = struct
    type 'a u = 'a list
    law_? types (x : t) (xs : t u) : (xs : t u) = xs
  end
end
[%%expect{|
law Types.Sub.types:
  parameters: (x : Types.t) (xs : Types.t Types.Sub.u)
  conclusion: Stdlib.(=) (xs : Types.t Types.Sub.u) xs
module Types :
  sig
    type t = int
    module Sub :
      sig type 'a u = 'a list law_? types (x : t) (xs : t u) : xs = xs end
  end
|}]

(* The export rewrites modules: the prefix of a path, a module alias, and the
   argument of a functor in a type. *)

module Modules = struct
  module N = struct
    type t = int
    let f (x : t) = x
  end
  module Alias = N
  module F (X : sig end) = struct type t = int end
  law_? modules (x : N.t) (y : F(N).t) : Alias.f x = x
end
[%%expect{|
law Modules.modules:
  parameters: (x : Modules.N.t) (y : Modules.F(Modules.N).t)
  conclusion: Stdlib.(=) (Modules.Alias.f x) x
module Modules :
  sig
    module N : sig type t = int val f : t -> t end
    module Alias = N
    module F : functor (X : sig end) -> sig type t = int end
    law_? modules (x : N.t) (y : F(N).t) : (Alias.f x) = x
  end
|}]

(* An [open] lets a law refer to items by their short names. The export
   rewrites them to their full paths, so the exported law does not need the
   [open]. *)

module Opens = struct
  module Lib = struct
    type t = int
    let f (x : t) = x
  end
  open Lib
  law_? under_open (x : t) : f x = x
end
[%%expect{|
law Opens.under_open:
  parameters: (x : Opens.Lib.t)
  conclusion: Stdlib.(=) (Opens.Lib.f x) x
module Opens :
  sig
    module Lib : sig type t = int val f : t -> t end
    law_? under_open (x : Lib.t) : (Lib.f x) = x
  end
|}]

(* An [include] makes the items of the included structure items of the
   including module. The export refers to them through the including module,
   for a law in the included structure and for a law after it. *)

module Includes = struct
  include struct
    type t = int
    let f (x : t) = x
    law_? in_include (x : t) : f x = x
  end
  law_? after_include (x : t) : f x = x
end
[%%expect{|
law Includes.in_include:
  parameters: (x : Includes.t)
  conclusion: Stdlib.(=) (Includes.f x) x
law Includes.after_include:
  parameters: (x : Includes.t)
  conclusion: Stdlib.(=) (Includes.f x) x
module Includes :
  sig
    type t = int
    val f : t -> t
    law_? in_include (x : t) : (f x) = x
    law_? after_include (x : t) : (f x) = x
  end
|}]

(* A signature on the included structure does not change this. *)

module Constrained_include = struct
  include (struct
    let f (x : int) = x
    law_? in_constrained_include (x : int) : f x = x
  end : sig val f : int -> int end)
end
[%%expect{|
law Constrained_include.in_constrained_include:
  parameters: (x : int)
  conclusion: Stdlib.(=) (Constrained_include.f x) x
module Constrained_include : sig val f : int -> int end
|}]

(**********************)
(* Inaccessible items *)

(* A law can only refer to items that a test can refer to. The export rejects a
   law that refers to inaccessible items such as hidden values, types, and
   modules. *)

(* A signature can hide a value. *)

module Hidden_value : sig end = struct
  let hidden (x : int) = x
  law_? hidden_value (x : int) : hidden x = x
end
[%%expect{|
Line 3, characters 2-45:
3 |   law_? hidden_value (x : int) : hidden x = x
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The law "hidden_value" cannot be exported for testing.
       It refers to the value "hidden", which a test cannot access.
|}]

(* A signature can hide a type. *)

module Hidden_type : sig end = struct
  type hidden = int
  law_? hidden_type (x : hidden) : x = x
end
[%%expect{|
Line 3, characters 2-40:
3 |   law_? hidden_type (x : hidden) : x = x
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The law "hidden_type" cannot be exported for testing.
       It would be exported as the law:
         law_? hidden_type (x : Hidden_type.hidden) : Stdlib.(=) x x
       This exported law fails to type check:
         Unbound type constructor "Hidden_type.hidden"
|}]


(* A signature can hide a module. *)

module Hidden_module : sig end = struct
  module Hidden = struct
    let f (x : int) = x
  end
  law_? hidden_module (x : int) : Hidden.f x = x
end
[%%expect{|
Line 5, characters 2-48:
5 |   law_? hidden_module (x : int) : Hidden.f x = x
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The law "hidden_module" cannot be exported for testing.
       It refers to the value "Hidden.f", which a test cannot access.
|}]

(* Similarly functor signatures can hide values/types/module of the result. *)

module Hidden_in_functor (X : sig type t end) : sig end = struct
  let hidden (x : X.t) = x
  law_? hidden_in_functor (x : X.t) : hidden x = x
end
[%%expect{|
Line 3, characters 2-50:
3 |   law_? hidden_in_functor (x : X.t) : hidden x = x
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The law "hidden_in_functor" cannot be exported for testing.
       It would be exported as the law:
         module _(X:sig type t end) =
           struct
             module I = (Hidden_in_functor)(X)
             law_? hidden_in_functor (x : X.t) : Stdlib.(=) (I.hidden x) x
           end
       This exported law fails to type check:
         Unbound value "I.hidden"
|}]

(* A law inside a functor can only be exported if the functor can be
   instantiated. (The export wants to bind the result as [module I = F(X)].) *)

module Hidden_functor : sig end = struct
  module F (X : sig end) = struct
    law_? hidden_functor (x : int) : x = x
  end
end
[%%expect{|
Line 3, characters 4-42:
3 |     law_? hidden_functor (x : int) : x = x
        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The law "hidden_functor" cannot be exported for testing.
       It would be exported as the law:
         module _(X:sig  end) =
           struct
             module I = (Hidden_functor.F)(X)
             law_? hidden_functor (x : int) : Stdlib.(=) x x
           end
       This exported law fails to type check:
         Unbound module "Hidden_functor.F"
|}]


(* A law exports the module types of the parameters of surrounding functors. The
   export fails when a signature hides the module type. *)

module Hidden_parameter_type : sig
  module F (X : sig type t end) : sig end
end = struct
  module type S = sig type t end
  module F (X : S) = struct
    law_? hidden_parameter_type (x : int) : x = x
  end
end
[%%expect{|
Line 6, characters 4-49:
6 |     law_? hidden_parameter_type (x : int) : x = x
        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The law "hidden_parameter_type" cannot be exported for testing.
       It would be exported as the law:
         module _(X:Hidden_parameter_type.S) =
           struct
             module I = (Hidden_parameter_type.F)(X)
             law_? hidden_parameter_type (x : int) : Stdlib.(=) x x
           end
       This exported law fails to type check:
         Unbound module type "Hidden_parameter_type.S"
|}]

(* A test cannot refer to an item of an [open struct]. *)

open struct
  let f (x : int) = x
  law_? uses_open (x : int) : f x = x
end
[%%expect{|
Line 3, characters 2-37:
3 |   law_? uses_open (x : int) : f x = x
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The law "uses_open" cannot be exported for testing.
       It refers to the value "f", which a test cannot access.
|}]

(* A test cannot refer to an item of an anonymous module. *)

module _ = struct
  let f (x : int) = x
  law_? uses_anonymous_module (x : int) : f x = x
end
[%%expect{|
Line 3, characters 2-49:
3 |   law_? uses_anonymous_module (x : int) : f x = x
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The law "uses_anonymous_module" cannot be exported for testing.
       It refers to the value "f", which a test cannot access.
|}]

(* A test cannot refer to an item of a [module type of struct]. *)

module type Of_struct = module type of struct
  let f (x : int) = x
  law_? uses_module_type (x : int) : f x = x
end
[%%expect{|
Line 3, characters 2-44:
3 |   law_? uses_module_type (x : int) : f x = x
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The law "uses_module_type" cannot be exported for testing.
       It refers to the value "f", which a test cannot access.
|}]

(* A test cannot refer to an item of a local module. *)

let () =
  let module Local = struct
    let f (x : int) = x
    law_? uses_local_module (x : int) : f x = x
  end in
  ()
[%%expect{|
Line 4, characters 4-47:
4 |     law_? uses_local_module (x : int) : f x = x
        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The law "uses_local_module" cannot be exported for testing.
       It refers to the value "f", which a test cannot access.
|}]

(* A test cannot refer to an item of a functor argument. *)

module Applied = Ignore (struct
  let f (x : int) = x
  law_? uses_argument (x : int) : f x = x
end)
[%%expect{|
Line 3, characters 2-41:
3 |   law_? uses_argument (x : int) : f x = x
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The law "uses_argument" cannot be exported for testing.
       It refers to the value "f", which a test cannot access.
|}]

(* CR sspies: We should support generative functors. It's a bit tricky. *)
(* A test cannot refer to an item of the body of a generative functor. *)

module Generative_body () = struct
  let f (x : int) = x
  law_? uses_generative_functor (x : int) : f x = x
end
[%%expect{|
Line 3, characters 2-51:
3 |   law_? uses_generative_functor (x : int) : f x = x
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The law "uses_generative_functor" cannot be exported for testing.
       It refers to the value "f", which a test cannot access.
|}]

(* A law refers to the items in scope where the file states it. The export does
   not confuse an inaccessible type with an accessible type of the same name:
   the [t] of the law is the [t] of the [open struct]. *)

module Hidden_by_open = struct
  type t = int
  open struct type t = string end
  law_? hidden_by_open (x : t) : x = x
end
[%%expect{|
Line 4, characters 2-38:
4 |   law_? hidden_by_open (x : t) : x = x
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The law "hidden_by_open" cannot be exported for testing.
       It would be exported as the law:
         law_? hidden_by_open (x : t) : Stdlib.(=) x x
       This exported law fails to type check:
         Unbound type constructor "t"
|}]

(* A later definition can shadow a type that a law refers to. From the outside,
   the name then means the later type, so the export rejects the law. *)

module Shadowed_type : sig type t = string end = struct
  include struct
    type t = int
    law_? shadowed_type (x : t) : x = x
  end
  type t = string
end
[%%expect{|
Line 4, characters 4-39:
4 |     law_? shadowed_type (x : t) : x = x
        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The law "shadowed_type" cannot be exported for testing.
       It would be exported as the law:
         law_? shadowed_type (x : t) : Stdlib.(=) x x
       This exported law fails to type check:
         Unbound type constructor "t"
|}]

(* For values, the type checker already rejects the shadowing definition. *)

module Shadowed_value = struct
  let v (x : int) = x
  law_? shadowed_value (x : int) : v x = x
  let v (x : int) = x + 1
end
[%%expect{|
Line 4, characters 6-7:
4 |   let v (x : int) = x + 1
          ^
Error: Illegal shadowing of the value "v" used by a law.
Line 3, characters 2-42:
3 |   law_? shadowed_value (x : int) : v x = x
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  The law "shadowed_value" refers to the value "v", so "v" must be accessible
  outside of this module.
|}]

(* [shadowing.ml] extends these tests to the other ways in which an item that a
   law refers to can be shadowed. *)

(************************************************)
(* No access to internal implementation details *)

(* The export checks every law against the interface of the file. A law can only
   use items exposed in the interface. In this test, signatures of modules stand
   in for the interface. *)

(* The export accepts a law that type checks against the signature: the law can
   use an abstract type as abstract, and a value at its less general type. *)

module Against_signature : sig
  type t
  val succ : t -> t
  val id : int -> int
end = struct
  type t = int
  let succ x = x + 1
  let id x = x
  law_? abstract (x : t) : succ x = succ x
  law_? less_general (x : int) : id x = x
end
[%%expect{|
law Against_signature.abstract:
  parameters: (x : Against_signature.t)
  conclusion:
    Stdlib.(=) (Against_signature.succ x) (Against_signature.succ x)
law Against_signature.less_general:
  parameters: (x : int)
  conclusion: Stdlib.(=) (Against_signature.id x) x
module Against_signature :
  sig type t val succ : t -> t val id : int -> int end
|}]

(* A law that relies on the definition of an abstract type does not type check
   outside: there, [x] is not an [int]. *)

module Abstract_type : sig
  type t
  val to_int : t -> int
end = struct
  type t = int
  let to_int (x : t) = x
  law_? abstract_type (x : t) : to_int x = x
end
[%%expect{|
Line 7, characters 2-44:
7 |   law_? abstract_type (x : t) : to_int x = x
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The law "abstract_type" cannot be exported for testing.
       It would be exported as the law:
         law_? abstract_type (x : Abstract_type.t) :
           Stdlib.(=) (Abstract_type.to_int x) x
       This exported law fails to type check:
         The value "x" has type "Abstract_type.t"
         but an expression was expected of type "int"
|}]

(* A value can have a less general type outside. The export rejects a law whose
   clauses specialize a type variable: outside, [x] must have the type [int]. *)

module Less_general : sig val f : int -> int end = struct
  let f x = x
  law_? less_general (x : 'a) : f x = x
end
[%%expect{|
Line 3, characters 2-39:
3 |   law_? less_general (x : 'a) : f x = x
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The law "less_general" cannot be exported for testing.
       It would be exported as the law:
         law_? less_general (x : 'a) : Stdlib.(=) (Less_general.f x) x
       Tests use the parameter types verbatim to instantiate the parameters.
       However, the clauses of the exported law specialize these types during
       type checking. It becomes:
         law_? less_general (x : int) : (Less_general.f x) = x
Hint: Annotate the parameters with the specialized types.
|}]

(* The same holds for type variables when they are equated. *)

module Equated : sig val f : 'a -> 'a -> bool end = struct
  let f _ _ = true
  law_? equated (x : 'a) (y : 'b) : f x y
end
[%%expect{|
Line 3, characters 2-41:
3 |   law_? equated (x : 'a) (y : 'b) : f x y
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The law "equated" cannot be exported for testing.
       It would be exported as the law:
         law_? equated (x : 'a) (y : 'b) : Equated.f x y
       Tests use the parameter types verbatim to instantiate the parameters.
       However, the clauses of the exported law specialize these types during
       type checking. It becomes:
         law_? equated (x : 'a) (y : 'a) : Equated.f x y
Hint: Annotate the parameters with the specialized types.
|}]

(* The export compares the exported law with the original law, and rejects a
   law that is not equivalent. Here the signature restricts the kind of the
   parameter of [t], so ['a] has another kind outside. *)

module Restricted_kind : sig
  type ('a : immediate) t
  val b : bool
end = struct
  type 'a t = unit
  let b = true
  law_? restricted_kind (x : 'a t) : b
end
[%%expect{|
Line 7, characters 2-38:
7 |   law_? restricted_kind (x : 'a t) : b
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The law "restricted_kind" cannot be exported for testing.
       It would be exported as the law:
         law_? restricted_kind (x : 'a Restricted_kind.t) : Restricted_kind.b
       The exported law type checks as:
         law_? restricted_kind (x : ('a : immediate) Restricted_kind.t) :
           Restricted_kind.b
       The exported law is not equivalent to the original law:
         The parameter "x" has type "'a Restricted_kind.t"
         but it is expected to have type "'a0 Restricted_kind.t"
         because the layouts of their variables are different.
         The layout of 'a is immediate
           because of the definition of t at line 2, characters 2-25.
         The layout of 'a0 is value
           because of the definition of t at line 5, characters 2-18.
|}]

(************)
(* Functors *)

(* The tests of a law in an applicative functor choose the parameters of the
   functor. For each functor around the law, the export records a scope: the
   parameters and a name for the instance of the functor. *)

(* The law refers to the parameters by their names and to the items of the
   functor body through the instance ([I]). *)

module Make (Key : sig type t val equal : t -> t -> bool end) = struct
  type 'a t = (Key.t * 'a) list
  let add k v (m : 'a t) : 'a t = (k, v) :: m
  let mem k (m : 'a t) = List.exists (fun (k', _) -> Key.equal k k') m
  law_? mem_add (k : Key.t) (v : 'a) (m : 'a t) : mem k (add k v m)
end
[%%expect{|
law Make.mem_add:
  scope: functor Make (Key : sig type t val equal : t -> t -> bool end) as I
  type variables: 'a
  parameters: (k : Key.t) (v : 'a) (m : 'a I.t)
  conclusion: I.mem k (I.add k v m)
module Make :
  functor (Key : sig type t val equal : t -> t -> bool end) ->
    sig
      type 'a t = (Key.t * 'a) list
      val add : Key.t -> 'a -> 'a t -> 'a t
      val mem : Key.t -> 'a t -> bool
      law_? mem_add (k : Key.t) (v : 'a) (m : 'a t) : mem k (add k v m)
    end
|}]

(* A law under several functors has one scope per functor, outermost first. The
   inner functor is a member of the outer instance ([I.Inner]). *)

module Outer (X : sig type t end) = struct
  let f (x : X.t) = x
  module Inner (Y : sig type t end) = struct
    let g (y : Y.t) = y
    law_? nested (x : X.t) (y : Y.t) : f x = x && g y = y
  end
end
[%%expect{|
law Outer.Inner.nested:
  scope: functor Outer (X : sig type t end) as I
  scope: functor I.Inner (Y : sig type t end) as I1
  parameters: (x : X.t) (y : Y.t)
  conclusion: Stdlib.(&&) (Stdlib.(=) (I.f x) x) (Stdlib.(=) (I1.g y) y)
module Outer :
  functor (X : sig type t end) ->
    sig
      val f : X.t -> X.t
      module Inner :
        functor (Y : sig type t end) ->
          sig
            val g : Y.t -> Y.t
            law_? nested (x : X.t) (y : Y.t) : ((f x) = x) && ((g y) = y)
          end
    end
|}]

(* For curried functors, one scope holds all parameters of a functor. A later
   parameter can depend on an earlier one. *)

module Curried (A : sig type t end) (B : sig val b : A.t end) = struct
  law_? curried (x : A.t) : x = B.b
end
[%%expect{|
law Curried.curried:
  scope: functor Curried (A : sig type t end) (B : sig val b : A.t end) as I
  parameters: (x : A.t)
  conclusion: Stdlib.(=) x B.b
module Curried :
  functor (A : sig type t end) (B : sig val b : A.t end) ->
    sig law_? curried (x : A.t) : x = B.b end
|}]

(* The export names anonymous parameters (e.g., [Arg1]), because they are bound
   in tests. *)

module Anonymous (_ : sig end) = struct
  let f (x : int) = x
  law_? anonymous_parameter (x : int) : f x = x
end
[%%expect{|
law Anonymous.anonymous_parameter:
  scope: functor Anonymous (Arg1 : sig  end) as I
  parameters: (x : int)
  conclusion: Stdlib.(=) (I.f x) x
module Anonymous :
  sig end ->
    sig
      val f : int -> int
      law_? anonymous_parameter (x : int) : (f x) = x
    end
|}]

(* A law can refer to other functors applied to the parameters. The export
   keeps such paths ([G(X).t]). *)

module G (A : sig end) : sig type t end = struct type t = int end
module Applications (X : sig end) = struct
  law_? applications (x : G(X).t) : (x : G(X).t) = x
end
[%%expect{|
module G : functor (A : sig end) -> sig type t end
law Applications.applications:
  scope: functor Applications (X : sig  end) as I
  parameters: (x : G(X).t)
  conclusion: Stdlib.(=) (x : G(X).t) x
module Applications :
  functor (X : sig end) -> sig law_? applications (x : G(X).t) : x = x end
|}]

(* The export rewrites the paths in the module types of the parameters like the
   paths in the clauses. *)

module Named_parameter_type = struct
  module type Key = sig type t end
  module F (K : Key) = struct
    law_? named_parameter_type (k : K.t) : k = k
  end
end
[%%expect{|
law Named_parameter_type.F.named_parameter_type:
  scope: functor Named_parameter_type.F (K : Named_parameter_type.Key) as I
  parameters: (k : K.t)
  conclusion: Stdlib.(=) k k
module Named_parameter_type :
  sig
    module type Key = sig type t end
    module F :
      functor (K : Key) ->
        sig law_? named_parameter_type (k : K.t) : k = k end
  end
|}]

(* The export also rewrites the paths in a [with] constraint of the module type
   of a parameter. *)

module With_module = struct
  module A = struct type t = int end
  module type S = sig module B : sig type t end end
  module F (X : S with module B = A) = struct
    law_? with_module (x : X.B.t) : x = x
  end
end
[%%expect{|
law With_module.F.with_module:
  scope: functor With_module.F
    (X : With_module.S with module B = With_module.A) as I
  parameters: (x : X.B.t)
  conclusion: Stdlib.(=) x x
module With_module :
  sig
    module A : sig type t = int end
    module type S = sig module B : sig type t end end
    module F :
      functor (X : sig module B : sig type t = int end end) ->
        sig law_? with_module (x : X.B.t) : x = x end
  end
|}]

(* A [with] constraint can refer to an earlier parameter. The export keeps the
   name of the parameter ([X]) and rewrites the functor that the file applies
   to it ([H]). *)

module With_applied_module = struct
  module H (A : sig end) = struct type t = int end
  module type S = sig module B : sig type t end end
  module F (X : sig end) (Y : S with module B = H(X)) = struct
    law_? with_applied_module (x : Y.B.t) : x = x
  end
end
[%%expect{|
law With_applied_module.F.with_applied_module:
  scope: functor With_applied_module.F (X : sig  end)
    (Y : With_applied_module.S with module B = With_applied_module.H(X)) as I
  parameters: (x : Y.B.t)
  conclusion: Stdlib.(=) x x
module With_applied_module :
  sig
    module H : functor (A : sig end) -> sig type t = int end
    module type S = sig module B : sig type t end end
    module F :
      functor (X : sig end) (Y : sig module B : sig type t = int end end) ->
        sig law_? with_applied_module (x : Y.B.t) : x = x end
  end
|}]

(* The module type of a parameter can contain a law. The export rewrites the
   clauses of this law, too. *)

module Law_in_signature
    (X : sig val v : int law_? l (x : int) : x = v end) =
struct
  law_? law_in_signature (y : int) : y = X.v
end
[%%expect{|
law Law_in_signature.law_in_signature:
  scope: functor Law_in_signature
    (X : sig val v : int law_? l (x : int) : Stdlib.(=) x v end) as I
  parameters: (y : int)
  conclusion: Stdlib.(=) y X.v
module Law_in_signature :
  functor (X : sig val v : int law_? l (x : int) : x = v end) ->
    sig law_? law_in_signature (y : int) : y = X.v end
|}]

(* The module type of a parameter can contain expressions, as in [module type
   of struct ... end]. The export rewrites the paths in these expressions
   ([g]) and keeps their local variables ([x]). *)

module Module_type_of = struct
  let g (x : int) = x
  module F (X : module type of struct let f x = g x end) = struct
    law_? module_type_of (x : int) : X.f x = x
  end
end
[%%expect{|
law Module_type_of.F.module_type_of:
  scope: functor Module_type_of.F
    (X : module type of struct let f x = Module_type_of.g x end) as I
  parameters: (x : int)
  conclusion: Stdlib.(=) (X.f x) x
module Module_type_of :
  sig
    val g : int -> int
    module F :
      functor (X : sig val f : int -> int @@ stateless end) ->
        sig law_? module_type_of (x : int) : (X.f x) = x end
  end
|}]

(* The scopes of a law bind names: the parameters and the instances. The export
   chooses these names so that they do not clash with each other or with a
   module that the exported law refers to. *)

(* The default name of an instance is [I]. When a parameter already has this
   name, the export chooses another name for the instance ([I1]). *)

module Parameter_named_instance (I : sig type t end) = struct
  let f (x : I.t) = x
  law_? parameter_named_instance (x : I.t) : f x = x
end
[%%expect{|
law Parameter_named_instance.parameter_named_instance:
  scope: functor Parameter_named_instance (I : sig type t end) as I1
  parameters: (x : I.t)
  conclusion: Stdlib.(=) (I1.f x) x
module Parameter_named_instance :
  functor (I : sig type t end) ->
    sig
      val f : I.t -> I.t
      law_? parameter_named_instance (x : I.t) : (f x) = x
    end
|}]

(* An inner functor can reuse the name of a parameter of an outer functor. The
   scopes of the law bind both parameters, so the export renames the inner one
   ([X1]). *)

module Same_parameter_name (X : sig type t end) = struct
  module Inner (X : sig type t end) = struct
    law_? same_parameter_name (x : X.t) : x = x
  end
end
[%%expect{|
law Same_parameter_name.Inner.same_parameter_name:
  scope: functor Same_parameter_name (X : sig type t end) as I
  scope: functor I.Inner (X1 : sig type t end) as I1
  parameters: (x : X1.t)
  conclusion: Stdlib.(=) x x
module Same_parameter_name :
  functor (X : sig type t end) ->
    sig
      module Inner :
        functor (X : sig type t end) ->
          sig law_? same_parameter_name (x : X.t) : x = x end
    end
|}]

(* A parameter can have the name of a global module, here [Stdlib]. The
   exported law refers to both ([Stdlib.(=)] and the type of [x]), so the export
   renames the parameter ([Stdlib1]). *)

module Parameter_named_stdlib (Stdlib : sig type t end) = struct
  law_? parameter_named_stdlib (x : Stdlib.t) : x = x
end
[%%expect{|
law Parameter_named_stdlib.parameter_named_stdlib:
  scope: functor Parameter_named_stdlib (Stdlib1 : sig type t end) as I
  parameters: (x : Stdlib1.t)
  conclusion: Stdlib.(=) x x
module Parameter_named_stdlib :
  functor (Stdlib : sig type t end) ->
    sig law_? parameter_named_stdlib (x : Stdlib.t) : x = x end
|}]

(* A parameter can have the name of a module of the file, here [Earlier]. The
   exported law refers to both (the module type of [X] and the type of [y]), so
   the export renames the parameter ([Earlier1]). *)

module Earlier = struct type t = int end
module Parameter_named_earlier
    (X : sig val x : Earlier.t end)
    (Earlier : sig type u end) =
struct
  law_? parameter_named_earlier (y : Earlier.u) : X.x = 0
end
[%%expect{|
module Earlier : sig type t = int end
law Parameter_named_earlier.parameter_named_earlier:
  scope: functor Parameter_named_earlier (X : sig val x : Earlier.t end)
    (Earlier1 : sig type u end) as I
  parameters: (y : Earlier1.u)
  conclusion: Stdlib.(=) X.x 0
module Parameter_named_earlier :
  functor (X : sig val x : Earlier.t end) (Earlier : sig type u end) ->
    sig law_? parameter_named_earlier (y : Earlier.u) : X.x = (0) end
|}]

(* A scope lists the module types of the parameters as the implementation writes
   them. If the interface of the functor demands more of a parameter, the export
   rejects the law, because a test could not apply the functor. *)

module Stronger_parameter : sig
  module F (X : sig val need : int end) : sig val b : bool end
end = struct
  module F (X : sig end) = struct
    let b = true
    law_? stronger_parameter (x : int) : b
  end
end
[%%expect{|
Line 6, characters 4-42:
6 |     law_? stronger_parameter (x : int) : b
        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The law "stronger_parameter" cannot be exported for testing.
       It would be exported as the law:
         module _(X:sig  end) =
           struct
             module I = (Stronger_parameter.F)(X)
             law_? stronger_parameter (x : int) : I.b
           end
       This exported law fails to type check:
         Modules do not match:
         sig end
       is not included in
         sig val need : int end
       The value "need" is required but not provided
|}]

(* The error for a law in a functor shows the law as a test sees it: inside the
   scopes, where the instances are bound. *)

module Nested_scopes : sig
  module Outer (X : sig type t end) : sig
    module Inner (Y : sig val y : X.t end) : sig
      type u
      val get : unit -> u
    end
  end
end = struct
  module Outer (X : sig type t end) = struct
    module Inner (Y : sig val y : X.t end) = struct
      type u = X.t
      let get () = Y.y
      law_? nested_scopes (v : unit) : get v = Y.y
    end
  end
end
[%%expect{|
Line 13, characters 6-50:
13 |       law_? nested_scopes (v : unit) : get v = Y.y
           ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The law "nested_scopes" cannot be exported for testing.
       It would be exported as the law:
         module _(X:sig type t end) =
           struct
             module I = (Nested_scopes.Outer)(X)
             module _(Y:sig val y : X.t end) =
               struct
                 module I1 = (I.Inner)(Y)
                 law_? nested_scopes (v : unit) : Stdlib.(=) (I1.get v) Y.y
               end
           end
       This exported law fails to type check:
         The value "Y.y" has type "X.t" but an expression was expected of type
           "I1.u" = "Nested_scopes.Outer(X).Inner(Y).u"
|}]

(**********)
(* Errors *)

(* This section shows every error of the export once, so that the messages can
   be compared. The sections above explain when the errors occur. *)

(* The clauses of a law specialize a type variable of its parameters. *)

law_? specialized (x : 'a) : x + 1 = x
[%%expect{|
Line 1, characters 0-38:
1 | law_? specialized (x : 'a) : x + 1 = x
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The law "specialized" cannot be exported for testing.
       It would be exported as the law:
         law_? specialized (x : 'a) : Stdlib.(=) (Stdlib.(+) x 1) x
       Tests use the parameter types verbatim to instantiate the parameters.
       However, the clauses of the exported law specialize these types during
       type checking. It becomes:
         law_? specialized (x : int) : (x + (1)) = x
Hint: Annotate the parameters with the specialized types.
|}]

module Error_specialized : sig val f : int -> int end = struct
  let f x = x
  law_? specialized_outside (x : 'a) : f x = x
end
[%%expect{|
Line 3, characters 2-46:
3 |   law_? specialized_outside (x : 'a) : f x = x
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The law "specialized_outside" cannot be exported for testing.
       It would be exported as the law:
         law_? specialized_outside (x : 'a) :
           Stdlib.(=) (Error_specialized.f x) x
       Tests use the parameter types verbatim to instantiate the parameters.
       However, the clauses of the exported law specialize these types during
       type checking. It becomes:
         law_? specialized_outside (x : int) : (Error_specialized.f x) = x
Hint: Annotate the parameters with the specialized types.
|}]

(* The type of a parameter contains a weak type variable. *)

let weak_id = List.hd [fun x -> x]
law_? weak (x : 'a) : weak_id x = x
[%%expect{|
val weak_id : '_weak1 -> '_weak1 = <fun>
Line 2, characters 0-35:
2 | law_? weak (x : 'a) : weak_id x = x
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The law "weak" cannot be exported for testing.
       The type "'_a" of its parameter "x"
       contains the non-generalizable type variable(s) "'_a".
|}]

(* The type of a parameter contains an anonymous type variable. *)

law_? anonymous (x : _ list) : x = x
[%%expect{|
Line 1, characters 0-36:
1 | law_? anonymous (x : _ list) : x = x
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The law "anonymous" cannot be exported for testing.
       The type of its parameter "x" contains an anonymous type variable.
Hint: Write out the type of "x" without underscores "_".
|}]

(* A clause refers to a value that a test cannot refer to. *)

module Error_inaccessible : sig end = struct
  let hidden (x : int) = x
  law_? inaccessible (x : int) : hidden x = x
end
[%%expect{|
Line 3, characters 2-45:
3 |   law_? inaccessible (x : int) : hidden x = x
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The law "inaccessible" cannot be exported for testing.
       It refers to the value "hidden", which a test cannot access.
|}]

(* The exported law does not type check. *)

module Error_ill_typed : sig
  type t
  val to_int : t -> int
end = struct
  type t = int
  let to_int (x : t) = x
  law_? ill_typed (x : t) : to_int x = x
end
[%%expect{|
Line 7, characters 2-40:
7 |   law_? ill_typed (x : t) : to_int x = x
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The law "ill_typed" cannot be exported for testing.
       It would be exported as the law:
         law_? ill_typed (x : Error_ill_typed.t) :
           Stdlib.(=) (Error_ill_typed.to_int x) x
       This exported law fails to type check:
         The value "x" has type "Error_ill_typed.t"
         but an expression was expected of type "int"
|}]

(* The exported law is not equivalent to the original law. *)

module Error_different : sig
  type ('a : immediate) t
  val b : bool
end = struct
  type 'a t = unit
  let b = true
  law_? different (x : 'a t) : b
end
[%%expect{|
Line 7, characters 2-32:
7 |   law_? different (x : 'a t) : b
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The law "different" cannot be exported for testing.
       It would be exported as the law:
         law_? different (x : 'a Error_different.t) : Error_different.b
       The exported law type checks as:
         law_? different (x : ('a : immediate) Error_different.t) :
           Error_different.b
       The exported law is not equivalent to the original law:
         The parameter "x" has type "'a Error_different.t"
         but it is expected to have type "'a0 Error_different.t"
         because the layouts of their variables are different.
         The layout of 'a is immediate
           because of the definition of t at line 2, characters 2-25.
         The layout of 'a0 is value
           because of the definition of t at line 5, characters 2-18.
|}]
