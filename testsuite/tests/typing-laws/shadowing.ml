(* TEST
 flags = "-extension laws -allow-laws -dlaws";
 expect;
*)

(* A law refers to the items that are in scope where it is written. A test
   refers to the same items by their paths from the outside. If a later item
   after the law shadows an item that a law uses, the original item used in the
   law is no longer accessible. The type checker has to make sure that no case
   slips through, since it could lead to tests testing a different law than the
   one that was originally written.

   Most tests have the same shape. The first [f] is 3, the law states [f = 4],
   and a later [f] is 4. The law is false where it is written, and it would be
   true for the later [f].

   This test uses the toplevel entry point, which type checks one item at a
   time. The tests therefore put their items into a module. [shadowing_unit.ml]
   covers the items of a compiled file. *)

module Three = struct let f = 3 end
module Four = struct let f = 4 end
module Ignore (X : sig end) = struct end
let same (_ : 'a) (_ : 'a) = true
[%%expect{|
module Three : sig val f : int end
module Four : sig val f : int end
module Ignore : functor (X : sig end) -> sig end
val same : 'a -> 'a -> bool = <fun>
|}]

(*******************************************)
(* Shadowing that the type checker rejects *)

(* The type checker rejects an item that shadows a value of a law, if the law is
   an item of the signature of the module. The item can be a definition, an
   [include] of a structure, or an [include] of a module. *)

module By_definition = struct
  let f = 3
  law_? l : f = 4
  let f = 4
end
[%%expect{|
Line 4, characters 6-7:
4 |   let f = 4
          ^
Error: Illegal shadowing of the value "f" used by a law.
Line 3, characters 2-17:
3 |   law_? l : f = 4
      ^^^^^^^^^^^^^^^
  The law "l" refers to the value "f", so "f" must be accessible
  outside of this module.
|}]

module By_include = struct
  let f = 3
  law_? l : f = 4
  include struct let f = 4 end
end
[%%expect{|
Line 4, characters 2-30:
4 |   include struct let f = 4 end
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Illegal shadowing of the value "f" used by a law.
Line 3, characters 2-17:
3 |   law_? l : f = 4
      ^^^^^^^^^^^^^^^
  The law "l" refers to the value "f", so "f" must be accessible
  outside of this module.
|}]

module By_include_of_module = struct
  let f = 3
  law_? l : f = 4
  include Four
end
[%%expect{|
Line 4, characters 2-14:
4 |   include Four
      ^^^^^^^^^^^^
Error: Illegal shadowing of the value "f" used by a law.
Line 3, characters 2-17:
3 |   law_? l : f = 4
      ^^^^^^^^^^^^^^^
  The law "l" refers to the value "f", so "f" must be accessible
  outside of this module.
|}]

(* The law can also be in a submodule, in the body of a functor, or in a module
   type. *)

module In_submodule = struct
  let f = 3
  module Sub = struct law_? l : f = 4 end
  let f = 4
end
[%%expect{|
Line 4, characters 6-7:
4 |   let f = 4
          ^
Error: Illegal shadowing of the value "f" used by a law.
Line 3, characters 22-37:
3 |   module Sub = struct law_? l : f = 4 end
                          ^^^^^^^^^^^^^^^
  The law "l" refers to the value "f", so "f" must be accessible
  outside of this module.
|}]

module In_functor = struct
  let f = 3
  module F (X : sig end) = struct law_? l : f = 4 end
  let f = 4
end
[%%expect{|
Line 4, characters 6-7:
4 |   let f = 4
          ^
Error: Illegal shadowing of the value "f" used by a law.
Line 3, characters 34-49:
3 |   module F (X : sig end) = struct law_? l : f = 4 end
                                      ^^^^^^^^^^^^^^^
  The law "l" refers to the value "f", so "f" must be accessible
  outside of this module.
|}]

module In_module_type = struct
  let f = 3
  module type S = sig law_? l : f = 4 end
  let f = 4
end
[%%expect{|
Line 4, characters 6-7:
4 |   let f = 4
          ^
Error: Illegal shadowing of the value "f" used by a law.
Line 3, characters 22-37:
3 |   module type S = sig law_? l : f = 4 end
                          ^^^^^^^^^^^^^^^
  The law "l" refers to the value "f", so "f" must be accessible
  outside of this module.
|}]

(* The same holds for the items of a signature. *)

module type In_signature = sig
  val f : int
  law_? l : f = 4
  val f : int
end
[%%expect{|
Line 4, characters 2-13:
4 |   val f : int
      ^^^^^^^^^^^
Error: Illegal shadowing of the value "f" used by a law.
Line 3, characters 2-17:
3 |   law_? l : f = 4
      ^^^^^^^^^^^^^^^
  The law "l" refers to the value "f", so "f" must be accessible
  outside of this module.
|}]

(* A law cannot use a value of an [open struct]. From the outside, the name
   means the earlier [f] of the module. *)

module By_open = struct
  let f = 4
  open struct let f = 3 end
  law_? l : f = 4
end
[%%expect{|
Line 3, characters 2-27:
3 |   open struct let f = 3 end
      ^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The value "f" introduced by this open is used by a law.
Line 4, characters 2-17:
4 |   law_? l : f = 4
      ^^^^^^^^^^^^^^^
  The law "l" refers to the value "f", so "f" must be accessible
  outside of this module.
|}]

(* The type checker also rejects an item that shadows a module, a type, or a
   module type of a law. *)

module Module = struct
  include struct module N = struct let f = 3 end end
  law_? l : N.f = 4
  include struct module N = struct let f = 4 end end
end
[%%expect{|
Line 4, characters 2-52:
4 |   include struct module N = struct let f = 4 end end
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Illegal shadowing of the module "N" used by a law.
Line 3, characters 2-19:
3 |   law_? l : N.f = 4
      ^^^^^^^^^^^^^^^^^
  The law "l" refers to the module "N", so "N" must be accessible
  outside of this module.
|}]

module Type = struct
  include struct type t = A end
  law_? l (x : t) : x = x
  include struct type t = B end
end
[%%expect{|
Line 4, characters 2-31:
4 |   include struct type t = B end
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Illegal shadowing of the type "t" used by a law.
Line 3, characters 2-25:
3 |   law_? l (x : t) : x = x
      ^^^^^^^^^^^^^^^^^^^^^^^
  The law "l" refers to the type "t", so "t" must be accessible
  outside of this module.
|}]

module Module_type = struct
  include struct module type S = sig val x : int end end
  law_? l (m : (module S)) : same m m
  include struct module type S = sig end end
end
[%%expect{|
Line 4, characters 2-44:
4 |   include struct module type S = sig end end
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Illegal shadowing of the module type "S" used by a law.
Line 3, characters 2-37:
3 |   law_? l (m : (module S)) : same m m
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  The law "l" refers to the module type "S", so "S" must be accessible
  outside of this module.
|}]

(* A later law cannot shadow a law that is written in the structure itself.
   Thus, an [include] cannot shadow a value together with the law about it. *)

module Law_defined_twice = struct
  let f = 3
  law_? l : f = 4
  include struct
    let f = 4
    law_? l : f = 4
  end
end
[%%expect{|
Lines 4-7, characters 2-5:
4 | ..include struct
5 |     let f = 4
6 |     law_? l : f = 4
7 |   end
Error: Multiple definition of the law name "l".
       Names must be unique in a given structure or signature.
|}]

(***************************)
(* Laws that a law shadows *)

(* A law of an [include] is different: a later law of the same name can shadow
   it. The type checker then removes the first law from the signature, so it
   accepts an item that shadows a value of the first law. The export still
   finds the first law. It rejects the law, because a test has no path to the
   first [f]. *)

module Law_shadowed = struct
  include struct
    let f = 3
    law_? l : f = 4
  end
  include struct
    let f = 4
    law_? l : f = 4
  end
end
[%%expect{|
Line 4, characters 4-19:
4 |     law_? l : f = 4
        ^^^^^^^^^^^^^^^
Error: The law "l" cannot be exported for testing.
       It refers to the value "f", which a test cannot access.
|}]

(* The value and the law can be shadowed by separate items, in this order. *)

module Law_shadowed_later = struct
  include struct
    let f = 3
    law_? l : f = 4
  end
  let f = 4
  include struct law_? l : 4 = 4 end
end
[%%expect{|
Line 4, characters 4-19:
4 |     law_? l : f = 4
        ^^^^^^^^^^^^^^^
Error: The law "l" cannot be exported for testing.
       It refers to the value "f", which a test cannot access.
|}]

(* A law of the structure itself can shadow the law of an [include]. *)

module Law_shadowed_by_definition = struct
  include struct
    let f = 3
    law_? l : f = 4
  end
  let f = 4
  law_? l : f = 4
end
[%%expect{|
Line 4, characters 4-19:
4 |     law_? l : f = 4
        ^^^^^^^^^^^^^^^
Error: The law "l" cannot be exported for testing.
       It refers to the value "f", which a test cannot access.
|}]

(* The first [f] can be a value of the structure, or a value of an included
   module. *)

module Value_of_structure = struct
  let f = 3
  include struct law_? l : f = 4 end
  let f = 4
  include struct law_? l : f = 4 end
end
[%%expect{|
Line 3, characters 17-32:
3 |   include struct law_? l : f = 4 end
                     ^^^^^^^^^^^^^^^
Error: The law "l" cannot be exported for testing.
       It refers to the value "f", which a test cannot access.
|}]

module Value_of_included_module = struct
  include Three
  include struct law_? l : f = 4 end
  let f = 4
  include struct law_? l : f = 4 end
end
[%%expect{|
Line 3, characters 17-32:
3 |   include struct law_? l : f = 4 end
                     ^^^^^^^^^^^^^^^
Error: The law "l" cannot be exported for testing.
       It refers to the value "f", which a test cannot access.
|}]

(* The [include] of the first law can itself shadow the first [f]. *)

module Shadowed_by_own_include = struct
  let f = 3
  include struct
    law_? l : f = 4
    let f = 4
  end
  include struct law_? l : f = 4 end
end
[%%expect{|
Line 4, characters 4-19:
4 |     law_? l : f = 4
        ^^^^^^^^^^^^^^^
Error: The law "l" cannot be exported for testing.
       It refers to the value "f", which a test cannot access.
|}]

(* The export rejects the first law in the same way if the includes are nested,
   or in the body of a functor. *)

module Nested_includes = struct
  include struct
    include struct
      let f = 3
      law_? l : f = 4
    end
    include struct
      let f = 4
      law_? l : f = 4
    end
  end
end
[%%expect{|
Line 5, characters 6-21:
5 |       law_? l : f = 4
          ^^^^^^^^^^^^^^^
Error: The law "l" cannot be exported for testing.
       It refers to the value "f", which a test cannot access.
|}]

module In_functor_body (X : sig end) = struct
  include struct
    let f = 3
    law_? l : f = 4
  end
  include struct
    let f = 4
    law_? l : f = 4
  end
end
[%%expect{|
Line 4, characters 4-19:
4 |     law_? l : f = 4
        ^^^^^^^^^^^^^^^
Error: The law "l" cannot be exported for testing.
       It refers to the value "f", which a test cannot access.
|}]

(* A signature does not change this, on the module or on the [include]. *)

module With_signature : sig
  val f : int
  law_? l : f = 4
end = struct
  include struct
    let f = 3
    law_? l : f = 4
  end
  include struct
    let f = 4
    law_? l : f = 4
  end
end
[%%expect{|
Line 7, characters 4-19:
7 |     law_? l : f = 4
        ^^^^^^^^^^^^^^^
Error: The law "l" cannot be exported for testing.
       It refers to the value "f", which a test cannot access.
|}]

module With_signature_on_include = struct
  include (struct
    let f = 3
    law_? l : f = 4
  end : sig val f : int law_? l : f = 4 end)
  include struct
    let f = 4
    law_? l : f = 4
  end
end
[%%expect{|
Line 4, characters 4-19:
4 |     law_? l : f = 4
        ^^^^^^^^^^^^^^^
Error: The law "l" cannot be exported for testing.
       It refers to the value "f", which a test cannot access.
|}]

(*********************************)
(* Laws outside of the signature *)

(* The type checker also accepts an item that shadows a value of a law, if the
   law is not an item of the signature. The law can be in a local module, in an
   anonymous module, in a module or a functor with a signature that hides it,
   in an [open struct], or in the argument of a functor. The export rejects the
   law in each case. *)

module In_local_module = struct
  let f = 3
  let () = let module Local = struct law_? l : f = 4 end in ()
  let f = 4
end
[%%expect{|
Line 3, characters 37-52:
3 |   let () = let module Local = struct law_? l : f = 4 end in ()
                                         ^^^^^^^^^^^^^^^
Error: The law "l" cannot be exported for testing.
       It refers to the value "f", which a test cannot access.
|}]

module In_anonymous_module = struct
  let f = 3
  module _ = struct law_? l : f = 4 end
  let f = 4
end
[%%expect{|
Line 3, characters 20-35:
3 |   module _ = struct law_? l : f = 4 end
                        ^^^^^^^^^^^^^^^
Error: The law "l" cannot be exported for testing.
       It refers to the value "f", which a test cannot access.
|}]

module In_sealed_module = struct
  let f = 3
  module Sealed : sig end = struct law_? l : f = 4 end
  let f = 4
end
[%%expect{|
Line 3, characters 35-50:
3 |   module Sealed : sig end = struct law_? l : f = 4 end
                                       ^^^^^^^^^^^^^^^
Error: The law "l" cannot be exported for testing.
       It refers to the value "f", which a test cannot access.
|}]

module In_sealed_functor = struct
  let f = 3
  module Sealed (X : sig end) : sig end = struct law_? l : f = 4 end
  let f = 4
end
[%%expect{|
Line 3, characters 49-64:
3 |   module Sealed (X : sig end) : sig end = struct law_? l : f = 4 end
                                                     ^^^^^^^^^^^^^^^
Error: The law "l" cannot be exported for testing.
       It refers to the value "f", which a test cannot access.
|}]

module In_open = struct
  let f = 3
  open struct law_? l : f = 4 end
  let f = 4
end
[%%expect{|
Line 3, characters 14-29:
3 |   open struct law_? l : f = 4 end
                  ^^^^^^^^^^^^^^^
Error: The law "l" cannot be exported for testing.
       It refers to the value "f", which a test cannot access.
|}]

module In_argument = struct
  let f = 3
  module Applied = Ignore (struct law_? l : f = 4 end)
  let f = 4
end
[%%expect{|
Line 3, characters 34-49:
3 |   module Applied = Ignore (struct law_? l : f = 4 end)
                                      ^^^^^^^^^^^^^^^
Error: The law "l" cannot be exported for testing.
       It refers to the value "f", which a test cannot access.
|}]

(* The signature of an [include] can hide the law together with its [f]. From
   the outside, [f] is then the [f] of the including module. *)

module Hidden_by_signature_on_include = struct
  let f = 4
  include (struct
    let f = 3
    law_? l : f = 4
  end : sig end)
end
[%%expect{|
Line 5, characters 4-19:
5 |     law_? l : f = 4
        ^^^^^^^^^^^^^^^
Error: The law "l" cannot be exported for testing.
       It refers to the value "f", which a test cannot access.
|}]

(************************)
(* Other kinds of items *)

(* The export rejects a law that uses a shadowed module. The law can refer to a
   value of the module, or it can be a law of the module. *)

module Shadowed_module = struct
  include struct
    module N = struct let f = 3 end
    law_? l : N.f = 4
  end
  module N = struct let f = 4 end
  include struct law_? l : N.f = 4 end
end
[%%expect{|
Line 4, characters 4-21:
4 |     law_? l : N.f = 4
        ^^^^^^^^^^^^^^^^^
Error: The law "l" cannot be exported for testing.
       It refers to the value "N.f", which a test cannot access.
|}]

module Law_of_shadowed_module = struct
  include struct
    module N = struct
      let f = 3
      law_? l : f = 4
    end
  end
  module N = struct let f = 4 end
end
[%%expect{|
Line 5, characters 6-21:
5 |       law_? l : f = 4
          ^^^^^^^^^^^^^^^
Error: The law "l" cannot be exported for testing.
       It refers to the value "f", which a test cannot access.
|}]

(* The type checker accepts an item that shadows a type abbreviation of a law,
   because it can expand the abbreviation in the signature. The export prints
   the type as it is written, so it rejects the law. *)

module Shadowed_abbreviation = struct
  include struct type t = bool end
  law_? l (x : t) : x = x
  type t = int
end
[%%expect{|
Line 3, characters 2-25:
3 |   law_? l (x : t) : x = x
      ^^^^^^^^^^^^^^^^^^^^^^^
Error: The law "l" cannot be exported for testing.
       It would be exported as the law:
         law_? l (x : t) : Stdlib.(=) x x
       This exported law fails to type check:
         Unbound type constructor "t"
|}]

(* The export also rejects a law that uses a shadowed variant type, module
   type, or class. *)

module Shadowed_variant = struct
  include struct type t = A end
  let () = let module Local = struct law_? l (x : t) : x = x end in ()
  type t = B
end
[%%expect{|
Line 3, characters 37-60:
3 |   let () = let module Local = struct law_? l (x : t) : x = x end in ()
                                         ^^^^^^^^^^^^^^^^^^^^^^^
Error: The law "l" cannot be exported for testing.
       It would be exported as the law:
         law_? l (x : t) : Stdlib.(=) x x
       This exported law fails to type check:
         Unbound type constructor "t"
|}]

module Shadowed_module_type = struct
  include struct module type S = sig val x : int end end
  let () =
    let module Local = struct law_? l (m : (module S)) : same m m end in
    ()
  include struct module type S = sig end end
end
[%%expect{|
Line 4, characters 30-65:
4 |     let module Local = struct law_? l (m : (module S)) : same m m end in
                                  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The law "l" cannot be exported for testing.
       It would be exported as the law:
         law_? l (m : (module S)) : same m m
       This exported law fails to type check:
         Unbound module type "S"
|}]

module Shadowed_class = struct
  include struct class c = object method m = 3 end end
  let () = let module Local = struct law_? l (o : c) : same o o end in ()
  include struct class c = object method m = true end end
end
[%%expect{|
Line 3, characters 37-63:
3 |   let () = let module Local = struct law_? l (o : c) : same o o end in ()
                                         ^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The law "l" cannot be exported for testing.
       It would be exported as the law:
         law_? l (o : c) : same o o
       This exported law fails to type check:
         Unbound type constructor "c"
|}]

(* A type that has no path from the outside is printed by its name. If the
   name is the name of a type that every test can refer to, the exported law
   type checks with that type. Below, each law is about [bool]. The exported
   laws would be about the predefined [int] and about [Stdlib.Int.t]. The
   export rejects the laws, because the types of the parameters differ. *)

module Captured_by_predefined_type = struct
  include struct type int = bool end
  law_? l (x : int) : x = x
  type int = string
end
[%%expect{|
Line 3, characters 2-27:
3 |   law_? l (x : int) : x = x
      ^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The law "l" cannot be exported for testing.
       It would be exported as the law:
         law_? l (x : int) : Stdlib.(=) x x
       The exported law type checks as:
         law_? l (x : int) : x = x
       The exported law is not equivalent to the original law:
         The parameter "x" has type "int/1" but it is expected to have type "int/2"
         Type "int" is abstract because no corresponding cmi file was found
         in path.
         File "_none_", line 1:
           Definition of type "int/1"
|}]

module Captured_by_stdlib_module = struct
  include struct module Int = struct type t = bool end end
  law_? l (x : Int.t) : x = x
  module Int = struct type t = string end
end
[%%expect{|
Line 3, characters 2-29:
3 |   law_? l (x : Int.t) : x = x
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The law "l" cannot be exported for testing.
       It would be exported as the law:
         law_? l (x : Int.t) : Stdlib.(=) x x
       The exported law type checks as:
         law_? l (x : Int.t) : x = x
       The exported law is not equivalent to the original law:
         The parameter "x" has type "Int.t" = "int" but it is expected to have type
           "Int.t"
         Type "Int.t" is abstract because no corresponding cmi file was found
         in path.
|}]

(* A shadowed kind abbreviation does not change the law, because the export
   expands kind abbreviations. *)

module Shadowed_kind = struct
  include struct kind_ k = immediate end
  law_? l (x : ('a : k)) : x = x
  include struct kind_ k = value end
end
[%%expect{|
law Shadowed_kind.l:
  type variables: ('a : immediate)
  parameters: (x : ('a : immediate))
  conclusion: Stdlib.(=) x x
module Shadowed_kind :
  sig law_? l (x : ('a : immediate)) : x = x kind_ k = value end
|}]

(**********************************************)
(* Shadowing that does not change the meaning *)

(* The export accepts a law that uses the later [f]. *)

module Shadowed_before_law = struct
  let f = 3
  let f = 4
  law_? l : f = 4
end
[%%expect{|
law Shadowed_before_law.l:
  conclusion: Stdlib.(=) Shadowed_before_law.f 4
module Shadowed_before_law : sig val f : int law_? l : f = (4) end
|}]

module Shadowed_by_include_of_law = struct
  let f = 3
  include struct
    let f = 4
    law_? l : f = 4
  end
end
[%%expect{|
law Shadowed_by_include_of_law.l:
  conclusion: Stdlib.(=) Shadowed_by_include_of_law.f 4
module Shadowed_by_include_of_law : sig val f : int law_? l : f = (4) end
|}]

(* The export accepts a law if the shadowed value is not a value of the law. *)

module Unrelated_value = struct
  let f = 4
  let g = 3
  law_? l : f = 4
  let g = 4
end
[%%expect{|
law Unrelated_value.l:
  conclusion: Stdlib.(=) Unrelated_value.f 4
module Unrelated_value : sig val f : int law_? l : f = (4) val g : int end
|}]

(* A submodule can define a value with the name of a value of the law. The law
   keeps the path to the value that it uses. The law is in a local module,
   because the toplevel does not accept a law of a submodule about a value of
   the enclosing module (see [paths.ml]). *)

module Outer = struct
  let f = 4
  module Inner = struct
    let () = let module Local = struct law_? l : f = 4 end in ()
    let f = 3
  end
end
[%%expect{|
law Outer.Inner.l:
  conclusion: Stdlib.(=) Outer.f 4
module Outer : sig val f : int module Inner : sig val f : int end end
|}]

(* An [open] of a module changes which value a later law uses. Each law is
   exported with the path to its value. *)

module Opened = struct
  let f = 4
  law_? before : f = 4
  module N = struct let f = 3 end
  open N
  law_? after : f = 4
end
[%%expect{|
law Opened.before:
  conclusion: Stdlib.(=) Opened.f 4
law Opened.after:
  conclusion: Stdlib.(=) Opened.N.f 4
module Opened :
  sig
    val f : int
    law_? before : f = (4)
    module N : sig val f : int end
    law_? after : N.f = (4)
  end
|}]

(* A parameter of a law can have the name of a value. *)

module Parameter = struct
  let f = 3
  let g (x : int) = x
  law_? l (f : int) : g f = f
end
[%%expect{|
law Parameter.l:
  parameters: (f : int)
  conclusion: Stdlib.(=) (Parameter.g f) f
module Parameter :
  sig val f : int val g : int -> int law_? l (f : int) : (g f) = f end
|}]

(* A law can shadow a law that uses no shadowed item. Both laws are exported,
   under the same name. *)

module Laws_only = struct
  include struct law_? l : 3 = 4 end
  include struct law_? l : 4 = 4 end
end
[%%expect{|
law Laws_only.l:
  conclusion: Stdlib.(=) 3 4
law Laws_only.l:
  conclusion: Stdlib.(=) 4 4
module Laws_only : sig law_? l : (4) = (4) end
|}]

(* The laws of an included module are laws of that module. Below, the
   including module shadows [f] and then the law. This is accepted, and the
   including module has no law about [f]. *)

module Three_with_law = struct
  let f = 3
  law_? l : f = 4
end
module Law_only = struct law_? l : 4 = 4 end
module Included_modules = struct
  include Three_with_law
  let f = 4
  include Law_only
end
[%%expect{|
law Three_with_law.l:
  conclusion: Stdlib.(=) Three_with_law.f 4
module Three_with_law : sig val f : int law_? l : f = (4) end
law Law_only.l:
  conclusion: Stdlib.(=) 4 4
module Law_only : sig law_? l : (4) = (4) end
module Included_modules : sig val f : int law_? l : (4) = (4) end
|}]

(* The export prints the path of each operator. A law keeps the operator that
   it uses if the module defines the operator, before or after the law. *)

module Operator_after_law = struct
  let f = 4
  law_? l : f = 4
  let ( = ) (_ : int) (_ : int) = false
end
[%%expect{|
law Operator_after_law.l:
  conclusion: Stdlib.(=) Operator_after_law.f 4
module Operator_after_law :
  sig val f : int law_? l : f = (4) val ( = ) : int -> int -> bool end
|}]

module Operator_before_law = struct
  let ( = ) (_ : int) (_ : int) = true
  let f = 3
  law_? l : f = 4
end
[%%expect{|
law Operator_before_law.l:
  conclusion: Operator_before_law.(=) Operator_before_law.f 4
module Operator_before_law :
  sig val ( = ) : int -> int -> bool val f : int law_? l : f = (4) end
|}]

(* A submodule with the name [Stdlib] does not capture the printed paths,
   because its own path is through the module. *)

module Local_stdlib = struct
  module Stdlib = struct let ( = ) (_ : int) (_ : int) = true end
  let f = 3
  law_? unqualified : f = 4
  law_? qualified : Stdlib.( = ) f 4
end
[%%expect{|
law Local_stdlib.unqualified:
  conclusion: Stdlib.(=) Local_stdlib.f 4
law Local_stdlib.qualified:
  conclusion: Local_stdlib.Stdlib.(=) Local_stdlib.f 4
module Local_stdlib :
  sig
    module Stdlib : sig val ( = ) : int -> int -> bool end
    val f : int
    law_? unqualified : f = (4)
    law_? qualified : Stdlib.( = ) f (4)
  end
|}]

(**************************************)
(* Module types of functor parameters *)

(* The scope of a law also states the module type of each functor parameter. A
   module type that has no path from the outside is printed by its name. On the
   outside, this name can mean a more specific module type, and the functor
   accepts an argument of that module type too. A test would then cover fewer
   arguments than the law that is written. The export rejects the law, because
   the two module types are not equivalent.

   Below, the first [T] leaves [t] abstract, the law states that all values of
   [X.t] are equal, and the other [T] has [t = unit]. The law is false where it
   is written, and it would be true for the other [T]. *)

(* The name can mean an item of the instance of an enclosing functor, because
   the default name of an instance is [I]. *)

module Captured_by_instance = struct
  include struct
    module I = struct module type T = sig type t end end
  end
  module G (Y : sig end) = struct
    module type T = sig type t = unit end
    module F (X : I.T) = struct
      law_? all_equal (a : X.t) (b : X.t) : a = b
    end
  end
  module I = struct end
end
[%%expect{|
Line 8, characters 6-49:
8 |       law_? all_equal (a : X.t) (b : X.t) : a = b
          ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The law "all_equal" cannot be exported for testing.
       It would be exported as the law:
         module _(Y:sig  end) =
           struct
             module I = (Captured_by_instance.G)(Y)
             module _(X:I.T) =
               struct
                 module I1 = (I.F)(X)
                 law_? all_equal (a : X.t) (b : X.t) : Stdlib.(=) a b
               end
           end
       The module type of the functor parameter "X"
       is not equivalent to the original module type:
         Modules do not match: I/1.T is not included in I/2.T
|}]

(* The same holds if an [open struct] hides the first [T]. *)

module Captured_by_instance_after_open = struct
  open struct
    module I = struct module type T = sig type t end end
  end
  module G (Y : sig end) = struct
    module type T = sig type t = unit end
    module F (X : I.T) = struct
      law_? all_equal (a : X.t) (b : X.t) : a = b
    end
  end
end
[%%expect{|
Line 8, characters 6-49:
8 |       law_? all_equal (a : X.t) (b : X.t) : a = b
          ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The law "all_equal" cannot be exported for testing.
       It would be exported as the law:
         module _(Y:sig  end) =
           struct
             module I = (Captured_by_instance_after_open.G)(Y)
             module _(X:I.T) =
               struct
                 module I1 = (I.F)(X)
                 law_? all_equal (a : X.t) (b : X.t) : Stdlib.(=) a b
               end
           end
       The module type of the functor parameter "X"
       is not equivalent to the original module type:
         Modules do not match: I/1.T is not included in I/2.T
|}]

(* The name can mean a module type of the standard library. Here, the other
   module type restricts [t] to immediate types. *)

module Captured_by_stdlib_module = struct
  include struct
    module Sys = struct
      module Immediate64 = struct module type Immediate = sig type t end end
    end
  end
  module F (X : Sys.Immediate64.Immediate) = struct
    law_? l (a : X.t) : same a a
  end
  module Sys = struct end
end
[%%expect{|
Line 8, characters 4-32:
8 |     law_? l (a : X.t) : same a a
        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The law "l" cannot be exported for testing.
       It would be exported as the law:
         module _(X:Sys.Immediate64.Immediate) =
           struct
             module I = (Captured_by_stdlib_module.F)(X)
             law_? l (a : X.t) : same a a
           end
       The module type of the functor parameter "X"
       is not equivalent to the original module type:
         Modules do not match:
           Sys.Immediate64.Immediate
         is not included in
           Sys.Immediate64.Immediate
|}]

(* The export accepts the law if the first [T] has a path from the outside. *)

module Not_captured = struct
  module First = struct module type T = sig type t end end
  module G (Y : sig end) = struct
    module type T = sig type t = unit end
    module F (X : First.T) = struct
      law_? all_equal (a : X.t) (b : X.t) : a = b
    end
  end
end
[%%expect{|
law Not_captured.G.F.all_equal:
  scope: functor Not_captured.G (Y : sig  end) as I
  scope: functor I.F (X : Not_captured.First.T) as I1
  parameters: (a : X.t) (b : X.t)
  conclusion: Stdlib.(=) a b
module Not_captured :
  sig
    module First : sig module type T = sig type t end end
    module G :
      functor (Y : sig end) ->
        sig
          module type T = sig type t = unit end
          module F :
            functor (X : First.T) ->
              sig law_? all_equal (a : X.t) (b : X.t) : a = b end
        end
  end
|}]

(***************************)
(* Names of functor scopes *)

(* The scope of a law names the parameters and the instance of each functor
   around the law. These names must not capture a path of the law. *)

(* A module of the body can have the name of a parameter. *)

module Parameter_shadowed (X : sig val f : int end) = struct
  law_? before : X.f = 4
  module X = struct let f = 4 end
  law_? after : X.f = 4
end
[%%expect{|
law Parameter_shadowed.before:
  scope: functor Parameter_shadowed (X : sig val f : int end) as I
  conclusion: Stdlib.(=) X.f 4
law Parameter_shadowed.after:
  scope: functor Parameter_shadowed (X : sig val f : int end) as I
  conclusion: Stdlib.(=) I.X.f 4
module Parameter_shadowed :
  functor (X : sig val f : int end) ->
    sig
      law_? before : X.f = (4)
      module X : sig val f : int end
      law_? after : X.f = (4)
    end
|}]

(* Two parameters can have the same name, in one functor or in nested
   functors. The law uses the later parameter. *)

module Same_parameters (X : sig val f : int end) (X : sig val f : int end) =
struct
  law_? l : X.f = 4
end
[%%expect{|
law Same_parameters.l:
  scope: functor Same_parameters (X : sig val f : int end)
    (X1 : sig val f : int end) as I
  conclusion: Stdlib.(=) X1.f 4
module Same_parameters :
  functor (X : sig val f : int end) (X : sig val f : int end) ->
    sig law_? l : X.f = (4) end
|}]

module Nested_functors (X : sig val f : int end) = struct
  module Inner (X : sig val f : int end) = struct
    law_? l : X.f = 4
  end
end
[%%expect{|
law Nested_functors.Inner.l:
  scope: functor Nested_functors (X : sig val f : int end) as I
  scope: functor I.Inner (X1 : sig val f : int end) as I1
  conclusion: Stdlib.(=) X1.f 4
module Nested_functors :
  functor (X : sig val f : int end) ->
    sig
      module Inner :
        functor (X : sig val f : int end) -> sig law_? l : X.f = (4) end
    end
|}]

(* A parameter can have the name of a module that a test can refer to. *)

module Parameter_named_stdlib (Stdlib : sig val f : int end) = struct
  law_? l : Stdlib.f = 4
end
[%%expect{|
law Parameter_named_stdlib.l:
  scope: functor Parameter_named_stdlib (Stdlib1 : sig val f : int end) as I
  conclusion: Stdlib.(=) Stdlib1.f 4
module Parameter_named_stdlib :
  functor (Stdlib : sig val f : int end) -> sig law_? l : Stdlib.f = (4) end
|}]

(* The default name of an instance is [I]. A law can use another module of
   this name, outside or inside of the functor. *)

module I = struct let f = 3 end
module Uses_outer_i (X : sig end) = struct
  law_? l : I.f = 4
end
module Uses_inner_i (X : sig end) = struct
  module I = struct let f = 4 end
  law_? l : I.f = 4
end
[%%expect{|
module I : sig val f : int end
law Uses_outer_i.l:
  scope: functor Uses_outer_i (X : sig  end) as I1
  conclusion: Stdlib.(=) I.f 4
module Uses_outer_i : functor (X : sig end) -> sig law_? l : I.f = (4) end
law Uses_inner_i.l:
  scope: functor Uses_inner_i (X : sig  end) as I1
  conclusion: Stdlib.(=) I1.I.f 4
module Uses_inner_i :
  functor (X : sig end) ->
    sig module I : sig val f : int end law_? l : I.f = (4) end
|}]
