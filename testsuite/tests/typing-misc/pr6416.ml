(* TEST
 flags = "-no-alias-deps -w +40";
 oxpect;
*)
module M = struct
  type t = A
  module M : sig
    val f : t -> unit
  end = struct
    type t = B
    let f B = ()
  end
end;;
[%%expect.error {|
File "_", lines 4-7, characters 8-5:
Error: Signature mismatch:
       Modules do not match:
         sig type t = B val f : t -> unit end
       is not included in
         sig val f : t -> unit end
       Values do not match:
         val f : t/1 -> unit
       is not included in
         val f : t/2 -> unit
       The type t/1 -> unit is not compatible with the type t/2 -> unit
       Type t/1 is not compatible with type t/2
       File "<phrase_0>", line 5, characters 4-14:
         Definition of type t/1
       File "<phrase_0>", line 1, characters 2-12:
         Definition of type t/2
       File "<phrase_0>", line 3, characters 4-21: Expected declaration
       File "<phrase_0>", line 6, characters 8-9: Actual declaration
|}]
[%%expect.type {|
|}]

module N = struct
  type t= A
  module M: sig type u = A of t end =
  struct type t = B type u = A of t end
end;;
[%%expect.error {|
File "_", line 3, characters 2-39:
Error: Signature mismatch:
       Modules do not match:
         sig type t = B type u = A of t end
       is not included in
         sig type u = A of t end
       Type declarations do not match:
         type u = A of t/1
       is not included in
         type u = A of t/2
       Constructors do not match:
         A of t
       is not the same as:
         A of t/2
       The type t/1 is not equal to the type t/2
       File "<phrase_1>", line 3, characters 9-19:
         Definition of type t/1
       File "<phrase_1>", line 1, characters 2-11:
         Definition of type t/2
       File "<phrase_1>", line 2, characters 16-31: Expected declaration
       File "<phrase_1>", line 3, characters 20-35: Actual declaration
|}]
[%%expect.type {|
|}]

module K = struct
  module type s
  module M: sig module A:functor(X:s) -> sig end end =
    struct
      module type s
      module A(X:s) =struct end
    end
end;;

[%%expect.error {|
File "_", lines 3-6, characters 4-7:
Error: Signature mismatch:
       Modules do not match:
         sig module type s module A : functor (X : s) -> sig end end
       is not included in
         sig module A : functor (X : s) -> sig end end
       In module A:
       Modules do not match:
         (X : s/1) -> ...
       is not included in
         (X : s/2) -> ...
       Module types do not match: s/1 does not include s/2
File "<phrase_2>", line 4, characters 6-19:
  Definition of module type s/1
File "<phrase_2>", line 1, characters 2-15:
  Definition of module type s/2
|}]
[%%expect.type {|
|}]

module L = struct
  module T = struct type t end
  module M: sig type t = A of T.t end =
    struct
      module T = struct type t end
      type t = A of T.t
    end
end;;
      [%%expect.error {|
File "_", lines 3-6, characters 4-7:
Error: Signature mismatch:
       Modules do not match:
         sig module T : sig type t end type t = A of T.t end
       is not included in
         sig type t = A of T.t end
       Type declarations do not match:
         type t = A of T/1.t
       is not included in
         type t = A of T/2.t
       Constructors do not match:
         A of T.t
       is not the same as:
         A of T/2.t
       The type T/1.t is not equal to the type T/2.t
       File "<phrase_3>", line 4, characters 6-34:
         Definition of module T/1
       File "<phrase_3>", line 1, characters 2-30:
         Definition of module T/2
       File "<phrase_3>", line 2, characters 16-33: Expected declaration
       File "<phrase_3>", line 5, characters 6-23: Actual declaration
|}]
[%%expect.type {|
|}]

module O = struct
  module type s
  type t = A
  module M: sig val f: (module s) -> t -> t end =
  struct module type s type t = B let f (module X:s) A = B end
end;;

[%%expect.error {|
File "_", line 4, characters 2-62:
Error: Signature mismatch:
       Modules do not match:
         sig module type s type t = B val f : (module s) -> t/2 -> t/1 end
       is not included in
         sig val f : (module s) -> t -> t end
       Values do not match:
         val f : (module s/1) -> t/2 -> t/1
       is not included in
         val f : (module s/2) -> t/2 -> t/2
       The type (module s/1) -> t/2 -> t/1 is not compatible with the type
         (module s/2) -> t/2 -> t/2
       Modules do not match: s/1 is not included in s/2
       File "<phrase_4>", line 4, characters 23-33:
         Definition of type t/1
       File "<phrase_4>", line 2, characters 2-12:
         Definition of type t/2
       File "<phrase_4>", line 4, characters 9-22:
         Definition of module type s/1
       File "<phrase_4>", line 1, characters 2-15:
         Definition of module type s/2
       File "<phrase_4>", line 3, characters 16-43: Expected declaration
       File "<phrase_4>", line 4, characters 38-39: Actual declaration
|}]
[%%expect.type {|
|}]

module P = struct
  module type a
  type a = A
   module M : sig val f: a -> (module a) -> a  end
   = struct type a = B let f A _  = B end
end;;

[%%expect.error {|
File "_", line 4, characters 5-41:
Error: Signature mismatch:
       Modules do not match:
         sig type a = B val f : a/2 -> 'a -> a/1 end
       is not included in
         sig val f : a -> (module a) -> a end
       Values do not match:
         val f : a/2 -> 'a -> a/1
       is not included in
         val f : a/2 -> (module a) -> a/2
       The type a/2 -> (module a) -> a/1 is not compatible with the type
         a/2 -> (module a) -> a/2
       Type a/1 is not compatible with type a/2
       File "<phrase_5>", line 4, characters 12-22:
         Definition of type a/1
       File "<phrase_5>", line 2, characters 2-12:
         Definition of type a/2
       File "<phrase_5>", line 3, characters 18-45: Expected declaration
       File "<phrase_5>", line 4, characters 27-28: Actual declaration
|}]
[%%expect.type {|
|}]

module Q = struct
  class a = object method m = () end
  module M: sig class b: a end =
  struct
    class a = object method c = let module X = struct type t end in () end
    class b = a
  end
end;;


[%%expect.error {|
File "_", lines 3-6, characters 2-5:
Error: Signature mismatch:
       Modules do not match:
         sig class a : object method c : unit end class b : a end
       is not included in
         sig class b : a end
       Class declarations do not match:
         class b : a
       does not match
         class b : a/2
       The public method c cannot be hidden
       The first class type has no method m
File "<phrase_6>", line 4, characters 4-74:
  Definition of class type a/1
File "<phrase_6>", line 1, characters 2-36:
  Definition of class type a/2
|}]
[%%expect.type {|
|}]

module R = struct
  class type a = object method m: unit end
  module M: sig class type b= a end =
  struct
    class type a = object end
    class type b = a
  end
end;;

[%%expect.error {|
File "_", lines 3-6, characters 2-5:
Error: Signature mismatch:
       Modules do not match:
         sig class type a = object  end class type b = a end
       is not included in
         sig class type b = a end
       Class type declarations do not match:
         class type b = a/1
       does not match
         class type b = a/2
       The first class type has no method m
File "<phrase_7>", line 4, characters 4-29:
  Definition of class type a/1
File "<phrase_7>", line 1, characters 2-42:
  Definition of class type a/2
|}]
[%%expect.type {|
|}]

module S = struct
  class a= object end
  class b = a
end;;

[%%expect.type {|
module S : sig class a : object  end class b : a end
|}]

module X: sig
  type t
  class type a = object method m:t end
  module K: sig
    type t
    class type c = object method m: t end
  end
end = struct
  type t
  class type a = object method m:t end
  module K = struct
    type t
    class type c = object inherit a end
  end
end;;

[%%expect.error {|
File "_", lines 7-14, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig
           type t
           class type a = object method m : t end
           module K : sig type t class type c = object method m : t/2 end end
         end
       is not included in
         sig
           type t
           class type a = object method m : t end
           module K : sig type t class type c = object method m : t end end
         end
       In module K:
       Modules do not match:
         sig type t = K.t class type c = object method m : t/2 end end
       is not included in
         sig type t class type c = object method m : t end end
       In module K:
       Class type declarations do not match:
         class type c = object method m : t/2 end
       does not match
         class type c = object method m : t/1 end
       The method m has type t/2 but is expected to have type t/1
       Type t/2 is not equal to type t/1 = K.t
       File "<phrase_9>", line 11, characters 4-10:
         Definition of type t/1
       File "<phrase_9>", line 8, characters 2-8:
         Definition of type t/2
|}]
[%%expect.type {|
|}]
;;

module rec M: sig type t type a = M.t end  =
struct type t module M = struct type t end type a = M.t end;;

[%%expect.error {|
File "_", line 1, characters 0-59:
Error: Signature mismatch:
       Modules do not match:
         sig type t = M.t module M : sig type t = M.M.t end type a = M.t end
       is not included in
         sig type t type a = M.t end
       Type declarations do not match:
         type a = M/1.t
       is not included in
         type a = M/2.t
       The type M/1.t = M/2.M.t is not equal to the type M/2.t
       File "<phrase_10>", line 1, characters 14-42:
         Definition of module M/1
       File "_none_", line 1:
         Definition of module M/2
       File "<phrase_10>", line 1, characters 25-37: Expected declaration
       File "<phrase_10>", line 1, characters 43-55: Actual declaration
|}]
[%%expect.type {|
|}]


(** Multiple redefinition of t *)
type t = A;;
type t = B;;
type t = C;;
type t = D;;
module M: sig val f: t -> t -> t -> t end = struct
  let f A B C = D
end;;
[%%expect.error {|
File "_", lines 1-2, characters 44-3:
Error: Signature mismatch:
       Modules do not match:
         sig val f : t/2 -> t/3 -> t/4 -> t/1 end
       is not included in
         sig val f : t -> t -> t -> t end
       Values do not match:
         val f : t/2 -> t/3 -> t/4 -> t/1
       is not included in
         val f : t/1 -> t/1 -> t/1 -> t/1
       The type t/2 -> t/3 -> t/4 -> t/1 is not compatible with the type
         t/1 -> t/1 -> t/1 -> t/1
       Type t/2 is not compatible with type t/1
       File "<phrase_14>", line 1, characters 0-10:
         Definition of type t/1
       File "<phrase_11>", line 1, characters 0-10:
         Definition of type t/2
       File "<phrase_12>", line 1, characters 0-10:
         Definition of type t/3
       File "<phrase_13>", line 1, characters 0-10:
         Definition of type t/4
       File "<phrase_15>", line 1, characters 14-37: Expected declaration
       File "<phrase_15>", line 1, characters 6-7: Actual declaration
|}]
[%%expect.type {|
|}]

(** Check interaction with no-alias-deps *)
module Foo = struct
  type info = { doc : unit }
  type t = { info : info }
end
let add_extra_info arg = arg.Foo.info.doc
[%%expect.warn {|
File "_", line 1, characters 38-41:
Warning 40 [name-out-of-scope]: doc was selected from type Foo.info.
  It is not visible in the current scope, and will not be selected
  if the type becomes unknown.
|}]
[%%expect.type {|
val add_extra_info : Foo.t -> unit
|}]

(** Check type-directed disambiguation *)
module Bar = struct
  type info = { doc : unit }
end;;
module Foo = struct
  type t = { info : Bar.info }
end;;
module Bar = struct end;;
let add_extra_info arg = arg.Foo.info.doc
[%%expect.warn {|
File "_", line 1, characters 38-41:
Warning 40 [name-out-of-scope]: doc was selected from type Bar/2.info.
  It is not visible in the current scope, and will not be selected
  if the type becomes unknown.
|}]
[%%expect.type {|
val add_extra_info : Foo.t -> unit
|}]
