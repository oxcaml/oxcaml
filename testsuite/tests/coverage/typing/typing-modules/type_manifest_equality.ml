(* TEST
 flags = "-extension layouts_alpha";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-modules/type_manifest_equality.ml, an expect test. *)

(* The manifests of included type declarations must be equal
   ([Ctype.equal]). *)

(* Parameters must have the same kinds. *)

module M : sig type 'a t = 'a -> 'a end =
  struct type ('a : any) t = 'a -> 'a end
[%%expect.type {|
module M : sig type 'a t = 'a -> 'a end
|}]


module M : sig type ('a : any) t = 'a -> 'a end =
  struct type 'a t = 'a -> 'a end
[%%expect.error {|
File "_", line 1, characters 2-33:
Error: Signature mismatch:
       Modules do not match:
         sig type 'a t = 'a -> 'a end
       is not included in
         sig type ('a : any) t = 'a -> 'a end
       Type declarations do not match:
         type 'a t = 'a -> 'a
       is not included in
         type ('a : any) t = 'a -> 'a
       The problem is in the kinds of a parameter:
       The layout of 'a is any
         because of the definition of t at file "<phrase_1>", line 1, characters 15-43.
       But the layout of 'a must be a value layout
         because of the definition of t at file "<phrase_1>", line 1, characters 9-29.
       File "<phrase_1>", line 1, characters 15-43: Expected declaration
       File "<phrase_1>", line 1, characters 9-29: Actual declaration
|}]


(* A box isn't the boxed type. *)

type a
[%%expect.type {|
type a
|}]
module M : sig type t = a box end = struct type t = a box end
[%%expect.type {|
module M : sig type t = a box end
|}]
module M : sig type t = a box end = struct type t = a end
[%%expect.error {|
File "_", line 1, characters 36-57:
Error: Signature mismatch:
       Modules do not match:
         sig type t = a end
       is not included in
         sig type t = a box end
       Type declarations do not match:
         type t = a
       is not included in
         type t = a box
       The type a is not equal to the type a box
       File "<phrase_4>", line 1, characters 15-29: Expected declaration
       File "<phrase_4>", line 1, characters 43-53: Actual declaration
|}]


(* Packages must have the same constraints. *)

module type S = sig type t end
[%%expect.type {|
module type S = sig type t end
|}]
module M : sig type t = (module S with type t = int) end =
  struct type t = (module S with type t = string) end
[%%expect.error {|
File "_", line 1, characters 2-53:
Error: Signature mismatch:
       Modules do not match:
         sig type t = (module S with type t = string) end
       is not included in
         sig type t = (module S with type t = int) end
       Type declarations do not match:
         type t = (module S with type t = string)
       is not included in
         type t = (module S with type t = int)
       The type (module S with type t = string) is not equal to the type
         (module S with type t = int)
       Type string is not equal to type int
       File "<phrase_6>", line 1, characters 15-52: Expected declaration
       File "<phrase_6>", line 1, characters 9-49: Actual declaration
|}]


module M : sig type t = (module S with type t = int) end =
  struct type t = (module S) end
[%%expect.error {|
File "_", line 1, characters 2-32:
Error: Signature mismatch:
       Modules do not match:
         sig type t = (module S) end
       is not included in
         sig type t = (module S with type t = int) end
       Type declarations do not match:
         type t = (module S)
       is not included in
         type t = (module S with type t = int)
       The type (module S) is not equal to the type
         (module S with type t = int)
       File "<phrase_7>", line 1, characters 15-52: Expected declaration
       File "<phrase_7>", line 1, characters 9-28: Actual declaration
|}]


(* Private rows. *)

module M : sig type t = private < m : int; .. > end =
  struct type t = < m : int; n : int > end
[%%expect.type {|
module M : sig type t = private < m : int; .. > end
|}]


module M : sig type t = private [< `A | `B ] end = struct type t = [ `A ] end
[%%expect.type {|
module M : sig type t = private [< `A | `B ] end
|}]


(* Constraints on polymorphic variants must be equal: the same tags, the same
   arguments and the same lower bounds. *)

module M : sig type 'a t = 'a constraint 'a = [< `A | `B ] end =
  struct type 'a t = 'a constraint 'a = [< `A ] end
[%%expect.error {|
File "_", line 1, characters 2-51:
Error: Signature mismatch:
       Modules do not match:
         sig type 'a t = 'a constraint 'a = [< `A ] end
       is not included in
         sig type 'a t = 'a constraint 'a = [< `A | `B ] end
       Type declarations do not match:
         type 'a t = 'a constraint 'a = [< `A ]
       is not included in
         type 'a t = 'a constraint 'a = [< `A | `B ]
       Their parameters differ:
       The type [< `A ] is not equal to the type [< `A | `B ]
       The first variant type does not allow tag(s) `B
       File "<phrase_10>", line 1, characters 15-58: Expected declaration
       File "<phrase_10>", line 1, characters 9-47: Actual declaration
|}]


module M : sig type 'a t = 'a constraint 'a = [< `A of int | `B ] end =
  struct type 'a t = 'a constraint 'a = [< `A of string | `B ] end
[%%expect.error {|
File "_", line 1, characters 2-66:
Error: Signature mismatch:
       Modules do not match:
         sig type 'a t = 'a constraint 'a = [< `A of string | `B ] end
       is not included in
         sig type 'a t = 'a constraint 'a = [< `A of int | `B ] end
       Type declarations do not match:
         type 'a t = 'a constraint 'a = [< `A of string | `B ]
       is not included in
         type 'a t = 'a constraint 'a = [< `A of int | `B ]
       Their parameters differ:
       The type [< `A of string | `B ] is not equal to the type
         [< `A of int | `B ]
       Types for tag `A are incompatible
       File "<phrase_11>", line 1, characters 15-65: Expected declaration
       File "<phrase_11>", line 1, characters 9-62: Actual declaration
|}]


module M : sig type 'a t = 'a constraint 'a = [< `A | `B > `A ] end =
  struct type 'a t = 'a constraint 'a = [< `A | `B ] end
[%%expect.error {|
File "_", line 1, characters 2-56:
Error: Signature mismatch:
       Modules do not match:
         sig type 'a t = 'a constraint 'a = [< `A | `B ] end
       is not included in
         sig type 'a t = 'a constraint 'a = [< `A | `B > `A ] end
       Type declarations do not match:
         type 'a t = 'a constraint 'a = [< `A | `B ]
       is not included in
         type 'a t = 'a constraint 'a = [< `A | `B > `A ]
       Their parameters differ:
       The type [< `A | `B ] is not equal to the type [< `A | `B > `A ]
       The tag `A is guaranteed to be present in the second variant type,
       but not in the first
       File "<phrase_12>", line 1, characters 15-63: Expected declaration
       File "<phrase_12>", line 1, characters 9-52: Actual declaration
|}]


module M : sig type 'a t = 'a constraint 'a = [< `A | `B ] end =
  struct type 'a t = 'a constraint 'a = [< `A | `B > `A ] end
[%%expect.error {|
File "_", line 1, characters 2-61:
Error: Signature mismatch:
       Modules do not match:
         sig type 'a t = 'a constraint 'a = [< `A | `B > `A ] end
       is not included in
         sig type 'a t = 'a constraint 'a = [< `A | `B ] end
       Type declarations do not match:
         type 'a t = 'a constraint 'a = [< `A | `B > `A ]
       is not included in
         type 'a t = 'a constraint 'a = [< `A | `B ]
       Their parameters differ:
       The type [< `A | `B > `A ] is not equal to the type [< `A | `B ]
       The tag `A is guaranteed to be present in the first variant type,
       but not in the second
       File "<phrase_13>", line 1, characters 15-58: Expected declaration
       File "<phrase_13>", line 1, characters 9-57: Actual declaration
|}]


module M : sig type 'a t = 'a constraint 'a = [< `A of int & string | `B ] end =
  struct type 'a t = 'a constraint 'a = [< `A of int & int | `B ] end
[%%expect.error {|
File "_", line 1, characters 2-69:
Error: Signature mismatch:
       Modules do not match:
         sig type 'a t = 'a constraint 'a = [< `A of int | `B ] end
       is not included in
         sig type 'a t = 'a constraint 'a = [< `A of int & string | `B ] end
       Type declarations do not match:
         type 'a t = 'a constraint 'a = [< `A of int | `B ]
       is not included in
         type 'a t = 'a constraint 'a = [< `A of int & string | `B ]
       Their parameters differ:
       The type [< `A of int | `B ] is not equal to the type
         [< `A of int & string | `B ]
       Types for tag `A are incompatible
       File "<phrase_14>", line 1, characters 15-74: Expected declaration
       File "<phrase_14>", line 1, characters 9-65: Actual declaration
|}]


module M : sig type 'a t = 'a constraint 'a = [< `A of int | `B ] end =
  struct type 'a t = 'a constraint 'a = [< `A | `B ] end
[%%expect.error {|
File "_", line 1, characters 2-56:
Error: Signature mismatch:
       Modules do not match:
         sig type 'a t = 'a constraint 'a = [< `A | `B ] end
       is not included in
         sig type 'a t = 'a constraint 'a = [< `A of int | `B ] end
       Type declarations do not match:
         type 'a t = 'a constraint 'a = [< `A | `B ]
       is not included in
         type 'a t = 'a constraint 'a = [< `A of int | `B ]
       Their parameters differ:
       The type [< `A | `B ] is not equal to the type [< `A of int | `B ]
       Types for tag `A are incompatible
       File "<phrase_15>", line 1, characters 15-65: Expected declaration
       File "<phrase_15>", line 1, characters 9-52: Actual declaration
|}]


module M : sig type 'a t = 'a constraint 'a = [< `A | `B | `C ] end =
  struct type 'a t = 'a constraint 'a = [< `A | `B ] end
[%%expect.error {|
File "_", line 1, characters 2-56:
Error: Signature mismatch:
       Modules do not match:
         sig type 'a t = 'a constraint 'a = [< `A | `B ] end
       is not included in
         sig type 'a t = 'a constraint 'a = [< `A | `B | `C ] end
       Type declarations do not match:
         type 'a t = 'a constraint 'a = [< `A | `B ]
       is not included in
         type 'a t = 'a constraint 'a = [< `A | `B | `C ]
       Their parameters differ:
       The type [< `A | `B ] is not equal to the type [< `A | `B | `C ]
       The first variant type does not allow tag(s) `C
       File "<phrase_16>", line 1, characters 15-63: Expected declaration
       File "<phrase_16>", line 1, characters 9-52: Actual declaration
|}]


module M : sig type 'a t = 'a constraint 'a = [> `A ] end =
  struct type 'a t = 'a constraint 'a = [> `A | `B ] end
[%%expect.error {|
File "_", line 1, characters 2-56:
Error: Signature mismatch:
       Modules do not match:
         sig type 'a t = 'a constraint 'a = [> `A | `B ] end
       is not included in
         sig type 'a t = 'a constraint 'a = [> `A ] end
       Type declarations do not match:
         type 'a t = 'a constraint 'a = [> `A | `B ]
       is not included in
         type 'a t = 'a constraint 'a = [> `A ]
       Their parameters differ:
       The type [> `A | `B ] is not equal to the type [> `A ]
       The second variant type does not allow tag(s) `B
       File "<phrase_17>", line 1, characters 15-53: Expected declaration
       File "<phrase_17>", line 1, characters 9-52: Actual declaration
|}]


(* Class types must be equal. *)

module M : sig class type ct = object val x : int end end =
  struct class type ct = object val x : string end end
[%%expect.error {|
File "_", line 1, characters 2-54:
Error: Signature mismatch:
       Modules do not match:
         sig class type ct = object val x : string end end
       is not included in
         sig class type ct = object val x : int end end
       Class type declarations do not match:
         class type ct = object val x : string end
       does not match
         class type ct = object val x : int end
       The instance variable x has type string but is expected to have type
         int
|}]


module M : sig class type ct = object method m : int end end =
  struct class type ct = object method m : string end end
[%%expect.error {|
File "_", line 1, characters 2-57:
Error: Signature mismatch:
       Modules do not match:
         sig class type ct = object method m : string end end
       is not included in
         sig class type ct = object method m : int end end
       Class type declarations do not match:
         class type ct = object method m : string end
       does not match
         class type ct = object method m : int end
       The method m has type string but is expected to have type int
       Type string is not equal to type int
|}]


module M : sig class type ['a] ct = object method m : 'a end end =
  struct class type ['a] ct = object method m : int end end
[%%expect.error {|
File "_", line 1, characters 2-59:
Error: Signature mismatch:
       Modules do not match:
         sig class type ['a] ct = object method m : int end end
       is not included in
         sig class type ['a] ct = object method m : 'a end end
       Class type declarations do not match:
         class type ['a] ct = object method m : int end
       does not match
         class type ['a] ct = object method m : 'a end
       The method m has type int but is expected to have type 'a
       Type int is not equal to type 'a
|}]

