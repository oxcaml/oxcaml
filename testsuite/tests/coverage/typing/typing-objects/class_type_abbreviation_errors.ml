(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-objects/class_type_abbreviation_errors.ml, an expect test. *)

(* [#c] stands for the open object type of class type [c]: it takes the
   class type's parameters, which must satisfy its constraints. *)

class ['a] c = object end
[%%expect.type {|
class ['a] c : object  end
|}]
class ['a] d = object constraint 'a = int end
[%%expect.type {|
class ['a] d : object constraint 'a = int end
|}]


type t = #c
[%%expect.error {|
File "_", line 1, characters 9-11:
Error: The type constructor c expects 1 argument(s),
       but is here applied to 0 argument(s)
|}]


type t = string #d
[%%expect.error {|
File "_", line 1, characters 9-15:
Error: This type string should be an instance of type int
|}]


(* A record type has an unboxed version, but no class type. *)

module M = struct type r = { a : int; b : int } end
[%%expect.type {|
module M : sig type r = { a : int; b : int; } end
|}]


type t = #M.r
[%%expect.error {|
File "_", line 1, characters 9-13:
Error: M.r isn't a class type. Did you mean the unboxed type M.r#?
|}]

