(* TEST
 oxpect;
*)

type t = Set.Make(String).t
[%%expect.type {|
type t = Set.Make(String).t
|}]


(* Check the error messages of an ill-typed applicatived functor type. *)
module M = struct type t let equal = (=) end
[%%expect.type {|
module M : sig type t val equal : 'a -> 'a -> bool end
|}]

type t = Set.Make(M).t
[%%expect.error {|
File "_", line 1, characters 9-20:
Error: Modules do not match:
       sig type t = M.t val equal : 'a -> 'a -> bool end
     is not included in Set.OrderedType
     The value compare is required but not provided
     File "set.mli", line 60, characters 4-31: Expected declaration
|}]
[%%expect.type {|
|}]


(* We would report the wrong error here if we didn't strengthen the
   type of the argument (type t wouldn't match). *)
module F(X : sig type t = M.t val equal : unit end)
  = struct type t end
[%%expect.type {|
module F :
  functor (X : sig type t = M.t val equal : unit end) -> sig type t end
|}]

type t = F(M).t
[%%expect.error {|
File "_", line 1, characters 9-13:
Error: Modules do not match:
       sig type t = M.t val equal : 'a -> 'a -> bool end
     is not included in sig type t = M.t val equal : unit end
     Values do not match:
       val equal : 'a -> 'a -> bool
     is not included in
       val equal : unit
     The type 'a -> 'a -> bool is not compatible with the type unit
     File "<phrase_3>", line 1, characters 30-46: Expected declaration
     File "<phrase_1>", line 1, characters 29-34: Actual declaration
|}]
[%%expect.type {|
|}]


(* MPR#7611 *)
module Generative() = struct type t end
[%%expect.type {|
module Generative : functor () -> sig type t end
|}]

type t = Generative(M).t
[%%expect.error {|
File "_", line 1, characters 9-19:
Error: The functor Generative is generative, it cannot be applied in type
       expressions
|}]
[%%expect.type {|
|}]



module F(X : sig module type S module F : S end) = struct
  type t = X.F(Parsing).t
end
[%%expect.error {|
File "_", line 1, characters 11-14:
Error: The module X.F is of abstract type S, it cannot be applied
|}]
[%%expect.type {|
|}]
