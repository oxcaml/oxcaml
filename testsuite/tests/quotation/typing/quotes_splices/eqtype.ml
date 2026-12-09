(* TEST
 flags = "-extension runtime_metaprogramming";
 oxpect;
*)

#syntax quotations on

(** Type equality with [eqtype] **)

module M : sig
  type 'a t = <[$('a) -> $('a)]> expr
end = struct
  type 'a t = <[$('a) -> $('a)]> expr
end
[%%expect.type {|
module M : sig type 'a t = <[$('a) -> $('a)]> expr end
|}]

module M : sig
  type t = <[int]> expr
end = struct
  type t = <[int]> expr
end
[%%expect.type {|
module M : sig type t = <[int]> expr end
|}]

module M : sig
  type t = <[int]> expr
end = struct
  type t = <[string]> expr
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = <[string]> expr end
       is not included in
         sig type t = <[int]> expr end
       Type declarations do not match:
         type t = <[string]> expr
       is not included in
         type t = <[int]> expr
       The type <[string]> expr is not equal to the type <[int]> expr
       Type string is not equal to type int
       File "<phrase_2>", line 1, characters 2-23: Expected declaration
       File "<phrase_2>", line 3, characters 2-26: Actual declaration
|}]
[%%expect.type {|
|}]

module M : sig
  type t = <[<[int]> expr -> <[int]> expr]> expr
end = struct
  type t = <[<[int]> expr -> <[int]> expr]> expr
end
[%%expect.type {|
module M : sig type t = <[<[int]> expr -> <[int]> expr]> expr end
|}]
