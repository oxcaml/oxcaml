(* TEST
 oxpect;
*)

(* Not from an existing test: written for the fast path of [Ctype.moregeneral]
   on a variable of the implementation whose kind is not the maximum one,
   which the interface instantiates with a tuple, an object or a package. The
   fast path bounds the kind of each of these by a cheap estimate. *)

module type S = sig end

module M : sig
  val f : int * int
end = struct
  let f : ('a : immutable_data) = Obj.magic 0
end
[%%expect.type {|
module M : sig val f : int * int end
|}]

module N : sig
  val g : < m : int >
  val h : (module S)
end = struct
  let g : ('a : value mod portable) = Obj.magic 0
  let h : ('a : value mod portable) = Obj.magic 0
end
[%%expect.error {|
File "_", lines 3-6, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig
           val g : ('a : value mod portable). 'a
           val h : ('a : value mod portable). 'a
         end
       is not included in
         sig val g : < m : int > val h : (module S) end
       Values do not match:
         val g : ('a : value mod portable). 'a
       is not included in
         val g : < m : int >
       The type ('a : value mod portable) is not compatible with the type
         < m : int >
       The kind of < m : int > is value non_float mod global many
         because it's the type of an object.
       But the kind of < m : int > must be a subkind of value mod portable
         because of the definition of g at file "<phrase_2>", line 4, characters 38-49.
       File "<phrase_2>", line 1, characters 2-21: Expected declaration
       File "<phrase_2>", line 4, characters 6-7: Actual declaration
|}]
