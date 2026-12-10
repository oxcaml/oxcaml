(* TEST
 oxpect;
*)

(** The aim of this file is to keep track of programs that are "far" from being well-typed *)


(** Arity mismatch between structure and signature *)

module M : sig
  type (_, _) t
  val f : (_, _) t -> unit
end = struct
  type _ t
  let f _ = ()
end

[%%expect.error {|
File "_", lines 3-6, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type _ t val f : 'a -> unit end
       is not included in
         sig type (_, _) t val f : ('a, 'b) t -> unit end
       Type declarations do not match:
         type _ t
       is not included in
         type (_, _) t
       They have different arities.
       File "<phrase_2>", line 1, characters 2-15: Expected declaration
       File "<phrase_2>", line 4, characters 2-10: Actual declaration
|}]
[%%expect.type {|
|}]
