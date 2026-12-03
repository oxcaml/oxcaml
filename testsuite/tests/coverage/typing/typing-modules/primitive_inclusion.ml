(* TEST
 flags += " -w -53";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-modules/primitive_inclusion.ml, an expect test. *)

(* An external in a signature is only matched by the same primitive: its
   attributes must agree too. *)
module M : sig external f : int -> int = "a" [@@builtin] end = struct
  external f : int -> int = "a"
end
[%%expect.error {|
File "_", lines 1-2, characters 63-3:
Error: Signature mismatch:
       Modules do not match:
         sig external f : int -> int = "a" end
       is not included in
         sig external f : int -> int = "a" [@@builtin] end
       Values do not match:
         external f : int -> int = "a"
       is not included in
         external f : int -> int = "a" [@@builtin]
       The two primitives differ in whether they are builtins
       File "<phrase_0>", line 1, characters 15-56: Expected declaration
       File "<phrase_0>", line 1, characters 2-31: Actual declaration
|}]


module M : sig external f : int -> int = "a" [@@no_effects] end = struct
  external f : int -> int = "a"
end
[%%expect.error {|
File "_", lines 1-2, characters 66-3:
Error: Signature mismatch:
       Modules do not match:
         sig external f : int -> int = "a" end
       is not included in
         sig external f : int -> int = "a" [@@no_effects] end
       Values do not match:
         external f : int -> int = "a"
       is not included in
         external f : int -> int = "a" [@@no_effects]
       The two primitives have different effect annotations
       File "<phrase_1>", line 1, characters 15-59: Expected declaration
       File "<phrase_1>", line 1, characters 2-31: Actual declaration
|}]


module M : sig external f : int -> int = "a" [@@no_coeffects] end = struct
  external f : int -> int = "a"
end
[%%expect.error {|
File "_", lines 1-2, characters 68-3:
Error: Signature mismatch:
       Modules do not match:
         sig external f : int -> int = "a" end
       is not included in
         sig external f : int -> int = "a" [@@no_coeffects] end
       Values do not match:
         external f : int -> int = "a"
       is not included in
         external f : int -> int = "a" [@@no_coeffects]
       The two primitives have different coeffect annotations
       File "<phrase_2>", line 1, characters 15-61: Expected declaration
       File "<phrase_2>", line 1, characters 2-31: Actual declaration
|}]


module M : sig external f : 'a -> 'a = "%identity" end = struct
  external f : ('a : any). 'a -> 'a = "%identity" [@@layout_poly]
end
[%%expect.error {|
File "_", lines 1-2, characters 57-3:
Error: Signature mismatch:
       Modules do not match:
         sig
           external f : ('a : any). 'a -> 'a = "%identity" [@@layout_poly]
         end
       is not included in
         sig external f : 'a -> 'a = "%identity" end
       Values do not match:
         external f : ('a : any). 'a -> 'a = "%identity" [@@layout_poly]
       is not included in
         external f : 'a -> 'a = "%identity"
       The two primitives have different [@layout_poly] attributes
       File "<phrase_3>", line 1, characters 15-50: Expected declaration
       File "<phrase_3>", line 1, characters 2-65: Actual declaration
|}]


(* The bodies of recursive modules are first checked to be consistent with
   their signatures, in which an external must be matched by an external with
   the same name, but a value can be implemented by an external. *)
(* CR-someday: the errors of this check have no location: they should point
   at the body of the module. *)
(* Moved to primitive_inclusion_names.ml: the error has no location in an item, so oxpect can't record it. *)

(* Moved to primitive_inclusion_not_primitive.ml: the error has no location in an item, so oxpect can't record it. *)

module rec M : sig val f : int -> int end = struct
  external f : int -> int = "%identity"
end
[%%expect.type {|
module rec M : sig val f : int -> int end
|}]

