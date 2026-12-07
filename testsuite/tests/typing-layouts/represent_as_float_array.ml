(* TEST
 flags = "-extension layouts_beta";
 oxpect;
*)

(* Bad [@@represent_as_float_array] attribute *)

type t = { f : float }
[@@represent_as_float_array]
[%%expect.error {|
File "_", line 1, characters 0-28:
Error: [@@represent_as_float_array] can only be used on records whose fields are all float64.
|}]
[%%expect.type {|
|}]

type ('a : value) t = { a : 'a }
[@@represent_as_float_array]
[%%expect.error {|
File "_", line 1, characters 0-28:
Error: [@@represent_as_float_array] can only be used on records whose fields are all float64.
|}]
[%%expect.type {|
|}]

type ('a : float64) t = { i : 'a }
[@@unboxed]
[@@represent_as_float_array]
[%%expect.error {|
File "_", lines 1-2, characters 0-28:
Error: [@@represent_as_float_array] can only be used on records whose fields are all float64.
|}]
[%%expect.type {|
|}]

type ('a : any) t = { a : 'a }
[@@represent_as_float_array]
[%%expect.error {|
File "_", line 1, characters 0-28:
Error: [@@represent_as_float_array] can only be used on records whose fields are all float64.
|}]
[%%expect.type {|
|}]

type t [@@represent_as_float_array]
[%%expect.error {|
File "_", line 1, characters 0-35:
Error: [@@represent_as_float_array] can only be used on records whose fields are all float64.
|}]
[%%expect.type {|
|}]

type t = A | B [@@represent_as_float_array]
[%%expect.error {|
File "_", line 1, characters 0-43:
Error: [@@represent_as_float_array] can only be used on records whose fields are all float64.
|}]
[%%expect.type {|
|}]

type t = .. [@@represent_as_float_array]
[%%expect.error {|
File "_", line 1, characters 0-40:
Error: [@@represent_as_float_array] can only be used on records whose fields are all float64.
|}]
[%%expect.type {|
|}]

type t = #{ f : float# } [@@represent_as_float_array]
[%%expect.error {|
File "_", line 1, characters 0-53:
Error: [@@represent_as_float_array] can only be used on records whose fields are all float64.
|}]
[%%expect.type {|
|}]

(* Can abstract a [@@represent_as_float_array] record *)

module M : sig
  type r
end = struct
  type r = { f : float# } [@@represent_as_float_array]
end
[%%expect.type {|
module M : sig type r end
|}]

(* Representation checks *)

module M : sig
  type r = { f : float# } [@@represent_as_float_array]
end = struct
  type r = { f : float# }
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type r = { f : float#; } end
       is not included in
         sig type r = { f : float#; } end
       Type declarations do not match:
         type r = { f : float#; }
       is not included in
         type r = { f : float#; }
       Their internal representations differ:
       the second declaration uses float# representation.
       File "<phrase_9>", line 1, characters 2-54: Expected declaration
       File "<phrase_9>", line 3, characters 2-25: Actual declaration
|}]
[%%expect.type {|
|}]

module M : sig
  type r = { f : float# }
end = struct
  type r = { f : float# } [@@represent_as_float_array]
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type r = { f : float#; } end
       is not included in
         sig type r = { f : float#; } end
       Type declarations do not match:
         type r = { f : float#; }
       is not included in
         type r = { f : float#; }
       Their internal representations differ:
       the first declaration uses float# representation.
       File "<phrase_10>", line 1, characters 2-25: Expected declaration
       File "<phrase_10>", line 3, characters 2-54: Actual declaration
|}]
[%%expect.type {|
|}]

(* Regression test: [type_unboxed_default] must be [false] when
   [@@represent_as_float_array] is used, so that this declaration does not
   trigger the [unboxable-type-in-prim-decl] warning. *)
type r = { f : float# } [@@represent_as_float_array]
external id : r -> r = "%identity"
[%%expect.type {|
external id : r -> r = "%identity"
|}]
