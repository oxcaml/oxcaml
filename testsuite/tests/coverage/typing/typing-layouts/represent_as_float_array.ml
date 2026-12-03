(* TEST
 flags = "-extension layouts_beta";
 flags += " -w -53";
 oxpect;
*)

(* From testsuite/tests/typing-layouts/represent_as_float_array.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

type ('a : float64) t = { i : 'a }
[@@unboxed]
[@@represent_as_float_array]
[%%expect.error {|
File "_", lines 1-2, characters 0-28:
Error: [@@represent_as_float_array] can only be used on records whose fields are all float64.
|}]

type ('a : any) t = { a : 'a }
[@@represent_as_float_array]
[%%expect.error {|
File "_", line 1, characters 0-28:
Error: [@@represent_as_float_array] can only be used on records whose fields are all float64.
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
       File "<phrase_2>", line 1, characters 2-54: Expected declaration
       File "<phrase_2>", line 3, characters 2-25: Actual declaration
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
       File "<phrase_3>", line 1, characters 2-25: Expected declaration
       File "<phrase_3>", line 3, characters 2-54: Actual declaration
|}]
