(* TEST
   flags = "-extension layouts_alpha";
   flags += " -w -53";
   oxpect;
*)

(* From testsuite/tests/atomic-locs/record_fields.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(* Atomic fields must be mutable. *)
module Error1 = struct
  type t = { x : int [@atomic] }
end
[%%expect.error {|
File "_", line 1, characters 13-30:
Error: The label x must be mutable to be declared atomic.
|}]
;;

(* [%atomic.loc _] payload must be a record field access *)
module Error2 = struct
  type t = { mutable x : int [@atomic] }
  let f t = [%atomic.loc t]
end
[%%expect.error {|
File "_", line 2, characters 12-27:
Error: Invalid [%atomic.loc] payload, a record field access is expected.
|}]
;;

(* [%atomic.loc _] only works on atomic fields *)
module Error3 = struct
  type t = { x : int }
  let f t = [%atomic.loc t.x]
end
[%%expect.error {|
File "_", line 2, characters 12-29:
Error: The record field x is not atomic
|}]
;;

(* Check module interface checking: it is not allowed to remove or add
   atomic attributes. *)
module Wrong1 = (struct
  type t = { mutable x : int }
end : sig
  (* adding an 'atomic' attribute missing in the implementation: invalid. *)
  type t = { mutable x : int [@atomic] }
end)
[%%expect.error {|
File "_", lines 1-2, characters 17-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = { mutable x : int; } end
       is not included in
         sig type t = { mutable x : int [@atomic]; } end
       Type declarations do not match:
         type t = { mutable x : int; }
       is not included in
         type t = { mutable x : int [@atomic]; }
       Fields do not match:
         mutable x : int;
       is not the same as:
         mutable x : int [@atomic];
       The second is atomic and the first is not.
       File "<phrase_3>", line 4, characters 2-40: Expected declaration
       File "<phrase_3>", line 1, characters 2-30: Actual declaration
|}]
;;

module Wrong2 = (struct
  type t = { mutable x : int [@atomic] }
end : sig
  (* removing an 'atomic' attribute present in the implementation: invalid. *)
  type t = { mutable x : int }
end)
[%%expect.error {|
File "_", lines 1-2, characters 17-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = { mutable x : int [@atomic]; } end
       is not included in
         sig type t = { mutable x : int; } end
       Type declarations do not match:
         type t = { mutable x : int [@atomic]; }
       is not included in
         type t = { mutable x : int; }
       Fields do not match:
         mutable x : int [@atomic];
       is not the same as:
         mutable x : int;
       The first is atomic and the second is not.
       File "<phrase_4>", line 4, characters 2-30: Expected declaration
       File "<phrase_4>", line 1, characters 2-40: Actual declaration
|}]
;;

type suppressed_via_mnemonic = { mutable a : float [@atomic] }
[@@warning "-atomic-float-record-boxed"]
[%%expect.type {|
type suppressed_via_mnemonic = { mutable a : float [@atomic]; }
|}]

(* Pattern-matching on atomic record fields is disallowed. *)
module Pattern_matching = struct
  type t = { x : int; mutable y : int [@atomic] }

  let forbidden { x; y } = x + y
end
[%%expect.error {|
File "_", line 3, characters 16-24:
Error: Atomic fields (here y) are forbidden in patterns,
       as it is difficult to reason about when the atomic read
       will happen during pattern matching: the field may be read
       zero, one or several times depending on the patterns around it.
|}]

(* ... except for wildcards, to allow exhaustive record patterns. *)
module Pattern_matching_wildcard = struct
  type t = { x : int; mutable y : int [@atomic] }

  [@@@warning "+missing-record-field-pattern"]
  let warning { x } = x

  let allowed { x; y = _ } = x
  let also_allowed { x; _ } = x
end
[%%expect.warn {|
File "_", line 4, characters 14-19:
Warning 9 [missing-record-field-pattern]: the following labels are not bound
  in this record pattern: y.
  Either bind these labels explicitly or add ; _ to the pattern.
|}]
[%%expect.type {|
module Pattern_matching_wildcard :
  sig
    type t = { x : int; mutable y : int [@atomic]; }
    val warning : t -> int
    val allowed : t -> int
    val also_allowed : t -> int
  end
|}]
[%%expect.lambda {|
Pattern_matching_wildcard =
  (let
    (warning = (function {nlocal = 0} param : int (field_int 0 param))
     allowed = (function {nlocal = 0} param : int (field_int 0 param))
     also_allowed = (function {nlocal = 0} param : int (field_int 0 param)))
    (makeblock 0 warning allowed also_allowed))
|}]

(* We disallow functional updates that perform implicit loads of atomic fields. *)
module Functional_update_error = struct
  type t = { x : int ; mutable y : int [@atomic] }

  (* The update performs an implicit atomic load of y. Not allowed! *)
  let forbidden t = { t with x = 42 }
end
[%%expect.error {|
File "_", line 4, characters 22-23:
Error: Functional updates that implicitly read atomic fields (here y)
       are forbidden. Hint: if you intend to copy the value
       of an atomic field, do so explicitly: { t with y = t.y }
|}]

module Mixed_blocks_rec = struct
  type t = {
    padding : u;
    mutable field : int [@atomic]
  }

  and u = #{
    x : int#;
    y : float#
  }
end
[%%expect.type {|
module Mixed_blocks_rec :
  sig
    type t = { padding : u; mutable field : int [@atomic]; }
    and u = #{ x : int#; y : float#; }
  end
|}]
[%%expect.lambda {|
Mixed_blocks_rec = (makeblock 0)
|}]
