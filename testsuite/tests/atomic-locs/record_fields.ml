(* TEST
   flags = "-dlambda -dno-locations -dno-unique-ids -extension layouts_alpha";
   oxpect;
*)
[@@@oxpect.stop_after "lambda"]

module Atomic = struct
  module Loc = struct
    type ('a : value_or_null) t = 'a atomic_loc

    external compare_and_set
      : ('a : value_or_null mod portable).
         'a atomic_loc @ contended local
      -> 'a
      -> 'a
      -> bool @@ portable
      = "%atomic_cas_loc"
  end
end
[%%expect.type {|
|}]

(* Basic usage: redefine atomics. *)

module Basic = struct
  type 'a atomic = { mutable filler: unit; mutable x : 'a [@atomic] }

  let get (type a) (r : a atomic) : a = r.x

  let get_imm (r : int atomic) : int = r.x

  let set (type a) (r : a atomic) (v : a) : unit = r.x <- v

  let set_imm (r : int atomic) (v : int) : unit = r.x <- v

  let cas (type a : value mod portable) (r : a atomic) oldv newv =
    Atomic.Loc.compare_and_set [%atomic.loc r.x] oldv newv

  let[@inline never] get_loc (type a) (r : a atomic) : a Atomic.Loc.t =
    [%atomic.loc r.x]

  let slow_cas (type a : value mod portable) (r : a atomic) oldv newv =
    Atomic.Loc.compare_and_set (get_loc r) oldv newv
end
[%%expect.type {|
|}];;


(* Atomic fields must be mutable. *)
module Error1 = struct
  type t = { x : int [@atomic] }
end
[%%expect.error {|
Line 2, characters 13-30:
2 |   type t = { x : int [@atomic] }
                 ^^^^^^^^^^^^^^^^^
Error: The label "x" must be mutable to be declared atomic.
|}]
[%%expect.type {|
|}];;


(* [%atomic.loc _] payload must be a record field access *)
module Error2 = struct
  type t = { mutable x : int [@atomic] }
  let f t = [%atomic.loc t]
end
[%%expect.error {|
Line 3, characters 12-27:
3 |   let f t = [%atomic.loc t]
                ^^^^^^^^^^^^^^^
Error: Invalid "[%atomic.loc]" payload, a record field access is expected.
|}]
[%%expect.type {|
|}];;


(* [%atomic.loc _] only works on atomic fields *)
module Error3 = struct
  type t = { x : int }
  let f t = [%atomic.loc t.x]
end
[%%expect.error {|
Line 3, characters 12-29:
3 |   let f t = [%atomic.loc t.x]
                ^^^^^^^^^^^^^^^^^
Error: The record field "x" is not atomic
|}]
[%%expect.type {|
|}];;

(* Check module interface checking: it is not allowed to remove or add
   atomic attributes. *)

module Wrong1 = (struct
  type t = { mutable x : int }
end : sig
  (* adding an 'atomic' attribute missing in the implementation: invalid. *)
  type t = { mutable x : int [@atomic] }
end)
[%%expect.error {|
Lines 1-3, characters 17-3:
1 | .................struct
2 |   type t = { mutable x : int }
3 | end......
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
         "mutable x : int;"
       is not the same as:
         "mutable x : int [@atomic];"
       The second is atomic and the first is not.
|}]
[%%expect.type {|
|}];;

module Wrong2 = (struct
  type t = { mutable x : int [@atomic] }
end : sig
  (* removing an 'atomic' attribute present in the implementation: invalid. *)
  type t = { mutable x : int }
end)
[%%expect.error {|
Lines 1-3, characters 17-3:
1 | .................struct
2 |   type t = { mutable x : int [@atomic] }
3 | end......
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
         "mutable x : int [@atomic];"
       is not the same as:
         "mutable x : int;"
       The first is atomic and the second is not.
|}]
[%%expect.type {|
|}];;

module Ok = (struct
  type t = { mutable x : int [@atomic] }
end : sig
  type t = { mutable x : int [@atomic] }
end)
[%%expect.type {|
|}];;

(* Projecting an atomic field of a record that contains a field with layout any. *)

type ('a : any) t = { a : 'a; mutable f: int [@atomic]}
[%%expect.type {|
|}];;

let project (t: int t) = t.f
[%%expect.type {|
|}];;

let mixed_project (t: int64_u t) = t.f
[%%expect.type {|
|}];;

let set (t: int t) = t.f <- 42
[%%expect.type {|
|}];;

let mixed_set (t: int64_u t) = t.f <- 42
[%%expect.type {|
|}];;

let loc (t: int t) = [%atomic.loc t.f]
[%%expect.type {|
|}];;

let wrong_loc (t: int64_u t) = [%atomic.loc t.f];
[%%expect.type {|
|}];;

(* Inline records are supported, including in extensions. *)

module Inline_record = struct
  type t = A of { mutable x : int [@atomic] }

  let test : t -> int = fun (A r) -> r.x
end
[%%expect.type {|
|}];;

module Extension_with_inline_record = struct
  type t = ..
  type t += A of { mutable x : int [@atomic] }

  (* one should see in the -dlambda output below that the field offset is not 0
     as one could expect, but 1, due to an extra argument in extensible variants. *)
  let test : t -> int = function
    | A r -> r.x
    | _ -> 0

  let () = assert (test (A { x = 42 }) = 42)
end
[%%expect.type {|
|}]

(* Projecting an atomic field of an inline record that contains a field with layout any. *)

type ('a : any) t = A of { a : 'a; mutable f: int [@atomic]}
[%%expect.type {|
|}];;

let project (t: int t) = match t with A r -> r.f
[%%expect.type {|
|}];;

let mixed_project (t: int64_u t) = match t with A r -> r.f
[%%expect.type {|
|}];;

let set (t: int t) = match t with A r -> r.f <- 42
[%%expect.type {|
|}];;

let mixed_set (t: int64_u t) = match t with A r -> r.f <- 42
[%%expect.type {|
|}];;

let ok_loc (t: int t) = match t with A r -> [%atomic.loc r.f]
[%%expect.type {|
|}];;

let wrong_loc (t: int64_u t) = match t with A r -> [%atomic.loc r.f]
[%%expect.type {|
|}];;

(* Using an atomic field of a record with variable representation *)
type ('a : any) t = { a : 'a; mutable f: int [@atomic]}
[%%expect.error {|
Line 1, characters 0-55:
1 | type ('a : any) t = { a : 'a; mutable f: int [@atomic]}
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Illegal shadowing of included type "t/2" by "t/1".
Line 1, characters 0-60:
1 | type ('a : any) t = A of { a : 'a; mutable f: int [@atomic]}
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Type "t/2" came from this include.
Line 1, characters 4-17:
1 | let mixed_project (t: int64_u t) = match t with A r -> r.f
        ^^^^^^^^^^^^^
  The value "mixed_project" has no valid type if "t/2" is shadowed.
|}]
[%%expect.type {|
|}];;

(* Check that atomic field operations work for record representations which are
   undetermined at the time of typechecking the expression *)

let undetermined_project t = t.f
[%%expect.type {|
|}];;

let undetermined_set t = t.f <- 42
[%%expect.type {|
|}];;

let undetermined_loc t = [%atomic.loc t.f]
[%%expect.type {|
|}];;

(* The representation still depends on an unconstrained sort variable when
   typechecking the [%atomic.loc], but later becomes [Record_boxed]. *)
let later_boxed_loc t =
  let l = [%atomic.loc t.f] in
  let (_ : int t) = t in
  l
[%%expect.type {|
|}];;

(* The representation still depends on an unconstrained sort variable when
   typechecking the [%atomic.loc], but later becomes [Record_mixed], which is
   disallowed. *)
let later_mixed_loc t =
  let l = [%atomic.loc t.f] in
  let (_ : int64_u t) = t in
  l
[%%expect.type {|
|}];;

type ('a : any) w = A of { a : 'a; mutable f: int [@atomic]}
[%%expect.type {|
|}];;

let undetermined_project_inline t = match t with A r -> r.f
[%%expect.type {|
|}];;

(* Marking a field [@atomic] in a float-only record disables the unboxing optimization. *)
module Float_records = struct
  type flat = { x : float; mutable y : float }
  type t = { x : float; mutable y : float [@atomic] }

  let mk_flat x y : flat = { x; y }
  let mk_t x y : t = { x; y }
  let get v = v.y
end
[%%expect.warn {|
Line 3, characters 2-53:
3 |   type t = { x : float; mutable y : float [@atomic] }
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Warning 214 [atomic-float-record-boxed]: This record contains atomic float fields,
  which prevents the float record optimization.
  The fields of this record will be boxed instead of being
  represented as a flat float array.
|}]
[%%expect.type {|
|}]

(* Tests for Warning 214: Atomic float record boxing *)

(* This should trigger warning 214 - all atomic float fields *)
type all_atomic_floats = {
  mutable x : float [@atomic];
  mutable y : float [@atomic];
  mutable z : float [@atomic];
}
[%%expect.warn {|
Lines 1-5, characters 0-1:
1 | type all_atomic_floats = {
2 |   mutable x : float [@atomic];
3 |   mutable y : float [@atomic];
4 |   mutable z : float [@atomic];
5 | }
Warning 214 [atomic-float-record-boxed]: This record contains atomic float fields,
  which prevents the float record optimization.
  The fields of this record will be boxed instead of being
  represented as a flat float array.
|}]
[%%expect.type {|
|}]

(* This should trigger warning 214 - mix of atomic and non-atomic float fields *)
type mixed_atomic_floats = {
  mutable a : float;
  mutable b : float [@atomic];
  mutable c : float;
  mutable d : float [@atomic];
}
[%%expect.warn {|
Lines 1-6, characters 0-1:
1 | type mixed_atomic_floats = {
2 |   mutable a : float;
3 |   mutable b : float [@atomic];
4 |   mutable c : float;
5 |   mutable d : float [@atomic];
6 | }
Warning 214 [atomic-float-record-boxed]: This record contains atomic float fields,
  which prevents the float record optimization.
  The fields of this record will be boxed instead of being
  represented as a flat float array.
|}]
[%%expect.type {|
|}]

(* This should NOT trigger warning 214 - has non-float fields *)
type atomic_float_with_int = {
  mutable f : float [@atomic];
  mutable i : int;
  mutable g : float;
}
[%%expect.type {|
|}]

(* This should NOT trigger warning 214 - no atomic fields *)
type regular_float_record = {
  mutable p : float;
  mutable q : float;
  mutable r : float;
}
[%%expect.type {|
|}]

(* This should NOT trigger warning 214 - immutable float fields (can't be atomic) *)
type immutable_float_record = {
  x : float;
  y : float;
  z : float;
}
[%%expect.type {|
|}]

(* This should trigger warning 214 - single atomic float field *)
type single_atomic_float = {
  mutable value : float [@atomic];
}
[%%expect.warn {|
Lines 1-3, characters 0-1:
1 | type single_atomic_float = {
2 |   mutable value : float [@atomic];
3 | }
Warning 214 [atomic-float-record-boxed]: This record contains atomic float fields,
  which prevents the float record optimization.
  The fields of this record will be boxed instead of being
  represented as a flat float array.
|}]
[%%expect.type {|
|}]

(* Test warning suppression with [@@@warning "-214"] *)
[@@@warning "-214"]
type suppressed_atomic_float = {
  mutable x : float [@atomic];
  mutable y : float [@atomic];
}
[%%expect.warn {|
Lines 2-5, characters 0-1:
2 | type suppressed_atomic_float = {
3 |   mutable x : float [@atomic];
4 |   mutable y : float [@atomic];
5 | }
Warning 214 [atomic-float-record-boxed]: This record contains atomic float fields,
  which prevents the float record optimization.
  The fields of this record will be boxed instead of being
  represented as a flat float array.
|}]
[%%expect.type {|
|}]

(* Re-enable the warning *)
[@@@warning "+214"]
type not_suppressed_atomic_float = {
  mutable a : float [@atomic];
}
[%%expect.warn {|
Lines 2-4, characters 0-1:
2 | type not_suppressed_atomic_float = {
3 |   mutable a : float [@atomic];
4 | }
Warning 214 [atomic-float-record-boxed]: This record contains atomic float fields,
  which prevents the float record optimization.
  The fields of this record will be boxed instead of being
  represented as a flat float array.
|}]
[%%expect.type {|
|}]

type suppressed_directly = { mutable a : float [@atomic] }
[@@warning "-214"]
[%%expect.type {|
|}]


type suppressed_via_mnemonic = { mutable a : float [@atomic] }
[@@warning "-atomic-float-record-boxed"]
[%%expect.type {|
|}]

(* Pattern-matching on atomic record fields is disallowed. *)
module Pattern_matching = struct
  type t = { x : int; mutable y : int [@atomic] }

  let forbidden { x; y } = x + y
end
[%%expect.error {|
Line 4, characters 16-24:
4 |   let forbidden { x; y } = x + y
                    ^^^^^^^^
Error: Atomic fields (here "y") are forbidden in patterns,
       as it is difficult to reason about when the atomic read
       will happen during pattern matching: the field may be read
       zero, one or several times depending on the patterns around it.
|}]
[%%expect.type {|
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
Line 5, characters 14-19:
5 |   let warning { x } = x
                  ^^^^^
Warning 9 [missing-record-field-pattern]: the following labels are not bound
  in this record pattern: "y".
  Either bind these labels explicitly or add "; _" to the pattern.
|}]
[%%expect.type {|
|}]

(* We disallow functional updates that perform implicit loads of atomic fields. *)
module Functional_update_error = struct
  type t = { x : int ; mutable y : int [@atomic] }

  (* The update performs an implicit atomic load of y. Not allowed! *)
  let forbidden t = { t with x = 42 }
end
[%%expect.error {|
Line 5, characters 22-23:
5 |   let forbidden t = { t with x = 42 }
                          ^
Error: Functional updates that implicitly read atomic fields (here "y")
       are forbidden. Hint: if you intend to copy the value
       of an atomic field, do so explicitly: "{ t with y = t.y }"
|}]
[%%expect.type {|
|}]

(* Updates that overwrite all of the old record's atomic fields are allowed. *)

module Functional_update_ok = struct
  type t = { x : int ; mutable y : int [@atomic] }

  (* The update performs no implicit atomic loads. Allowed! *)
  let allowed t = { t with y = 42 }
end
[%%expect.type {|
|}]

module Functional_update_copy_ok = struct
  type t = { x : int ; mutable y : int [@atomic] }

  (* The update performs an explicit atomic load. Allowed! *)
  let allowed t = { t with y = t.y }
end
[%%expect.type {|
|}]

module Functional_update_multi_error = struct
  type t = { x : int ; mutable y : int [@atomic]; mutable z : int [@atomic] }

  let forbidden t = { t with y = 42 } (* implicit atomic load of z *)
end
[%%expect.error {|
Line 4, characters 22-23:
4 |   let forbidden t = { t with y = 42 } (* implicit atomic load of z *)
                          ^
Error: Functional updates that implicitly read atomic fields (here "z")
       are forbidden. Hint: if you intend to copy the value
       of an atomic field, do so explicitly: "{ t with z = t.z }"
|}]
[%%expect.type {|
|}]

module Functional_update_multi_ok = struct
  type t = { x : int ; mutable y : int [@atomic]; mutable z : int [@atomic] }

  let allowed t = { t with y = 42; z = 67 } (* no implicit atomic loads *)
end
[%%expect.type {|
|}]

module Functional_update_multi_copy_ok = struct
  type t = { x : int ; mutable y : int [@atomic]; mutable z : int [@atomic] }

  let allowed t = { t with y = t.y; z = t.z } (* no implicit atomic loads *)
end
[%%expect.type {|
|}]

(* Test atomic record fields in mixed blocks *)

module Mixed_blocks = struct
  type t = {
    padding : #(int * int * int);
    mutable field : int [@atomic]
  }
end

let project (t : Mixed_blocks.t) = t.field
[%%expect.type {|
|}]

let set (t: Mixed_blocks.t) = t.field <- 42
[%%expect.type {|
|}]

let loc (t: Mixed_blocks.t) = [%atomic.loc t.field]
[%%expect.type {|
|}]

module Mixed_blocks_2 = struct
  type t = {
    mutable field : int [@atomic];
    padding : #(int * int * int)
  }
end

let project (t : Mixed_blocks_2.t) = t.field
[%%expect.type {|
|}]

let set (t: Mixed_blocks_2.t) = t.field <- 42
[%%expect.type {|
|}]

let loc (t: Mixed_blocks_2.t) = [%atomic.loc t.field]
[%%expect.type {|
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
|}]

let project (t : Mixed_blocks_rec.t) = t.field
[%%expect.type {|
|}]
let set (t: Mixed_blocks_rec.t) = t.field <- 42
[%%expect.type {|
|}]
let loc (t: Mixed_blocks_rec.t) = [%atomic.loc t.field]
[%%expect.type {|
|}]

(* Test atomic record fields with non-value layouts *)

module Non_value_atomic = struct
  type t = {
    mutable field : #(int * float#) [@atomic]
  }
end

[%%expect.error {|
Line 3, characters 4-45:
3 |     mutable field : #(int * float#) [@atomic]
        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Atomic record fields must have layout value.
|}]
[%%expect.type {|
|}]

module Non_value_atomic_rec = struct
  type t = {
    mutable field : u [@atomic]
  }

  and u = #{
    x : int#
  }
end

[%%expect.error {|
Line 3, characters 4-31:
3 |     mutable field : u [@atomic]
        ^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Atomic record fields must have layout value.
|}]
[%%expect.type {|
|}]

module Non_value_atomic_single_float64 = struct
type t = { mutable f : float# [@atomic] }
end

[%%expect.error {|
Line 2, characters 11-39:
2 | type t = { mutable f : float# [@atomic] }
               ^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Atomic record fields must have layout value.
|}]
[%%expect.type {|
|}]

module Non_value_atomic_single_bits32 = struct
  type t = { mutable f : int32_u [@atomic] }
end

[%%expect.error {|
Line 2, characters 13-42:
2 |   type t = { mutable f : int32_u [@atomic] }
                 ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Atomic record fields must have layout value.
|}]
[%%expect.type {|
|}]

module Inline_record_non_value_atomic = struct
  type t = A of { mutable f : float# [@atomic] }
end

[%%expect.error {|
Line 2, characters 18-46:
2 |   type t = A of { mutable f : float# [@atomic] }
                      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Atomic record fields must have layout value.
|}]
[%%expect.type {|
|}]

module Atomic_float_with_float_hash = struct
  type t = { mutable f : float [@atomic]; u : float# }

  let disallowed t = t.f
end

[%%expect.type {|
|}]

module Inline_record_atomic_in_mixed = struct
  type t = A of { mutable f : int [@atomic]; u : int# }

  let disallowed t = match t with
  | A r -> r.f
end

[%%expect.type {|
|}]
