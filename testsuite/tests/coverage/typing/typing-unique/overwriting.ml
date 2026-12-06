(* TEST
   flags += "-extension-universe alpha";
   flags += " -w -53";
   oxpect;
*)

(* From testsuite/tests/typing-unique/overwriting.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

type record_update = { x : string; y : string }
[%%expect.type {|
type record_update = { x : string; y : string; }
|}]

let disallowed_by_locality () x =
  let r = stack_ { x = ""; y = "" } in
  exclave_ overwrite_ r with { x }
[%%expect.error {|
File "_", line 2, characters 22-23:
Error: The value r is local, so it cannot be used inside an exclave_
|}]

(*****************************************)
(* Disallowing overwriting unboxed types *)
type unboxed_record = { x : int } [@@unboxed]
[%%expect.type {|
type unboxed_record = { x : int; } [@@unboxed]
|}]

let update (r : unboxed_record) =
  overwrite_ r with { x = 4 }
[%%expect.error {|
File "_", line 1, characters 20-29:
Error: Overwriting is only supported on tuples, constructors and boxed records.
|}]

type unboxed_inlined_record = Mk of { x : int } [@@unboxed]
[%%expect.type {|
type unboxed_inlined_record = Mk of { x : int; } [@@unboxed]
|}]

let update (r : unboxed_inlined_record) = match r with
  | Mk _ -> overwrite_ r with Mk { x = 4 }
[%%expect.error {|
File "_", line 1, characters 30-42:
Error: Overwriting is only supported on tuples, constructors and boxed records.
|}]

let nested_update (t : int * (string * int)) =
  overwrite_ t with (3, ("", _))
[%%expect.error {|
File "_", line 1, characters 29-30:
Error: wildcard "_" not expected.
|}]

let update_hole (t : int * (string * int)) =
  overwrite_ t with _
[%%expect.error {|
File "_", line 1, characters 20-21:
Error: Overwriting is only supported on tuples, constructors and boxed records.
|}]

(***********************************)
(* Checking that tags don't change *)
type options = OptionA of string | OptionB of string
[%%expect.type {|
type options = OptionA of string | OptionB of string
|}]
type options_record = { x : options }
[%%expect.type {|
type options_record = { x : options; }
|}]

let swap = function
  | OptionA s as v -> overwrite_ v with OptionB s
  | OptionB s as v -> overwrite_ v with OptionA s
[%%expect.error {|
File "_", line 2, characters 40-47:
Error: Overwrite may not change the tag to OptionA.
Hint: The old tag of this allocation is OptionB.
|}]

let or_patterns_bad = function
  | ((OptionA s as v) | (OptionB s as v)) -> overwrite_ v with OptionA s
[%%expect.error {|
File "_", line 1, characters 63-70:
Error: Overwrite may not change the tag to OptionA.
Hint: The old tag of this allocation is unknown.
|}]

let or_patterns_bad = function
  | ((OptionA _) | _) as v -> overwrite_ v with OptionA ""
[%%expect.error {|
File "_", line 1, characters 48-55:
Error: Overwrite may not change the tag to OptionA.
Hint: The old tag of this allocation is unknown.
|}]

let guards_bad = function
  | OptionA _ as v when is_option_a (overwrite_ v with OptionA "") -> true
  | _ -> false
[%%expect.warn {|
File "_", line 1, characters 17-18:
Warning 26 [unused-var]: unused variable v.
|}]
[%%expect.error {|
File "_", line 1, characters 24-35:
Error: Unbound value is_option_a
|}]

(*****************************)
(* Overwriting with mutation *)

(* Currently all tests in this section fail because mutable record fields
   are always aliased. But in the future, this will change!
   When mutable record fields can be unique, we have to ensure that users
   cannot change the tag using mutation before overwriting a cell with the
   knowledge of the old tag. We took that into account when designing this
   feature and all tests here should work correctly in that case.
   You can find the expected test outputs at PR3157. *)
type 'a mutable_record = { mutable m : 'a }
[%%expect.type {|
type 'a mutable_record = { mutable m : 'a; }
|}]

let mutable_field_aliased r =
  let y = OptionA "foo" in
  r.m <- y;
  (r : @ unique), y
[%%expect.type {|
val mutable_field_aliased :
  options mutable_record @ unique -> options mutable_record * options
|}]

type tuple_labeled = x:string * y:string
[%%expect.type {|
type tuple_labeled = x:string * y:string
|}]

let update (r : tuple_labeled @ unique) : tuple_labeled =
  let x = overwrite_ r with (~x:"foo", _) in
  x
[%%expect.warn {|
File "_", line 1, characters 6-7:
Warning 26 [unused-var]: unused variable x.
|}]
[%%expect.error {|
File "_", line 1, characters 28-41:
Error: This expression has type x:string * 'a
       but an expression was expected of type
         tuple_labeled = x:string * y:string
       A label y was expected
|}]

(***********************************)
(* Syntax to be supported later on *)

(* CR uniqueness: It would be nice for one of these two pieces of syntax to work.
   Currently these are syntax errors. *)

(*
let update (r : tuple_labeled @ unique) : tuple_labeled =
  let x = overwrite_ r with (~x:"foo", ..) in
  x

let update (r : tuple_labeled @ unique) : tuple_labeled =
  let x = overwrite_ r with (~x:"foo") in
  x

*)

(*******************************)
(* Overwriting inlined records *)
type constructor_update = Con of { x : string; y : string }
[%%expect.type {|
type constructor_update = Con of { x : string; y : string; }
|}]

let update = function
  | (Con c) ->
    let x = overwrite_ c with { x = "foo" } in
    x
[%%expect.warn {|
File "_", line 2, characters 8-9:
Warning 26 [unused-var]: unused variable x.
|}]
[%%expect.error {|
File "_", line 2, characters 23-24:
Error: This form is not allowed as the type of the inlined record could escape.
|}]
