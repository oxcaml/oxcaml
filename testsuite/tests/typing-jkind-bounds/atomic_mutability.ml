(* TEST
   flags = "-no-ikinds";
   oxpect;
*)
[@@@oxpect.stop_after "lambda"]

(**** atomic vs non-atomic mutable fields ****)

(* Records: all atomic fields are sync_data. *)
type t : sync_data =
  { mutable x : int [@atomic]; mutable y : int [@atomic] }
[%%expect.type {|
type t = { mutable x : int [@atomic]; mutable y : int [@atomic]; }
|}]

(* Records: atomic fields are not immutable_data. *)
type t : immutable_data = { mutable x : int [@atomic] }
[%%expect.error {|
Line 1, characters 0-55:
1 | type t : immutable_data = { mutable x : int [@atomic] }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is sync_data
         because it's a boxed record type.
       But the kind of type "t" must be a subkind of immutable_data
         because of the annotation on the declaration of the type t.
|}]
[%%expect.type {|
|}]

(* Records: any non-atomic mutable field is not sync_data. *)
type t : sync_data = { mutable x : int }
[%%expect.error {|
Line 1, characters 0-40:
1 | type t : sync_data = { mutable x : int }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is mutable_data
         because it's a boxed record type.
       But the kind of type "t" must be a subkind of sync_data
         because of the annotation on the declaration of the type t.
|}]
[%%expect.type {|
|}]

type t : sync_data =
  { mutable x : int; mutable y : int [@atomic] }
[%%expect.error {|
Lines 1-2, characters 0-48:
1 | type t : sync_data =
2 |   { mutable x : int; mutable y : int [@atomic] }
Error: The kind of type "t" is mutable_data
         because it's a boxed record type.
       But the kind of type "t" must be a subkind of sync_data
         because of the annotation on the declaration of the type t.
|}]
[%%expect.type {|
|}]

(* Two offending fields: identical subjects merge, distinct ones do not. *)
type t : immutable_data =
  { mutable x : int [@atomic]; mutable y : int [@atomic] }
[%%expect.error {|
Lines 1-2, characters 0-58:
1 | type t : immutable_data =
2 |   { mutable x : int [@atomic]; mutable y : int [@atomic] }
Error: The kind of type "t" is sync_data
         because it's a boxed record type.
       But the kind of type "t" must be a subkind of immutable_data
         because of the annotation on the declaration of the type t.
|}]
[%%expect.type {|
|}]

type t : immutable_data = { mutable x : int [@atomic]; mutable y : int }
[%%expect.error {|
Line 1, characters 0-72:
1 | type t : immutable_data = { mutable x : int [@atomic]; mutable y : int }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is mutable_data
         because it's a boxed record type.
       But the kind of type "t" must be a subkind of immutable_data
         because of the annotation on the declaration of the type t.
|}]
[%%expect.type {|
|}]

type t : immutable_data = { mutable x : int; mutable y : int }
[%%expect.error {|
Line 1, characters 0-62:
1 | type t : immutable_data = { mutable x : int; mutable y : int }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is mutable_data
         because it's a boxed record type.
       But the kind of type "t" must be a subkind of immutable_data
         because of the annotation on the declaration of the type t.
|}]
[%%expect.type {|
|}]

(* Variants: atomic record payloads are sync_data. *)
type t : sync_data = A of { mutable x : int [@atomic] } | B
[%%expect.type {|
type t = A of { mutable x : int [@atomic]; } | B
|}]

(* Variants: any non-atomic mutable field is not sync_data. *)
type t : sync_data = A of { mutable x : int } | B
[%%expect.error {|
Line 1, characters 0-49:
1 | type t : sync_data = A of { mutable x : int } | B
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is mutable_data
         because it's a boxed variant type.
       But the kind of type "t" must be a subkind of sync_data
         because of the annotation on the declaration of the type t.
|}]
[%%expect.type {|
|}]

type t : sync_data =
  A of { mutable x : int; mutable y : int [@atomic] }
[%%expect.error {|
Lines 1-2, characters 0-53:
1 | type t : sync_data =
2 |   A of { mutable x : int; mutable y : int [@atomic] }
Error: The kind of type "t" is mutable_data
         because it's a boxed variant type.
       But the kind of type "t" must be a subkind of sync_data
         because of the annotation on the declaration of the type t.
|}]
[%%expect.type {|
|}]
