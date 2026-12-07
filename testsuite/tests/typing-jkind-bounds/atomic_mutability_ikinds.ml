(* TEST
   oxpect;
*)

(**** atomic vs non-atomic mutable fields ****)

(* Records: all atomic fields are sync_data. *)
type t : sync_data =
  { mutable x : int [@atomic]; mutable y : int [@atomic] }
[%%expect {|
type t = { mutable x : int [@atomic]; mutable y : int [@atomic]; }
|}]

(* Records: atomic fields are not immutable_data. *)
type t : immutable_data = { mutable x : int [@atomic] }
[%%expect.error {|
File "_", line 1, characters 0-55:
Error: This type definition does not satisfy its kind annotation
         immutable_data,
       because atomic mutable fields are not mod immutable.
|}]
[%%expect {|
|}]

(* Records: any non-atomic mutable field is not sync_data. *)
type t : sync_data = { mutable x : int }
[%%expect.error {|
File "_", line 1, characters 0-40:
Error: This type definition does not satisfy its kind annotation sync_data,
       because mutable fields are not mod contended.
|}]
[%%expect {|
|}]

type t : sync_data =
  { mutable x : int; mutable y : int [@atomic] }
[%%expect.error {|
File "_", line 1, characters 0-48:
Error: This type definition does not satisfy its kind annotation sync_data,
       because mutable fields are not mod contended.
|}]
[%%expect {|
|}]

(* Two offending fields: identical subjects merge, distinct ones do not. *)
type t : immutable_data =
  { mutable x : int [@atomic]; mutable y : int [@atomic] }
[%%expect.error {|
File "_", line 1, characters 0-58:
Error: This type definition does not satisfy its kind annotation
         immutable_data,
       because atomic mutable fields are not mod immutable.
|}]
[%%expect {|
|}]

type t : immutable_data = { mutable x : int [@atomic]; mutable y : int }
[%%expect.error {|
File "_", line 1, characters 0-72:
Error: This type definition does not satisfy its kind annotation
         immutable_data,
       because
       - atomic mutable fields are not mod immutable
       - mutable fields are not mod immutable
|}]
[%%expect {|
|}]

type t : immutable_data = { mutable x : int; mutable y : int }
[%%expect.error {|
File "_", line 1, characters 0-62:
Error: This type definition does not satisfy its kind annotation
         immutable_data,
       because mutable fields are not mod immutable.
|}]
[%%expect {|
|}]

(* Variants: atomic record payloads are sync_data. *)
type t : sync_data = A of { mutable x : int [@atomic] } | B
[%%expect {|
type t = A of { mutable x : int [@atomic]; } | B
|}]

(* Variants: any non-atomic mutable field is not sync_data. *)
type t : sync_data = A of { mutable x : int } | B
[%%expect.error {|
File "_", line 1, characters 0-49:
Error: This type definition does not satisfy its kind annotation sync_data,
       because mutable fields are not mod contended.
|}]
[%%expect {|
|}]

type t : sync_data =
  A of { mutable x : int; mutable y : int [@atomic] }
[%%expect.error {|
File "_", line 1, characters 0-53:
Error: This type definition does not satisfy its kind annotation sync_data,
       because mutable fields are not mod contended.
|}]
[%%expect {|
|}]
