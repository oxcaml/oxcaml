(* TEST
   oxpect;
   flags += "-no-mutable-implied-modalities";
*)
[@@@oxpect.stop_after "lambda"]

type 'a atomic = { mutable contents : 'a [@atomic] }
[%%expect.type {|
type 'a atomic = { mutable contents : 'a [@atomic]; }
|}]

let atomic_loc_contended (t @ contended) = [%atomic.loc t.contents]
[%%expect.type {|
val atomic_loc_contended : 'a atomic @ contended -> 'a atomic_loc @ contended
|}]

let atomic_loc_portable (t @ portable) : _ @ portable = [%atomic.loc t.contents]
[%%expect.type {|
val atomic_loc_portable : 'a atomic @ portable -> 'a atomic_loc @ portable
|}]

let uses_unique (t @ unique) : _ @ unique =
  [%atomic.loc t.contents], [%atomic.loc t.contents]
[%%expect.error {|
Line 2, characters 41-42:
2 |   [%atomic.loc t.contents], [%atomic.loc t.contents]
                                             ^
Error: This value is used here, but it is also being used as unique at:
Line 2, characters 15-16:
2 |   [%atomic.loc t.contents], [%atomic.loc t.contents]
                   ^

|}]
[%%expect.type {|
|}]

let aliased_locs (t @ unique) =
  [%atomic.loc t.contents], [%atomic.loc t.contents]
[%%expect.type {|
val aliased_locs : 'a atomic @ unique -> 'a atomic_loc * 'a atomic_loc
|}]

type ('a, 'b) two_fields =
  { mutable a : 'a [@atomic]; mutable b : 'b [@atomic] }
[%%expect.type {|
type ('a, 'b) two_fields = {
  mutable a : 'a [@atomic];
  mutable b : 'b [@atomic];
}
|}]

let locs_to_two_fields_in_unique_record (t : (_, _) two_fields @ unique) =
  [%atomic.loc t.a], [%atomic.loc t.b]
[%%expect.type {|
val locs_to_two_fields_in_unique_record :
  ('a, 'b) two_fields @ unique -> 'a atomic_loc * 'b atomic_loc
|}]

type ('a, 'b, 'c) two_atomic_fields_and_a_regular_one =
  { mutable a : 'a [@atomic]; mutable b : 'b [@atomic]; c : 'c }

let consume_all_fields
      (t : (_, _, _) two_atomic_fields_and_a_regular_one @ unique) =
  [%atomic.loc t.a], [%atomic.loc t.b], t.c
[%%expect.type {|
type ('a, 'b, 'c) two_atomic_fields_and_a_regular_one = {
  mutable a : 'a [@atomic];
  mutable b : 'b [@atomic];
  c : 'c;
}
val consume_all_fields :
  ('a, 'b, 'c) two_atomic_fields_and_a_regular_one @ unique ->
  'a atomic_loc * 'b atomic_loc * 'c
|}]

let atomic_loc_consumes_record (t : _ atomic @ unique) : _ @ unique =
  [%atomic.loc t.contents], t
[%%expect.error {|
Line 2, characters 28-29:
2 |   [%atomic.loc t.contents], t
                                ^
Error: This value is used here, but it is also being used as unique at:
Line 2, characters 15-16:
2 |   [%atomic.loc t.contents], t
                   ^

|}]
[%%expect.type {|
|}]

(* Test for forbidding non-legacy comonadic modalities in [%atomic.loc] *)

(* This is allowed... *)
type 'a portable_atomic = { mutable contents : 'a @@ portable [@atomic] }
[%%expect.type {|
type 'a portable_atomic = { mutable contents : 'a @@ portable [@atomic]; }
|}]

(* ...but you can't make an [%atomic.loc] to the field *)
let foo (t : _ portable_atomic) = [%atomic.loc t.contents]
[%%expect.error {|
Line 1, characters 34-58:
1 | let foo (t : _ portable_atomic) = [%atomic.loc t.contents]
                                      ^^^^^^^^^^^^^^^^^^^^^^^^
Error: Modalities are not allowed on fields given to "[%atomic.loc]" (here, "contents")
|}]
[%%expect.type {|
|}]

(* This is allowed... *)
type 'a local_atomic = { mutable contents : 'a @@ local [@atomic] }
[%%expect.type {|
type 'a local_atomic = { mutable contents : 'a @@ local [@atomic]; }
|}]

(* ...but you can't make an [%atomic.loc] to the field *)
let foo (t : _ local_atomic) = [%atomic.loc t.contents]
[%%expect.error {|
Line 1, characters 31-55:
1 | let foo (t : _ local_atomic) = [%atomic.loc t.contents]
                                   ^^^^^^^^^^^^^^^^^^^^^^^^
Error: Modalities are not allowed on fields given to "[%atomic.loc]" (here, "contents")
|}]
[%%expect.type {|
|}]

(* Test for forbidding non-legacy monadic modalities in [%atomic.loc] *)

(* This is allowed... *)
type 'a aliased_atomic = { mutable contents : 'a @@ contended [@atomic] }
[%%expect.type {|
type 'a aliased_atomic = { mutable contents : 'a @@ contended [@atomic]; }
|}]

(* ...but you can't make an [%atomic.loc] to the field *)
let foo (t : _ aliased_atomic) = [%atomic.loc t.contents]
[%%expect.error {|
Line 1, characters 33-57:
1 | let foo (t : _ aliased_atomic) = [%atomic.loc t.contents]
                                     ^^^^^^^^^^^^^^^^^^^^^^^^
Error: Modalities are not allowed on fields given to "[%atomic.loc]" (here, "contents")
|}]
[%%expect.type {|
|}]

(* This is allowed... *)
type 'a contended_atomic = { mutable contents : 'a @@ contended [@atomic] }
[%%expect.type {|
type 'a contended_atomic = { mutable contents : 'a @@ contended [@atomic]; }
|}]

(* ...but you can't make an [%atomic.loc] to the field *)
let foo (t : _ contended_atomic) = [%atomic.loc t.contents]
[%%expect.error {|
Line 1, characters 35-59:
1 | let foo (t : _ contended_atomic) = [%atomic.loc t.contents]
                                       ^^^^^^^^^^^^^^^^^^^^^^^^
Error: Modalities are not allowed on fields given to "[%atomic.loc]" (here, "contents")
|}]
[%%expect.type {|
|}]
