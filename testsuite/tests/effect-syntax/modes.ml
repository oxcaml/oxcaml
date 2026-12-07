(* TEST
  flags += "-keywords 5.3";
  oxpect;
*)
[@@@oxpect.stop_after "lambda"]

open Effect
open Effect.Deep

let use_unique : 'a @ unique -> unit = fun _ -> ()

let use_portable : 'a @ portable -> unit = fun _ -> ()

let use_portable_function : (unit -> unit) @ portable -> unit = fun _ -> ()

let use_stateless : 'a @ stateless -> unit = fun _ -> ()

let use_contended : 'a @ contended -> unit = fun _ -> ()

let use_uncontended : 'a @ uncontended -> unit = fun _ -> ()

let use_immutable : 'a @ immutable -> unit = fun _ -> ()

let use_read_write : 'a @ read_write -> unit = fun _ -> ()

type record = { a : int }

type _ eff += Need_ref : int ref eff

type _ eff += Need_unit : unit eff

type _ eff += Payload : int ref -> unit eff
[%%expect.type {|
val use_unique : 'a @ unique -> unit
val use_portable : 'a @ portable -> unit
val use_portable_function : (unit -> unit) @ portable -> unit
val use_stateless : 'a @ stateless -> unit
val use_contended : 'a @ contended -> unit
val use_uncontended : 'a -> unit
val use_immutable : 'a @ immutable -> unit
val use_read_write : 'a -> unit
type record = { a : int; }
type _ eff += Need_ref : int ref eff
type _ eff += Need_unit : unit eff
type _ eff += Payload : int ref -> unit eff
|}]

(* A result returned by [perform] is aliased, not unique. *)
let () =
  match perform Need_ref with
  | r -> use_unique r
  | effect Need_ref, k -> continue k (ref 0)
[%%expect.error {|
Line 2, characters 8-15:
2 |   match perform Need_ref with
            ^^^^^^^
Error: Unbound value "perform"
|}]
[%%expect.type {|
|}]

(* A result returned by [perform] is aliased, not unique. *)
let () =
  use_unique (perform Need_ref)
[%%expect.error {|
Line 2, characters 14-21:
2 |   use_unique (perform Need_ref)
                  ^^^^^^^
Error: Unbound value "perform"
|}]
[%%expect.type {|
|}]

(* A continuation result cannot be a local reference escaping globally. *)
let _ =
  match perform Need_ref with
  | r -> ignore !r
  | effect Need_ref, k -> continue k (stack_ (ref 0))
[%%expect.error {|
Line 2, characters 8-15:
2 |   match perform Need_ref with
            ^^^^^^^
Error: Unbound value "perform"
|}]
[%%expect.type {|
|}]

(* The continuation passed to [continue] must be legacy. *)
let () =
  match perform Need_unit with
  | () -> ()
  | effect Need_unit, k ->
      let (k @ local) = k in
      continue k ()
[%%expect.error {|
Line 2, characters 8-15:
2 |   match perform Need_unit with
            ^^^^^^^
Error: Unbound value "perform"
|}]
[%%expect.type {|
|}]

(* A result returned by [continue] is aliased, not unique. *)
let () =
  match perform Need_ref with
  | r -> ignore !r
  | effect Need_ref, k -> use_unique (continue k (ref 0))
[%%expect.error {|
Line 2, characters 8-15:
2 |   match perform Need_ref with
            ^^^^^^^
Error: Unbound value "perform"
|}]
[%%expect.type {|
|}]

(* An effect continuation is legacy, not portable. *)
let () =
  match perform Need_unit with
  | () -> ()
  | effect Need_unit, k -> use_portable k
[%%expect.error {|
Line 2, characters 8-15:
2 |   match perform Need_unit with
            ^^^^^^^
Error: Unbound value "perform"
|}]
[%%expect.type {|
|}]

(* An effect payload passed to [perform] must be legacy. *)
let () =
  perform (Payload (stack_ (ref 0)))
[%%expect.error {|
Line 2, characters 2-9:
2 |   perform (Payload (stack_ (ref 0)))
      ^^^^^^^
Error: Unbound value "perform"
|}]
[%%expect.type {|
|}]

(* A payload captured by an effect pattern is aliased, not unique. *)
let () =
  match perform (Payload (ref 0)) with
  | () -> ()
  | effect (Payload x), k ->
      use_unique x;
      continue k ()
[%%expect.error {|
Line 2, characters 8-15:
2 |   match perform (Payload (ref 0)) with
            ^^^^^^^
Error: Unbound value "perform"
|}]
[%%expect.type {|
|}]

(* A scrutinee of [match] cannot capture a unique value from outside the
   generated handler boundary. *)
let () =
  let r = { a = 42 } in
  match use_unique r with
  | () -> ()
  | effect Need_unit, k -> continue k ()
[%%expect.error {|
Line 3, characters 19-20:
3 |   match use_unique r with
                       ^
Error: This value is "aliased"
         because it is used in a pattern match with effect cases (at lines 3-5, characters 2-40).
       However, the highlighted expression is expected to be "unique".
|}]
[%%expect.type {|
|}]

(* A value clause of [match] cannot capture a unique value from outside the
   generated handler boundary. *)
let () =
  let r = { a = 42 } in
  match () with
  | n -> use_unique r
  | effect Need_unit, k -> continue k ()
[%%expect.error {|
Line 4, characters 20-21:
4 |   | n -> use_unique r
                        ^
Error: This value is "aliased"
         because it is used in a pattern match with effect cases (at lines 3-5, characters 2-40).
       However, the highlighted expression is expected to be "unique".
|}]
[%%expect.type {|
|}]

(* The handled expression of [match] cannot capture a local from outside the
   generated handler boundary. *)
let _ =
  let (r @ local) = ref 0 in
  match !r with
  | n -> n
  | effect Need_unit, k -> continue k ()
[%%expect.error {|
Line 3, characters 9-10:
3 |   match !r with
             ^
Error: The value "r" is "local"
       but is expected to be "global"
         because it is used in a pattern match with effect cases (at lines 3-5, characters 2-40).
|}]
[%%expect.type {|
|}]

(* A value clause of [match] cannot capture a local from outside the generated
   handler boundary. *)
let _ =
  let (r @ local) = ref 0 in
  match perform Need_unit with
  | () -> !r
  | effect Need_unit, k -> continue k ()
[%%expect.error {|
Line 3, characters 8-15:
3 |   match perform Need_unit with
            ^^^^^^^
Error: Unbound value "perform"
|}]
[%%expect.warn {|
Line 2, characters 7-8:
2 |   let (r @ local) = ref 0 in
           ^
Warning 26 [unused-var]: unused variable "r".
|}]
[%%expect.type {|
|}]

(* An effect clause of [match] cannot capture a local from outside the generated
   handler boundary. *)
let _ =
  let (r @ local) = ref 0 in
  match perform Need_unit with
  | () -> ()
  | effect Need_unit, k ->
      ignore !r;
      continue k ()
[%%expect.error {|
Line 3, characters 8-15:
3 |   match perform Need_unit with
            ^^^^^^^
Error: Unbound value "perform"
|}]
[%%expect.warn {|
Line 2, characters 7-8:
2 |   let (r @ local) = ref 0 in
           ^
Warning 26 [unused-var]: unused variable "r".
|}]
[%%expect.type {|
|}]

(* A [try] continuation result cannot be a local reference escaping globally. *)
let _ =
  try perform Need_ref with
  | effect Need_ref, k -> continue k (stack_ (ref 0))
[%%expect.error {|
Line 2, characters 6-13:
2 |   try perform Need_ref with
          ^^^^^^^
Error: Unbound value "perform"
|}]
[%%expect.type {|
|}]

(* The body of [try] cannot capture a local from outside the generated handler
   boundary. *)
let _ =
  let (r @ local) = ref 0 in
  try !r with
  | effect Need_unit, k -> continue k ()
[%%expect.error {|
Line 3, characters 7-8:
3 |   try !r with
           ^
Error: The value "r" is "local"
       but is expected to be "global"
         because it is used in a try-with with effect cases (at lines 3-4, characters 2-40).
|}]
[%%expect.type {|
|}]

(* An exception clause of [try] cannot capture a local from outside the
   generated handler boundary. *)
let _ =
  let (r @ local) = ref 0 in
  try raise Exit with
  | Exit -> !r
  | effect Need_unit, k -> continue k ()
[%%expect.error {|
Line 4, characters 13-14:
4 |   | Exit -> !r
                 ^
Error: The value "r" is "local"
       but is expected to be "global"
         because it is used in a try-with with effect cases (at lines 3-5, characters 2-40).
|}]
[%%expect.type {|
|}]

(* An effect clause of [try] cannot capture a local from outside the generated
   handler boundary. *)
let _ =
  let (r @ local) = ref 0 in
  try
    perform Need_unit;
    0
  with
  | Exit -> 0
  | effect Need_unit, k ->
      ignore !r;
      continue k ()
[%%expect.error {|
Line 4, characters 4-11:
4 |     perform Need_unit;
        ^^^^^^^
Error: Unbound value "perform"
|}]
[%%expect.warn {|
Line 2, characters 7-8:
2 |   let (r @ local) = ref 0 in
           ^
Warning 26 [unused-var]: unused variable "r".
|}]
[%%expect.type {|
|}]

(* A [match] body uses legacy modes instead of inheriting an enclosing local
   return expectation. *)
let match_body_enclosing_local_return () =
  exclave_
  match
    let (r @ local) = ref 0 in
    r
  with
  | r -> r
  | effect Need_ref, k -> continue k (ref 0)
[%%expect.error {|
Line 5, characters 4-5:
5 |     r
        ^
Error: This value is "local" but is expected to be "global".
|}]
[%%expect.type {|
|}]

(* A [match] value clause uses legacy modes instead of inheriting an enclosing
   local return expectation. *)
let match_value_clause_enclosing_local_return () =
  exclave_
  match perform Need_ref with
  | r ->
      let (r @ local) = ref !r in
      r
  | effect Need_ref, k -> continue k (ref 1)
[%%expect.error {|
Line 3, characters 8-15:
3 |   match perform Need_ref with
            ^^^^^^^
Error: Unbound value "perform"
|}]
[%%expect.type {|
|}]

(* A [match] effect clause uses legacy modes instead of inheriting an enclosing
   local return expectation. *)
let match_effect_clause_enclosing_local_return () =
  exclave_
  match perform Need_unit with
  | () -> ref 2
  | effect Need_unit, k ->
      let (r @ local) = ref 2 in
      r
[%%expect.error {|
Line 3, characters 8-15:
3 |   match perform Need_unit with
            ^^^^^^^
Error: Unbound value "perform"
|}]
[%%expect.type {|
|}]

(* A [try] body uses legacy modes instead of inheriting an enclosing local
   return expectation. *)
let try_body_enclosing_local_return () =
  exclave_
  try
    let (r @ local) = ref 3 in
    r
  with
  | effect Need_ref, k -> continue k (ref 4)
[%%expect.error {|
Line 5, characters 4-5:
5 |     r
        ^
Error: This value is "local" but is expected to be "global".
|}]
[%%expect.type {|
|}]

(* A [try] exception clause uses legacy modes instead of inheriting an
   enclosing local return expectation. *)
let try_exception_clause_enclosing_local_return () =
  exclave_
  try raise Exit with
  | Exit ->
      let (r @ local) = ref 5 in
      r
  | effect Need_ref, k -> continue k (ref 6)
[%%expect.error {|
Line 6, characters 6-7:
6 |       r
          ^
Error: This value is "local" but is expected to be "global".
|}]
[%%expect.type {|
|}]

(* A [try] effect clause uses legacy modes instead of inheriting an enclosing
   local return expectation. *)
let try_effect_clause_enclosing_local_return () =
  exclave_
  try
    perform Need_unit;
    ref 7
  with
  | effect Need_unit, k ->
      let (r @ local) = ref 7 in
      r
[%%expect.error {|
Line 4, characters 4-11:
4 |     perform Need_unit;
        ^^^^^^^
Error: Unbound value "perform"
|}]
[%%expect.type {|
|}]

(* A [match] result must preserve an enclosing portable expectation while using
   legacy modes for the generated handler body. *)
let () =
  use_portable_function
    (match () with
     | () ->
         let (f @ nonportable) () = () in
         f
     | effect Need_unit, _ -> fun () -> ())
[%%expect.error {|
Line 6, characters 9-10:
6 |          f
             ^
Error: This value is "nonportable" but is expected to be "portable".
|}]
[%%expect.type {|
|}]

(* A [try] result must preserve an enclosing portable expectation while using
   legacy modes for the generated handler body. *)
let () =
  use_portable_function
    (try
       let (f @ nonportable) () = () in
       f
     with
     | effect Need_unit, _ -> fun () -> ())
[%%expect.error {|
Line 5, characters 7-8:
5 |        f
           ^
Error: This value is "nonportable" but is expected to be "portable".
|}]
[%%expect.type {|
|}]

(* Can allocate local values inside a [match] body. *)
let match_body_internal_local () =
  match
    let (r @ local) = ref 0 in
    !r
  with
  | n -> n
  | effect Need_unit, k -> continue k ()
[%%expect.error {|
Line 7, characters 27-35:
7 |   | effect Need_unit, k -> continue k ()
                               ^^^^^^^^
Error: Unbound value "continue"
|}]
[%%expect.type {|
|}]

(* Can allocate local values inside a [try] body. *)
let try_body_internal_local () =
  try
    let (r @ local) = ref 1 in
    !r
  with
  | effect Need_unit, k -> continue k ()
[%%expect.error {|
Line 6, characters 27-35:
6 |   | effect Need_unit, k -> continue k ()
                               ^^^^^^^^
Error: Unbound value "continue"
|}]
[%%expect.type {|
|}]

(* Can allocate local values inside a [match] value clause. *)
let match_value_clause_internal_local () =
  match 2 with
  | n ->
      let (r @ local) = ref n in
      !r
  | effect Need_unit, k -> continue k ()
[%%expect.error {|
Line 6, characters 27-35:
6 |   | effect Need_unit, k -> continue k ()
                               ^^^^^^^^
Error: Unbound value "continue"
|}]
[%%expect.type {|
|}]

(* Can allocate local values inside a [match] effect clause. *)
let match_effect_clause_internal_local () =
  match perform Need_unit with
  | () -> 0
  | effect Need_unit, k ->
      let (r @ local) = ref 3 in
      ignore !r;
      continue k ()
[%%expect.error {|
Line 2, characters 8-15:
2 |   match perform Need_unit with
            ^^^^^^^
Error: Unbound value "perform"
|}]
[%%expect.type {|
|}]

(* Can allocate local values inside a [try] exception clause. *)
let try_exception_clause_internal_local () =
  try raise Exit with
  | Exit ->
      let (r @ local) = ref 4 in
      !r
  | effect Need_unit, k -> continue k ()
[%%expect.error {|
Line 6, characters 27-35:
6 |   | effect Need_unit, k -> continue k ()
                               ^^^^^^^^
Error: Unbound value "continue"
|}]
[%%expect.type {|
|}]

(* Can allocate local values inside a [try] effect clause. *)
let try_effect_clause_internal_local () =
  try
    perform Need_unit;
    0
  with
  | Exit -> 0
  | effect Need_unit, k ->
      let (r @ local) = ref 5 in
      ignore !r;
      continue k ()
[%%expect.error {|
Line 3, characters 4-11:
3 |     perform Need_unit;
        ^^^^^^^
Error: Unbound value "perform"
|}]
[%%expect.type {|
|}]

(* A global value may be used in a handled [match] body. *)
let match_body_global_capture () =
  let r = ref 6 in
  match !r with
  | n -> n
  | effect Need_unit, k -> continue k ()
[%%expect.error {|
Line 5, characters 27-35:
5 |   | effect Need_unit, k -> continue k ()
                               ^^^^^^^^
Error: Unbound value "continue"
|}]
[%%expect.type {|
|}]

(* A global value may be used in handled [match] clauses. *)
let match_handler_global_capture () =
  let r = ref 7 in
  match perform Need_unit with
  | () -> !r
  | effect Need_unit, k ->
      ignore !r;
      continue k ()
[%%expect.error {|
Line 3, characters 8-15:
3 |   match perform Need_unit with
            ^^^^^^^
Error: Unbound value "perform"
|}]
[%%expect.warn {|
Line 2, characters 6-7:
2 |   let r = ref 7 in
          ^
Warning 26 [unused-var]: unused variable "r".
|}]
[%%expect.type {|
|}]

(* A global value may be used in a handled [try] body. *)
let try_body_global_capture () =
  let r = ref 8 in
  try !r with
  | effect Need_unit, k -> continue k ()
[%%expect.error {|
Line 4, characters 27-35:
4 |   | effect Need_unit, k -> continue k ()
                               ^^^^^^^^
Error: Unbound value "continue"
|}]
[%%expect.type {|
|}]

(* A global value may be used in handled [try] clauses. *)
let try_handler_global_capture () =
  let r = ref 9 in
  try
    perform Need_unit;
    0
  with
  | Exit -> !r
  | effect Need_unit, k ->
      ignore !r;
      continue k ()
[%%expect.error {|
Line 4, characters 4-11:
4 |     perform Need_unit;
        ^^^^^^^
Error: Unbound value "perform"
|}]
[%%expect.warn {|
Line 2, characters 6-7:
2 |   let r = ref 9 in
          ^
Warning 26 [unused-var]: unused variable "r".
|}]
[%%expect.type {|
|}]

(* A [match] with effect cases forces the enclosing function to be
   nonportable, even when the result mode-crosses. *)
let (match_in_portable_function @ portable) () =
  match () with
  | () -> ()
  | effect Need_unit, _ -> ()
[%%expect.error {|
Lines 2-4, characters 2-29:
2 | ..match () with
3 |   | () -> ()
4 |   | effect Need_unit, _ -> ()
Error: The pattern match with effect cases is "nonportable"
       but is expected to be "portable"
         because it is used inside the function at lines 1-4, characters 44-29
         which is expected to be "portable".
|}]
[%%expect.type {|
|}]

(* A [try] with effect cases forces the enclosing function to be
   nonportable. *)
let (try_in_portable_function @ portable) () =
  try () with
  | effect Need_unit, _ -> ()
[%%expect.error {|
Lines 2-3, characters 2-29:
2 | ..try () with
3 |   | effect Need_unit, _ -> ()
Error: The try-with with effect cases is "nonportable"
       but is expected to be "portable"
         because it is used inside the function at lines 1-3, characters 42-29
         which is expected to be "portable".
|}]
[%%expect.type {|
|}]

(* The constraint applies across all enclosing closures: a handler nested in
   an inner closure makes an outer portable function nonportable. *)
let (nested_match_in_portable_function @ portable) () =
  let g () =
    match () with
    | () -> ()
    | effect Need_unit, _ -> ()
  in
  g ()
[%%expect.error {|
Lines 3-5, characters 4-31:
3 | ....match () with
4 |     | () -> ()
5 |     | effect Need_unit, _ -> ()
Error: The pattern match with effect cases is "nonportable"
       but is expected to be "portable"
         because it is used inside the function at lines 1-7, characters 51-6
         which is expected to be "portable".
|}]
[%%expect.warn {|
Line 2, characters 6-7:
2 |   let g () =
          ^
Warning 26 [unused-var]: unused variable "g".
|}]
[%%expect.type {|
|}]

(* The constraint also applies when the function's portability is an
   expectation from the context. *)
let () =
  use_portable_function
    (fun () ->
       match () with
       | () -> ()
       | effect Need_unit, _ -> ())
[%%expect.error {|
Lines 4-6, characters 7-34:
4 | .......match () with
5 |        | () -> ()
6 |        | effect Need_unit, _ -> ().
Error: The pattern match with effect cases is "nonportable"
       but is expected to be "portable"
         because it is used inside the function at lines 3-6, characters 4-35
         which is expected to be "portable".
|}]
[%%expect.type {|
|}]

(* A [match] with effect cases is allowed in an ordinary, nonportable
   function. *)
let match_in_nonportable_function () =
  match () with
  | () -> ()
  | effect Need_unit, _ -> ()
[%%expect.type {|
val match_in_nonportable_function : unit -> unit
|}]

(* A [match] with effect cases forces the enclosing function to be
   stateful. *)
let (match_in_stateless_function @ stateless) () =
  match () with
  | () -> ()
  | effect Need_unit, _ -> ()
[%%expect.error {|
Lines 2-4, characters 2-29:
2 | ..match () with
3 |   | () -> ()
4 |   | effect Need_unit, _ -> ()
Error: The pattern match with effect cases is "stateful"
       but is expected to be "stateless"
         because it is used inside the function at lines 1-4, characters 46-29
         which is expected to be "stateless".
|}]
[%%expect.type {|
|}]

(* A [try] with effect cases forces the enclosing function to be stateful. *)
let (try_in_stateless_function @ stateless) () =
  try () with
  | effect Need_unit, _ -> ()
[%%expect.error {|
Lines 2-3, characters 2-29:
2 | ..try () with
3 |   | effect Need_unit, _ -> ()
Error: The try-with with effect cases is "stateful"
       but is expected to be "stateless"
         because it is used inside the function at lines 1-3, characters 44-29
         which is expected to be "stateless".
|}]
[%%expect.type {|
|}]

(* An effect continuation is stateful, not stateless. *)
let () =
  match perform Need_unit with
  | () -> ()
  | effect Need_unit, k -> use_stateless k
[%%expect.error {|
Line 2, characters 8-15:
2 |   match perform Need_unit with
            ^^^^^^^
Error: Unbound value "perform"
|}]
[%%expect.type {|
|}]

(* An effect payload passed to [perform] must be uncontended. *)
let contended_payload_to_perform (r @ contended) = perform (Payload r)
[%%expect.error {|
Line 1, characters 51-58:
1 | let contended_payload_to_perform (r @ contended) = perform (Payload r)
                                                       ^^^^^^^
Error: Unbound value "perform"
|}]
[%%expect.type {|
|}]

(* A payload captured by an effect pattern is uncontended and read-write. *)
let write_captured_payload () =
  match perform (Payload (ref 0)) with
  | () -> ()
  | effect (Payload r), k ->
      r := 1;
      continue k ()
[%%expect.error {|
Line 2, characters 8-15:
2 |   match perform (Payload (ref 0)) with
            ^^^^^^^
Error: Unbound value "perform"
|}]
[%%expect.type {|
|}]

(* A contended value may cross the generated handler boundary. *)
let contended_crosses_handler_boundary (r @ contended) =
  match perform Need_unit with
  | () -> ()
  | effect Need_unit, k ->
      use_contended r;
      continue k ()
[%%expect.error {|
Line 2, characters 8-15:
2 |   match perform Need_unit with
            ^^^^^^^
Error: Unbound value "perform"
|}]
[%%expect.type {|
|}]

(* The continuation may be used as uncontended. *)
let k_is_uncontended () =
  match perform Need_unit with
  | () -> ()
  | effect Need_unit, k ->
      use_uncontended k;
      continue k ()
[%%expect.error {|
Line 2, characters 8-15:
2 |   match perform Need_unit with
            ^^^^^^^
Error: Unbound value "perform"
|}]
[%%expect.type {|
|}]

(* An effect payload passed to [perform] must be read-write. *)
let immutable_payload_to_perform (r @ immutable) = perform (Payload r)
[%%expect.error {|
Line 1, characters 51-58:
1 | let immutable_payload_to_perform (r @ immutable) = perform (Payload r)
                                                       ^^^^^^^
Error: Unbound value "perform"
|}]
[%%expect.type {|
|}]

(* An immutable value may cross the generated handler boundary. *)
let immutable_crosses_handler_boundary (r @ immutable) =
  match perform Need_unit with
  | () -> ()
  | effect Need_unit, k ->
      use_immutable r;
      continue k ()
[%%expect.error {|
Line 2, characters 8-15:
2 |   match perform Need_unit with
            ^^^^^^^
Error: Unbound value "perform"
|}]
[%%expect.type {|
|}]

(* The continuation may be used as read-write. *)
let k_is_read_write () =
  match perform Need_unit with
  | () -> ()
  | effect Need_unit, k ->
      use_read_write k;
      continue k ()
[%%expect.error {|
Line 2, characters 8-15:
2 |   match perform Need_unit with
            ^^^^^^^
Error: Unbound value "perform"
|}]
[%%expect.type {|
|}]
