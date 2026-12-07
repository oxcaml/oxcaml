(* TEST
 flags = "-w -220";
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

(* Some tests below use deliberately redundant modifiers; silence the warning. *)
[@@@warning "-211"]
[%%expect.type {|
|}]

let my_unforkable : (unit -> unit) @ unforkable = print_endline "Hello, world!"
[%%expect.error {|
Line 1, characters 50-79:
1 | let my_unforkable : (unit -> unit) @ unforkable = print_endline "Hello, world!"
                                                      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This expression has type "unit" but an expression was expected of type
         "unit -> unit"
       Hint: Did you forget to wrap the expression using "fun () ->"?
|}]
[%%expect.type {|
|}]

let storage = ref ""

let with_unforkable : ((string -> unit) @ local unforkable -> 'a) -> 'a =
  fun f -> f ((:=) storage)

[%%expect.type {|
val storage : string ref
val with_unforkable : ((string -> unit) @ local -> 'a) -> 'a
|}]

let () = with_unforkable (fun k -> k "Hello, world!")

let _ = !storage

[%%expect.type {|
- : string
|}]

let run_unforkable : (string -> unit) @ local unforkable -> unit = fun f -> f "my string"

let () = with_unforkable (fun k -> run_unforkable k)

let _ = !storage

[%%expect.type {|
val run_unforkable : (string -> unit) @ local -> unit
- : string
|}]

let run_forkable : (string -> unit) @ local forkable -> unit = fun f -> f "another string"

let () = with_unforkable (fun k -> run_forkable k)

[%%expect.error {|
Line 3, characters 48-49:
3 | let () = with_unforkable (fun k -> run_forkable k)
                                                    ^
Error: This value is "unforkable" but is expected to be "forkable".
|}]
[%%expect.type {|
val run_forkable : (string -> unit) @ local forkable -> unit
|}]

let run_default : (string -> unit) @ local -> unit = fun f -> f "some string"

let () = with_unforkable (fun k -> run_default k)

[%%expect.type {|
val run_default : (string -> unit) @ local -> unit
|}]

(* A closure over a [unforkable] value must be [unforkable]. *)

let () = with_unforkable (fun k ->
  let closure @ local forkable = fun () -> k () in
  run_forkable k)

[%%expect.error {|
Line 2, characters 43-44:
2 |   let closure @ local forkable = fun () -> k () in
                                               ^
Error: The value "k" is "unforkable"
       but is expected to be "forkable"
         because it is used inside the function at line 2, characters 33-47
         which is expected to be "forkable".
|}]
[%%expect.warn {|
Line 2, characters 6-13:
2 |   let closure @ local forkable = fun () -> k () in
          ^^^^^^^
Warning 26 [unused-var]: unused variable "closure".
|}]
[%%expect.type {|
|}]

type 'a t0 = Mk0 of 'a @@ global
type 'a t1 = Mk1 of 'a @@ global forkable
type 'a t2 = Mk2 of 'a @@ global unforkable
type 'a t3 = Mk3 of 'a @@ global forkable unyielding
type 'a t4 = Mk4 of 'a @@ global forkable yielding
type 'a t5 = Mk5 of 'a @@ global unforkable unyielding
type 'a t6 = Mk6 of 'a @@ global unforkable yielding
type 'a t7 = Mk7 of 'a @@ forkable unyielding
type 'a t8 = Mk8 of 'a @@ forkable yielding
type 'a t9 = Mk9 of 'a @@ unforkable unyielding
type 'a t10 = Mk10 of 'a @@ unforkable yielding
type 'a t11 = Mk11 of 'a @@ forkable
type 'a t12 = Mk12 of 'a @@ unforkable

let with_global_unforkable : ((string -> unit) @ unforkable -> 'a) -> 'a =
  fun f -> f ((:=) storage)

[%%expect.type {|
type 'a t0 = Mk0 of 'a @@ global
type 'a t1 = Mk1 of 'a @@ global
type 'a t2 = Mk2 of 'a @@ global unforkable
type 'a t3 = Mk3 of 'a @@ global
type 'a t4 = Mk4 of 'a @@ global yielding
type 'a t5 = Mk5 of 'a @@ global unforkable
type 'a t6 = Mk6 of 'a @@ global unforkable yielding
type 'a t7 = Mk7 of 'a @@ forkable unyielding
type 'a t8 = Mk8 of 'a @@ forkable
type 'a t9 = Mk9 of 'a @@ unyielding
type 'a t10 = Mk10 of 'a
type 'a t11 = Mk11 of 'a @@ forkable
type 'a t12 = Mk12 of 'a
val with_global_unforkable : ((string -> unit) @ unforkable -> 'a) -> 'a
|}]

(* [global] modality implies [forkable]. *)
let _ = with_global_unforkable (fun k -> let _ = Mk0 k in ())

[%%expect.error {|
Line 1, characters 53-54:
1 | let _ = with_global_unforkable (fun k -> let _ = Mk0 k in ())
                                                         ^
Error: This value is "unforkable"
       but is expected to be "forkable"
         because it is contained (via constructor "Mk0") (with some modality) in the value at line 1, characters 49-54.
|}]
[%%expect.type {|
|}]

(* [global unforkable] works: *)
let _ = with_global_unforkable (fun k -> let _ = Mk2 k in ())

[%%expect.type {|
- : unit
|}]

(* [unforkable] and [forkable] modalities: *)
let _ = with_global_unforkable (fun k -> let _ = Mk11 k in ())

[%%expect.error {|
Line 1, characters 54-55:
1 | let _ = with_global_unforkable (fun k -> let _ = Mk11 k in ())
                                                          ^
Error: This value is "unforkable"
       but is expected to be "forkable"
         because it is contained (via constructor "Mk11") (with some modality) in the value at line 1, characters 49-55.
|}]
[%%expect.type {|
|}]

let _ = with_global_unforkable (fun k -> let _ = Mk12 k in ())

[%%expect.type {|
- : unit
|}]

(* Externals and [yielding]: *)

external ok_unforkable : 'a @ local -> unit = "%ignore"

let _ = ok_unforkable 4

let _ = ok_unforkable (stack_ (Some "local string"))

let _ = with_global_unforkable (fun k -> ok_unforkable k)

[%%expect.type {|
external ok_unforkable : 'a @ local -> unit = "%ignore"
- : unit
- : unit
- : unit
|}]

external requires_forkable : 'a @ local forkable -> unit = "%ignore"

let _ = requires_forkable 4

let _ = requires_forkable (stack_ (Some "local string"))

let _ = with_global_unforkable (fun k -> requires_forkable k)

[%%expect.error {|
Line 7, characters 59-60:
7 | let _ = with_global_unforkable (fun k -> requires_forkable k)
                                                               ^
Error: This value is "unforkable" but is expected to be "forkable".
|}]
[%%expect.type {|
external requires_forkable : 'a @ local forkable -> unit = "%ignore"
- : unit
- : unit
|}]

external returns_forkable : 'a -> 'a @ local forkable = "%identity"

let _ = requires_forkable (returns_forkable "some string")

[%%expect.type {|
external returns_forkable : 'a -> 'a @ local forkable = "%identity"
- : unit
|}]

(* [@local_opt] and [forkable]: *)

external id : ('a[@local_opt]) -> ('a[@local_opt]) = "%identity"

let f1 x = id x
let f2 (x @ local) = exclave_ id x
let f3 (x @ unforkable) = id x
let f4 (x @ local forkable) = exclave_ id x

[%%expect.type {|
external id : ('a [@local_opt]) -> ('a [@local_opt]) = "%identity"
val f1 : 'a -> 'a
val f2 : 'a @ local -> 'a @ local
val f3 : 'a @ unforkable -> 'a @ unforkable
val f4 : 'a @ local forkable -> 'a @ local
|}]

(* Test [instance_prim] + mixed mode annots. *)
external requires_forkable : 'a @ local forkable -> (unit [@local_opt]) = "%ignore"

let f1 x = requires_forkable x
[%%expect.type {|
external requires_forkable : 'a @ local forkable -> (unit [@local_opt])
  = "%ignore"
val f1 : 'a -> unit
|}]

let f2 (x @ local) = exclave_ requires_forkable x

[%%expect.type {|
val f2 : 'a @ local forkable -> unit @ local
|}]

let f3 (x @ unforkable) = requires_forkable x
[%%expect.error {|
Line 1, characters 44-45:
1 | let f3 (x @ unforkable) = requires_forkable x
                                                ^
Error: This value is "unforkable" but is expected to be "forkable".
|}]
[%%expect.type {|
|}]

let f4 (x @ local forkable) = exclave_ requires_forkable x
[%%expect.type {|
val f4 : 'a @ local forkable -> unit @ local
|}]

(* [@local_opt] overrides annotations. *)
external overridden: ('a[@local_opt]) @ local forkable -> unit = "%ignore"

let succeeds (x @ local) = overridden x
[%%expect.type {|
external overridden : ('a [@local_opt]) @ local forkable -> unit = "%ignore"
val succeeds : 'a @ local -> unit
|}]

(* [mod global] implies [mod forkable] by default. *)

type ('a : value mod global) u1

type ('a : value mod global unforkable) u2

type w1 : value mod global unforkable

type w2 : value mod global forkable

[%%expect.warn {|
Line 7, characters 27-35:
7 | type w2 : value mod global forkable
                               ^^^^^^^^
Warning 211 [redundant-modifier]: This modifier is redundant
  because it is implied by "global".
|}]
[%%expect.type {|
type ('a : value mod global) u1
type ('a : value mod global unforkable) u2
type w1 : value mod global unforkable
type w2 : value mod global
|}]

type _z1 = w1 u1

[%%expect.error {|
Line 1, characters 11-13:
1 | type _z1 = w1 u1
               ^^
Error: This type "w1" should be an instance of type "('a : value mod global)"
       The kind of w1 is value mod global unforkable
         because of the definition of w1 at line 5, characters 0-37.
       But the kind of w1 must be a subkind of value mod global
         because of the definition of u1 at line 1, characters 0-31.
|}]
[%%expect.type {|
|}]

type _z2 = w2 u1

[%%expect.type {|
type _z2 = w2 u1
|}]

type _z3 = w1 u2

[%%expect.type {|
type _z3 = w1 u2
|}]

type _z4 = w2 u2

[%%expect.type {|
type _z4 = w2 u2
|}]
