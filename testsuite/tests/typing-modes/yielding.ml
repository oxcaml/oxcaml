(* TEST
 flags = "-w -220";
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

(* Some tests below use deliberately redundant modifiers; silence the warning. *)
[@@@warning "-211"]
[%%expect.type {|
|}]

(* CR dkalinichenko: allow [yielding] at toplevel? *)
let my_effect : (unit -> unit) @ yielding = print_endline "Hello, world!"
[%%expect.error {|
Line 1, characters 44-73:
1 | let my_effect : (unit -> unit) @ yielding = print_endline "Hello, world!"
                                                ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This expression has type "unit" but an expression was expected of type
         "unit -> unit"
       Hint: Did you forget to wrap the expression using "fun () ->"?
|}]
[%%expect.type {|
|}]

let storage = ref ""

let with_effect : ((string -> unit) @ local yielding -> 'a) -> 'a =
  fun f -> f ((:=) storage)

[%%expect.type {|
val storage : string ref
val with_effect : ((string -> unit) @ local -> 'a) -> 'a
|}]

let () = with_effect (fun k -> k "Hello, world!")

let _ = !storage

[%%expect.type {|
- : string
|}]

let run_yielding : (string -> unit) @ local yielding -> unit = fun f -> f "my string"

let () = with_effect (fun k -> run_yielding k)

let _ = !storage

[%%expect.type {|
val run_yielding : (string -> unit) @ local -> unit
- : string
|}]

let run_unyielding : (string -> unit) @ local unyielding -> unit = fun f -> f "another string"

let () = with_effect (fun k -> run_unyielding k)

[%%expect.error {|
Line 3, characters 46-47:
3 | let () = with_effect (fun k -> run_unyielding k)
                                                  ^
Error: This value is "yielding" but is expected to be "unyielding".
|}]
[%%expect.type {|
val run_unyielding : (string -> unit) @ local unyielding -> unit
|}]

let run_default : (string -> unit) @ local -> unit = fun f -> f "some string"

let () = with_effect (fun k -> run_default k)

[%%expect.type {|
val run_default : (string -> unit) @ local -> unit
|}]

(* A closure over a [yielding] value must be [yielding]. *)

let () = with_effect (fun k ->
  let closure @ local unyielding = fun () -> k () in
  run_unyielding k)

[%%expect.error {|
Line 2, characters 45-46:
2 |   let closure @ local unyielding = fun () -> k () in
                                                 ^
Error: The value "k" is "yielding"
       but is expected to be "unyielding"
         because it is used inside the function at line 2, characters 35-49
         which is expected to be "unyielding".
|}]
[%%expect.warn {|
Line 2, characters 6-13:
2 |   let closure @ local unyielding = fun () -> k () in
          ^^^^^^^
Warning 26 [unused-var]: unused variable "closure".
|}]
[%%expect.type {|
|}]


type 'a t1 = Mk1 of 'a @@ global

type 'a t2 = Mk2 of 'a @@ global yielding

type 'a t3 = Mk3 of 'a @@ unyielding

type 'a t4 = Mk4 of 'a @@ yielding

let with_global_effect : ((string -> unit) @ yielding -> 'a) -> 'a =
  fun f -> f ((:=) storage)

[%%expect.type {|
type 'a t1 = Mk1 of 'a @@ global
type 'a t2 = Mk2 of 'a @@ global yielding
type 'a t3 = Mk3 of 'a @@ unyielding
type 'a t4 = Mk4 of 'a
val with_global_effect : ((string -> unit) @ yielding -> 'a) -> 'a
|}]

(* [global] modality implies [unyielding]. *)
let _ = with_global_effect (fun k -> let _ = Mk1 k in ())

[%%expect.error {|
Line 1, characters 49-50:
1 | let _ = with_global_effect (fun k -> let _ = Mk1 k in ())
                                                     ^
Error: This value is "yielding"
       but is expected to be "unyielding"
         because it is contained (via constructor "Mk1") (with some modality) in the value at line 1, characters 45-50.
|}]
[%%expect.type {|
|}]

(* [global yielding] works: *)
let _ = with_global_effect (fun k -> let _ = Mk2 k in ())

[%%expect.type {|
- : unit
|}]

(* [unyielding] and [yielding] modalities: *)
let _ = with_global_effect (fun k -> let _ = Mk3 k in ())

[%%expect.error {|
Line 1, characters 49-50:
1 | let _ = with_global_effect (fun k -> let _ = Mk3 k in ())
                                                     ^
Error: This value is "yielding"
       but is expected to be "unyielding"
         because it is contained (via constructor "Mk3") (with some modality) in the value at line 1, characters 45-50.
|}]
[%%expect.type {|
|}]

let _ = with_global_effect (fun k -> let _ = Mk4 k in ())

[%%expect.type {|
- : unit
|}]

(* Externals and [yielding]: *)

external ok_yielding : 'a @ local -> unit = "%ignore"

let _ = ok_yielding 4

let _ = ok_yielding (stack_ (Some "local string"))

let _ = with_global_effect (fun k -> ok_yielding k)

[%%expect.type {|
external ok_yielding : 'a @ local -> unit = "%ignore"
- : unit
- : unit
- : unit
|}]

external requires_unyielding : 'a @ local unyielding -> unit = "%ignore"

let _ = requires_unyielding 4

let _ = requires_unyielding (stack_ (Some "local string"))

let _ = with_global_effect (fun k -> requires_unyielding k)

[%%expect.error {|
Line 7, characters 57-58:
7 | let _ = with_global_effect (fun k -> requires_unyielding k)
                                                             ^
Error: This value is "yielding" but is expected to be "unyielding".
|}]
[%%expect.type {|
external requires_unyielding : 'a @ local unyielding -> unit = "%ignore"
- : unit
- : unit
|}]

external returns_unyielding : 'a -> 'a @ local unyielding = "%identity"

let _ = requires_unyielding (returns_unyielding "some string")

[%%expect.type {|
external returns_unyielding : 'a -> 'a @ local unyielding = "%identity"
- : unit
|}]

(* [@local_opt] and [yielding]: *)

external id : ('a[@local_opt]) -> ('a[@local_opt]) = "%identity"

let f1 x = id x
let f2 (x @ local) = exclave_ id x
let f3 (x @ yielding) = id x
let f4 (x @ local unyielding) = exclave_ id x

[%%expect.type {|
external id : ('a [@local_opt]) -> ('a [@local_opt]) = "%identity"
val f1 : 'a -> 'a
val f2 : 'a @ local -> 'a @ local
val f3 : 'a @ yielding -> 'a @ yielding
val f4 : 'a @ local unyielding -> 'a @ local
|}]

(* Test [instance_prim] + mixed mode annots. *)
external requires_unyielding : 'a @ local unyielding -> (unit [@local_opt]) = "%ignore"

let f1 x = requires_unyielding x
[%%expect.type {|
external requires_unyielding : 'a @ local unyielding -> (unit [@local_opt])
  = "%ignore"
val f1 : 'a -> unit
|}]

let f2 (x @ local) = exclave_ requires_unyielding x

[%%expect.type {|
val f2 : 'a @ local unyielding -> unit @ local
|}]

let f3 (x @ yielding) = requires_unyielding x
[%%expect.error {|
Line 1, characters 44-45:
1 | let f3 (x @ yielding) = requires_unyielding x
                                                ^
Error: This value is "yielding" but is expected to be "unyielding".
|}]
[%%expect.type {|
|}]

let f4 (x @ local unyielding) = exclave_ requires_unyielding x
[%%expect.type {|
val f4 : 'a @ local unyielding -> unit @ local
|}]

(* [@local_opt] overrides annotations. *)
external overridden: ('a[@local_opt]) @ local unyielding -> unit = "%ignore"

let succeeds (x @ local) = overridden x
[%%expect.type {|
external overridden : ('a [@local_opt]) @ local unyielding -> unit
  = "%ignore"
val succeeds : 'a @ local -> unit
|}]

(* [mod global] implies [mod unyielding] by default. *)

type ('a : value mod global) u1

type ('a : value mod global yielding) u2

type w1 : value mod global yielding

type w2 : value mod global unyielding

[%%expect.warn {|
Line 7, characters 27-37:
7 | type w2 : value mod global unyielding
                               ^^^^^^^^^^
Warning 211 [redundant-modifier]: This modifier is redundant
  because it is implied by "global".
|}]
[%%expect.type {|
type ('a : value mod global) u1
type ('a : value mod global yielding) u2
type w1 : value mod global yielding
type w2 : value mod global
|}]

type _z1 = w1 u1

[%%expect.error {|
Line 1, characters 11-13:
1 | type _z1 = w1 u1
               ^^
Error: This type "w1" should be an instance of type "('a : value mod global)"
       The kind of w1 is value mod global yielding
         because of the definition of w1 at line 5, characters 0-35.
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
