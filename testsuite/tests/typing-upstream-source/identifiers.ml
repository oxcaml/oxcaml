(* TEST
 readonly_files = "lib.mli lib.ml";
 setup-ocamlc.byte-build-env;
 flags = "-extension layout_poly_alpha";
 module = "lib.mli";
 ocamlc.byte;
 module = "lib.ml";
 ocamlc.byte;
 flags = "-extension-universe no_extensions -I ocamlc.byte ocamlc.byte/lib.cmo";
 expect;
*)

(* An identifier whose type has non-legacy modes is typed as its
   eta-expansion. *)

let add = Lib.add
[%%expect{|
val add : Lib.acc -> string -> unit = <fun>
|}]

let partial = Lib.add_sub (Lib.create ())
[%%expect{|
val partial : string -> int -> int -> unit = <fun>
|}]

let saved : (string -> unit) list ref = ref []
let () = saved := Lib.add (Lib.create ()) :: !saved
[%%expect{|
val saved : (string -> unit) list ref = {contents = []}
|}]

let apply (f : Lib.acc -> string -> unit) b = f b "x"
let () = apply Lib.add (Lib.create ())
[%%expect{|
val apply : (Lib.acc -> string -> unit) -> Lib.acc -> unit = <fun>
|}]

let iter b l = List.iter (Lib.add b) l
let piped b = "x" |> Lib.add b
[%%expect{|
val iter : Lib.acc -> string list -> unit = <fun>
val piped : Lib.acc -> unit = <fun>
|}]

let protect = Lib.protect
let find = Lib.find
let from = Lib.find ~from:1
[%%expect{|
val protect : finally:(unit -> unit) -> (unit -> 'a) -> 'a = <fun>
val find : ?from:int -> string -> char -> int = <fun>
val from : string -> char -> int = <fun>
|}]

let callback = Lib.callback
[%%expect{|
val callback : string -> int -> int = <fun>
|}]

(* The expansion does not report warning 16, which is about a function that
   the user did not write, whatever the attributes of the identifier say. A
   function that the user writes still does. *)

[@@@warning "@16"]

let optional_last = Lib.optional_last
[%%expect{|
val optional_last : y:string -> ?x:int -> int = <fun>
|}]

let turned_on = (Lib.optional_last [@warning "+16"])
[%%expect{|
val turned_on : y:string -> ?x:int -> int = <fun>
|}]

let written ~y ?(x = 0) = Lib.length y + x
[%%expect{|
Line 1, characters 17-18:
1 | let written ~y ?(x = 0) = Lib.length y + x
                     ^
Error (warning 16 [unerasable-optional-argument]): this optional argument cannot be erased.
|}]

[@@@warning "-16"]

let length = Lib.length
let atomic_add = Lib.atomic_add
[%%expect{|
val length : string -> int = <fun>
val atomic_add : int Atomic.t -> int -> unit = <fun>
|}]

(* The standard library is such a library. *)

let mem = List.memq
let puts = Buffer.add_string (Buffer.create 16)
[%%expect{|
val mem : 'a -> 'a list -> bool = <fun>
val puts : string -> unit = <fun>
|}]

(* Full applications are not expanded. *)

let full b = Lib.add b "x"
let here = Lib.here "x" 1
[%%expect{|
val full : Lib.acc -> unit = <fun>
val here : int = 4
|}]

(* An application that is not of the arguments of the expansion is expanded,
   even when there are as many. *)

let other_labels = Lib.labeled ~b:1 ~c:2
[%%expect{|
val other_labels : a:Lib.acc -> int = <fun>
|}]

(* The expansion stops where the value returns a function of its own. *)

let returns_function = Lib.returns_function
let applied_twice = Lib.returns_function 1 2
[%%expect{|
val returns_function : int -> int -> int = <fun>
val applied_twice : int = 3
|}]

(* A function applied to more arguments than it has parameters. *)

let over_applied = Lib.protect ~finally:(fun () -> ()) (fun () -> succ) 1
[%%expect{|
val over_applied : int = 2
|}]

(* A value that cannot be used at legacy modes keeps its type, and its
   errors. *)

let register = Lib.register
[%%expect{|
val register : (unit -> unit) @ portable -> unit = <fun>
|}]

let r = ref 0
let () = Lib.register (fun () -> incr r)
[%%expect{|
val r : int ref = {contents = 0}
Line 2, characters 38-39:
2 | let () = Lib.register (fun () -> incr r)
                                          ^
Error: This value is "contended"
         because it is used inside the function at line 2, characters 22-40
         which is expected to be "portable".
       However, the highlighted expression is expected to be "uncontended".
|}]

let returns_local = Lib.returns_local
[%%expect{|
val returns_local : string @ local -> string @ local = <fun>
|}]

let escape = ref (Lib.returns_local "x")
[%%expect{|
Line 1, characters 17-40:
1 | let escape = ref (Lib.returns_local "x")
                     ^^^^^^^^^^^^^^^^^^^^^^^
Error: This value is "local" but is expected to be "global".
|}]

(* So does a value with a parameter that is not a value, or with a
   polymorphic parameter. *)

let unboxed = Lib.unboxed
let polymorphic = Lib.polymorphic
[%%expect{|
val unboxed : string @ local -> float# -> int = <fun>
val polymorphic : ('a. 'a -> 'a) -> string @ local -> int -> int = <fun>
|}]

(* Alerts are reported where the value is used. *)

let old = Lib.old
[%%expect{|
Line 1, characters 10-17:
1 | let old = Lib.old
              ^^^^^^^
Alert deprecated: Lib.old
use [find]

val old : string -> int -> int = <fun>
|}]
