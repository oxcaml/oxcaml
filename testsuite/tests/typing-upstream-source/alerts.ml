(* TEST
 flags = "-upstream-source";
 expect;
*)

(* The alerts that OxCaml puts on functions of upstream's stdlib are off. *)

let register = Callback.register
let signal = Sys.signal
let spawn () = Domain.spawn (fun () -> ())
let perform = Effect.perform
[%%expect{|
val register : string -> 'a -> unit = <fun>
val signal : Sys.signal -> Sys.signal_behavior -> Sys.signal_behavior = <fun>
val spawn : unit -> unit Domain.t = <fun>
val perform : 'a Effect.t -> 'a = <fun>
|}]

(* Other alerts stay on. *)

let kprintf = Printf.kprintf
[%%expect{|
Line 1, characters 14-28:
1 | let kprintf = Printf.kprintf
                  ^^^^^^^^^^^^^^
Alert deprecated: Stdlib.Printf.kprintf
Use Printf.ksprintf instead.

val kprintf : (string -> 'a) -> ('b, unit, string, 'a) format4 -> 'b = <fun>
|}]

(* An alert can be turned on again. *)

[@@@alert "+unsafe_multidomain"]

let signal = Sys.signal
[%%expect{|
Line 3, characters 13-23:
3 | let signal = Sys.signal
                 ^^^^^^^^^^
Alert unsafe_multidomain: Stdlib.Sys.signal
Use [Sys.Safe.signal].

val signal : Sys.signal -> Sys.signal_behavior -> Sys.signal_behavior = <fun>
|}]
