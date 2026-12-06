(* TEST
   oxpect;
*)

(* From testsuite/tests/typing-modes/exn.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(* [exn] currently crosses portability and contention.

   To make it safe, exception constructors under a portable lock:
   - Require their fields cross contention and be at portable during creation
   - Require their fields cross portability and mark as contended during pattern-matching

   This can be modeled as each exception constructor being contained in
   the original capsule it was defined in. Creating/destroying instances
   of that constructor moves its arguments across capsule boundaries.
*)
exception Nonportable of (unit -> unit)
[%%expect.type {|
exception Nonportable of (unit -> unit)
|}]
exception Portable of unit
[%%expect.type {|
exception Portable of unit
|}]
exception Portable' of (unit -> unit) @@ portable
[%%expect.type {|
exception Portable' of (unit -> unit) @@ portable
|}]

(* rebinding counts as usage *)
let (foo @ portable) () =
    let module M = struct
        exception Nonportable' = Nonportable
    end in
    ()
[%%expect.error {|
File "_", line 2, characters 33-44:
Error: This constructor is at mode nonportable, but expected to be at mode portable.
Hint: all argument types must mode-cross for rebinding to succeed.
|}]

(* CR modes: accepting this requires [coportable]. *)
exception SemiPortable of string * (unit -> unit)
[%%expect.type {|
exception SemiPortable of string * (unit -> unit)
|}]

let (foo @ portable) () =
    try () with
    SemiPortable (s, _) -> print_endline s
[%%expect.error {|
File "_", line 2, characters 4-16:
Error: This value is nonportable but is expected to be portable.
Hint: All arguments of the constructor SemiPortable
must cross this axis to use it in this position.
|}]

exception Uncontended of unit
[%%expect.type {|
exception Uncontended of unit
|}]
exception Uncontended' of int ref @@ contended
[%%expect.type {|
exception Uncontended' of int ref @@ contended
|}]
exception Contended of int ref
[%%expect.type {|
exception Contended of int ref
|}]

let (foo @ portable) () =
    raise (Contended (ref 42))
[%%expect.error {|
File "_", line 1, characters 11-20:
Error: This value is contended
         because it is used inside the function at file "<phrase_9>", line 1, characters 21-30
         which is expected to be portable.
       However, the highlighted expression is expected to be uncontended.
Hint: All arguments of the constructor Contended
must cross this axis to use it in this position.
|}]

(* rebinding counts as usage *)
let (foo @ portable) () =
    let module M = struct
        exception Contended' = Contended
    end in
    ()
[%%expect.error {|
File "_", line 2, characters 31-40:
Error: This constructor is at mode contended, but expected to be at mode uncontended.
Hint: all argument types must mode-cross for rebinding to succeed.
|}]

(* statefulness axis *)
external raise : exn -> 'a @@ stateless = "%raise"
[%%expect.type {|
external raise : exn -> 'a = "%raise"
|}]

exception StatefulFun of (unit -> unit)
[%%expect.type {|
exception StatefulFun of (unit -> unit)
|}]
exception StatelessFun of (unit -> unit) @@ stateless
[%%expect.type {|
exception StatelessFun of (unit -> unit) @@ stateless
|}]

let (foo @ stateless) f =
    try f () with
    | StatefulFun g -> g ()
    | _ -> ()
[%%expect.error {|
File "_", line 2, characters 6-17:
Error: This value is stateful but is expected to be stateless.
Hint: All arguments of the constructor StatefulFun
must cross this axis to use it in this position.
|}]

let (foo @ stateless) () =
    raise (StatefulFun (fun () -> ()))
[%%expect.type {|
val foo : unit -> 'a
|}]

module type S = sig
    exception Exn of string ref
end
[%%expect.type {|
module type S = sig exception Exn of string ref end
|}]

(* CR dkalinichenko: fix. *)
let make_s : (unit -> (module S)) Modes.Portable.t =
    let module M = struct
        exception Exn of string ref
    end
    in
    { portable = fun () -> (module M : S) }
[%%expect.type {|
val make_s : (unit -> (module S)) Modes.Portable.t
|}]

(* Regression test for internal ticket 6242. *)
exception R of int ref
[%%expect.type {|
exception R of int ref
|}]

let r = ref 42
[%%expect.type {|
val r : int ref
|}]

module M : sig @@ portable
  val wrap : unit -> exn
  val unwrap : exn -> int ref
end = struct
  let wrap () = R r
  let unwrap = function
    | R r -> r
    | _ -> assert false
end
[%%expect.error {|
File "_", lines 3-8, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig val wrap : unit -> exn val unwrap : exn -> int ref end @ nonportable
       is not included in
         sig
           val wrap : unit -> exn @@ portable
           val unwrap : exn -> int ref @@ portable
         end @ nonportable
       Values do not match:
         val wrap : unit -> exn (* in a structure at nonportable *)
       is not included in
         val wrap : unit -> exn @@ portable (* in a structure at nonportable *)
       The first is nonportable
         because it contains a usage (of the constructor R at file "<phrase_20>", line 4, characters 16-17)
         which is expected to be uncontended.
       However, the second is portable.
       File "<phrase_20>", line 1, characters 2-24: Expected declaration
       File "<phrase_20>", line 4, characters 6-10: Actual declaration
|}]
