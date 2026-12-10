(* TEST
   oxpect;
*)

(* [exn] currently crosses portability and contention.

   To make it safe, exception constructors under a portable lock:
   - Require their fields cross contention and be at portable during creation
   - Require their fields cross portability and mark as contended during pattern-matching

   This can be modeled as each exception constructor being contained in
   the original capsule it was defined in. Creating/destroying instances
   of that constructor moves its arguments across capsule boundaries.
*)

exception Nonportable of (unit -> unit)
exception Portable of unit
exception Portable' of (unit -> unit) @@ portable

[%%expect.type {|
exception Portable' of (unit -> unit) @@ portable
|}]

let x : exn = Nonportable (fun x -> x)
[%%expect.type {|
val x : exn
|}]

let (foo @ portable) () =
    match x with
    | Nonportable g -> g ()
    | _ -> ()
[%%expect.error {|
File "_", line 2, characters 6-17:
Error: This value is nonportable but is expected to be portable.
Hint: All arguments of the constructor Nonportable
must cross this axis to use it in this position.
|}]
[%%expect.type {|
|}]

let (foo @ portable) () =
    match x with
    | Portable g -> ()
    | _ -> ()
[%%expect.type {|
val foo : unit -> unit
|}]

let (foo @ portable) () =
    match x with
    | Portable' g -> ()
    | _ -> ()
[%%expect.type {|
val foo : unit -> unit
|}]

let (foo @ portable) g =
    raise (Nonportable g)
[%%expect.type {|
val foo : (unit -> unit) @ portable -> 'a
|}]

let (foo @ portable) (g @ nonportable) =
    raise (Nonportable g)
[%%expect.error {|
File "_", line 1, characters 23-24:
Error: This value is nonportable
       but is expected to be portable
         because it is contained (via constructor Nonportable) in the value at file "<phrase_8>", line 1, characters 10-25
         which is expected to be portable.
|}]
[%%expect.type {|
|}]

let (foo @ portable) () =
    raise (Portable ())
[%%expect.type {|
val foo : unit -> 'a
|}]

let (foo @ portable) () =
    raise (Portable' (fun () -> ()))
[%%expect.type {|
val foo : unit -> 'a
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
[%%expect.type {|
|}]

(* Rebinding with crossing types succeeds. *)

exception Crossing of int list
[%%expect.type {|
exception Crossing of int list
|}]

let (cross @ portable) () =
    let module M = struct
        exception Crossing' = Crossing
    end in
    raise (M.Crossing' [3; 4; 5])
[%%expect.type {|
val cross : unit -> 'a
|}]

(* CR modes: accepting this requires [coportable]. *)
exception SemiPortable of string * (unit -> unit)

let (foo @ portable) () =
    try () with
    SemiPortable (s, _) -> print_endline s
[%%expect.error {|
File "_", line 2, characters 4-16:
Error: This value is nonportable but is expected to be portable.
Hint: All arguments of the constructor SemiPortable
must cross this axis to use it in this position.
|}]
[%%expect.type {|
|}]

exception Uncontended of unit
exception Uncontended' of int ref @@ contended
exception Contended of int ref
[%%expect.type {|
exception Contended of int ref
|}]

let (foo @ portable) () =
    match x with
    | Uncontended () -> ()
    | _ -> ()
[%%expect.type {|
val foo : unit -> unit
|}]

let (foo @ portable) () =
    match x with
    | Uncontended' _ -> ()
    | _ -> ()
[%%expect.type {|
val foo : unit -> unit
|}]

let (foo @ portable) () =
    match x with
    | Contended _ -> ()
    | _ -> ()
[%%expect.type {|
val foo : unit -> unit
|}]

let (foo @ portable) () =
    match x with
    | Contended r -> r := 4
    | _ -> ()
[%%expect.error {|
File "_", line 2, characters 21-22:
Error: This value is contended
         because it is used inside the function at file "<phrase_22>", lines 1-3, characters 21-13
         which is expected to be portable.
       However, the highlighted expression is expected to be uncontended.
|}]
[%%expect.type {|
|}]

let (foo @ portable) () =
    raise (Uncontended ())
[%%expect.type {|
val foo : unit -> 'a
|}]

let (foo @ portable) () =
    raise (Uncontended' (ref 42))
[%%expect.type {|
val foo : unit -> 'a
|}]

let (foo @ portable) () =
    raise (Contended (ref 42))
[%%expect.error {|
File "_", line 1, characters 11-20:
Error: This value is contended
         because it is used inside the function at file "<phrase_25>", line 1, characters 21-30
         which is expected to be portable.
       However, the highlighted expression is expected to be uncontended.
Hint: All arguments of the constructor Contended
must cross this axis to use it in this position.
|}]
[%%expect.type {|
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
[%%expect.type {|
|}]

let (bar @ portable) () =
    let module M = struct
        exception Uncontended'' = Uncontended
    end in
    raise (M.Uncontended'' ())
[%%expect.type {|
val bar : unit -> 'a
|}]

(* statefulness axis *)

external raise : exn -> 'a @@ stateless = "%raise"

exception StatefulFun of (unit -> unit)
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
[%%expect.type {|
|}]

let (foo @ stateless) f =
    try f () with
    | StatelessFun g -> g ()
    | _ -> ()
[%%expect.type {|
val foo : (unit -> unit) -> unit
|}]

let (foo @ stateless) () =
    raise (StatelessFun (fun () -> ()))
[%%expect.type {|
val foo : unit -> 'a
|}]

let (foo @ stateless) () =
    raise (StatefulFun (fun () -> ()))
[%%expect.type {|
val foo : unit -> 'a
|}]

let (foo @ stateless) () =
    let x = {contents = 0} in
    raise (StatefulFun (fun () -> x.contents <- 1))
[%%expect.error {|
File "_", line 2, characters 34-35:
Error: This value is immutable
         because it is used inside the function at file "<phrase_35>", line 2, characters 23-50
         which is expected to be stateless
         because it is contained (via constructor StatefulFun) in the value at file "<phrase_35>", line 2, characters 10-51
         which is expected to be stateless.
       However, the highlighted expression is expected to be write or read_write
         because its mutable field contents is being written.
|}]
[%%expect.type {|
|}]

let (foo @ stateless) () =
    let x = {contents = 0} in
    let g () = x.contents <- 1 in
    raise (StatefulFun g)
[%%expect.error {|
File "_", line 3, characters 23-24:
Error: This value is writing
         because it contains a usage (of the value x at file "<phrase_36>", line 2, characters 15-16)
         which is expected to be write or read_write
         because its mutable field contents is being written.
       However, the highlighted expression is expected to be stateless
         because it is contained (via constructor StatefulFun) in the value at file "<phrase_36>", line 3, characters 10-25
         which is expected to be stateless.
|}]
[%%expect.type {|
|}]

(* visibility axis *)

exception ReadWriteRef of int ref
exception ImmutableRef of int ref @@ immutable
[%%expect.type {|
exception ImmutableRef of int ref @@ immutable
|}]

let (foo @ stateless) f =
    try f () with
    | ReadWriteRef _ -> ()
    | _ -> ()
[%%expect.type {|
val foo : (unit -> unit) -> unit
|}]

let (foo @ stateless) f =
    try f () with
    | ReadWriteRef r -> r.contents <- 1
    | _ -> ()
[%%expect.error {|
File "_", line 2, characters 24-25:
Error: This value is immutable
         because it is used inside the function at file "<phrase_40>", lines 1-3, characters 22-13
         which is expected to be stateless.
       However, the highlighted expression is expected to be write or read_write
         because its mutable field contents is being written.
|}]
[%%expect.type {|
|}]

let (foo @ stateless) f =
    try f () with
    | ImmutableRef r -> r.contents <- 1
    | _ -> ()
[%%expect.error {|
File "_", line 2, characters 24-25:
Error: This value is immutable
         because it is contained (via constructor ImmutableRef) (with some modality) in the value at file "<phrase_41>", line 2, characters 6-20.
       However, the highlighted expression is expected to be write or read_write
         because its mutable field contents is being written.
|}]
[%%expect.type {|
|}]

let (foo @ stateless) () =
    raise (ReadWriteRef {contents = 0})
[%%expect.error {|
File "_", line 1, characters 11-23:
Error: This value is immutable
         because it is used inside the function at file "<phrase_42>", line 1, characters 22-39
         which is expected to be stateless.
       However, the highlighted expression is expected to be read_write.
Hint: All arguments of the constructor ReadWriteRef
must cross this axis to use it in this position.
|}]
[%%expect.type {|
|}]

let (foo @ stateless) () =
    raise (ImmutableRef {contents = 0})
[%%expect.type {|
val foo : unit -> 'a
|}]


(* other extensible types are not affected *)
type t = ..

type t += Foo of int

let x : t = Foo 42

let (foo @ portable) () =
    ignore (x : _ @ portable)

[%%expect.error {|
File "_", line 1, characters 12-13:
Error: This value is contended
         because it is used inside the function at file "<phrase_47>", line 1, characters 21-29
         which is expected to be portable.
       However, the highlighted expression is expected to be uncontended.
|}]
[%%expect.type {|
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

let (foo @ portable) () =
    let module M = (val make_s.portable ()) in
    raise (M.Exn (ref "foo"))

[%%expect.type {|
val foo : unit -> 'a
|}]

let (bar @ portable) f =
    let module M = (val make_s.portable ()) in
    try f () with
    | M.Exn r -> !r
    | _ -> "other exception"

[%%expect.type {|
val bar : (unit -> string) -> string
|}]

let _ = bar foo

[%%expect.type {|
- : string
|}]

(* Regression test for internal ticket 6242. *)

exception R of int ref

let r = ref 42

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
         because it contains a usage (of the constructor R at file "<phrase_55>", line 4, characters 16-17)
         which is expected to be uncontended.
       However, the second is portable.
       File "<phrase_55>", line 1, characters 2-24: Expected declaration
       File "<phrase_55>", line 4, characters 6-10: Actual declaration
|}]
[%%expect.type {|
|}]
