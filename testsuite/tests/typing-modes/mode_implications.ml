(* TEST
 flags = "-w -220";
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

external use_local : 'a @ local -> unit = "%ignore"

external requires_unyielding : 'a @ local unyielding -> unit
  = "%ignore"

external requires_uncontended : 'a @ uncontended immutable -> unit
  = "%ignore"
external requires_portable : 'a @ portable -> unit = "%ignore"

module type Runnable = sig val run : unit -> unit end
[%%expect.type {|
external use_local : 'a @ local -> unit = "%ignore"
external requires_unyielding : 'a @ local unyielding -> unit = "%ignore"
external requires_uncontended : 'a @ immutable uncontended -> unit
  = "%ignore"
external requires_portable : 'a @ portable -> unit = "%ignore"
module type Runnable = sig val run : unit -> unit end
|}]

(* Part 1: fixed mode positions. *)

let arrow_arg_local : (unit -> unit) @ local -> unit =
  fun g -> requires_unyielding g
[%%expect.error {|
Line 2, characters 31-32:
2 |   fun g -> requires_unyielding g
                                   ^
Error: This value is "yielding" but is expected to be "unyielding".
|}]
[%%expect.type {|
|}]

module Arrow_ret_local : sig
  val f : int -> (unit -> int) @ local
end = struct
  let f x = fun () -> x
end
[%%expect.type {|
module Arrow_ret_local : sig val f : int -> (unit -> int) @ local end
|}]

let use_arrow_ret_local () =
  let r = Arrow_ret_local.f 3 in
  requires_unyielding r
[%%expect.error {|
Line 3, characters 22-23:
3 |   requires_unyielding r
                          ^
Error: This value is "yielding" but is expected to be "unyielding".
|}]
[%%expect.type {|
|}]

module Arrow_eq : sig
  val f : 'a @ local yielding -> unit
end = struct
  let f : 'a @ local -> unit = fun _ -> ()
end
[%%expect.type {|
module Arrow_eq : sig val f : 'a @ local -> unit end
|}]

let _ = (requires_unyielding : (string -> unit) @ local -> unit)
[%%expect.error {|
Line 1, characters 9-28:
1 | let _ = (requires_unyielding : (string -> unit) @ local -> unit)
             ^^^^^^^^^^^^^^^^^^^
Error: The value "requires_unyielding" has type "'a @ local unyielding -> unit"
       but an expression was expected of type
         "(string -> unit) @ local -> unit"
|}]
[%%expect.type {|
|}]

let storage = ref ""

let with_effect : ((string -> unit) @ local yielding -> 'a) -> 'a =
  fun f -> f ((:=) storage)

let run_default : (string -> unit) @ local -> unit =
  fun f -> f "some string"

let () = with_effect (fun k -> run_default k)

let _ = !storage
[%%expect.type {|
val storage : string ref
val with_effect : ((string -> unit) @ local -> 'a) -> 'a
val run_default : (string -> unit) @ local -> unit
- : string
|}]

let arrow_arg_read : 'a ref @ read -> unit =
  fun x -> requires_uncontended x
[%%expect.error {|
Line 2, characters 32-33:
2 |   fun x -> requires_uncontended x
                                    ^
Error: This value is "shared" but is expected to be "uncontended".
|}]
[%%expect.type {|
|}]

module Arrow_ret_read : sig
  val peek : 'a ref -> 'a @ read
end = struct
  let peek r = r.contents
end
[%%expect.type {|
module Arrow_ret_read : sig val peek : 'a ref -> 'a @ read end
|}]

let () = requires_uncontended (Arrow_ret_read.peek (ref (ref 0)))
[%%expect.error {|
Line 1, characters 30-65:
1 | let () = requires_uncontended (Arrow_ret_read.peek (ref (ref 0)))
                                  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This value is "shared" but is expected to be "uncontended".
|}]
[%%expect.type {|
|}]

let arrow_arg_reading : (unit -> unit) @ reading -> unit =
  fun f -> requires_portable f
[%%expect.error {|
Line 2, characters 29-30:
2 |   fun f -> requires_portable f
                                 ^
Error: This value is "shareable" but is expected to be "portable".
|}]
[%%expect.type {|
|}]

let take_reading : (unit -> unit) @ reading -> unit = fun f -> f ()

let pass_nonportable_to_reading () =
  let np @ nonportable = fun () -> () in
  take_reading np
[%%expect.error {|
Line 5, characters 15-17:
5 |   take_reading np
                   ^^
Error: This value is "nonportable" but is expected to be "shareable".
|}]
[%%expect.type {|
val take_reading : (unit -> unit) @ reading -> unit
|}]

module rec Rec_annotated : Runnable @ stateless = struct
  let run () = ()
end

let () = requires_portable (module Rec_annotated : Runnable)
[%%expect.type {|
module rec Rec_annotated : Runnable
|}]

module rec Rec_plain : Runnable = struct
  let run () = ()
end

let () = requires_portable (module Rec_plain : Runnable)
[%%expect.error {|
Line 5, characters 27-56:
5 | let () = requires_portable (module Rec_plain : Runnable)
                               ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This value is "nonportable" but is expected to be "portable".
|}]
[%%expect.type {|
module rec Rec_plain : Runnable
|}]

(* Part 2: flexible sites. *)

let param_local_unconstrained (x @ local) = ()
[%%expect.type {|
val param_local_unconstrained : 'a @ local -> unit
|}]

let param_local_unyielding (x @ local) = requires_unyielding x
[%%expect.type {|
val param_local_unyielding : 'a @ local unyielding -> unit
|}]

let param_explicit_yielding (x @ local yielding) = requires_unyielding x
[%%expect.error {|
Line 1, characters 71-72:
1 | let param_explicit_yielding (x @ local yielding) = requires_unyielding x
                                                                           ^
Error: This value is "yielding" but is expected to be "unyielding".
|}]
[%%expect.type {|
|}]

let let_local_unyielding () =
  let g @ local = fun () -> () in
  requires_unyielding g
[%%expect.type {|
val let_local_unyielding : unit -> unit
|}]

let let_local_still_escapes () =
  let g @ local = fun () -> () in
  g
[%%expect.error {|
Line 3, characters 2-3:
3 |   g
      ^
Error: This value is "local"
       but is expected to be "local" to the parent region or "global"
         because it is a function return value.
         Hint: Use exclave_ to return a local value.
|}]
[%%expect.type {|
|}]

let constraint_mode_only () =
  let g = fun () -> () in
  requires_unyielding (g : _ @ local)
[%%expect.type {|
val constraint_mode_only : unit -> unit
|}]

let constraint_type_and_mode () =
  let g = fun () -> () in
  requires_unyielding (g : (unit -> unit) @ local)
[%%expect.type {|
val constraint_type_and_mode : unit -> unit
|}]

let constraint_type_only () =
  let g = fun () -> () in
  requires_unyielding (g : unit -> unit)
[%%expect.type {|
val constraint_type_only : unit -> unit
|}]

let param_type_and_mode (x : ('a -> 'a) @ local) = requires_unyielding x
[%%expect.type {|
val param_type_and_mode : ('a : any). ('a -> 'a) @ local unyielding -> unit
|}]

let param_read_unconstrained (_x @ read) = ()
[%%expect.type {|
val param_read_unconstrained : 'a @ read -> unit
|}]

let param_read_uncontended (x @ read) = requires_uncontended x
[%%expect.type {|
val param_read_uncontended : 'a @ read uncontended -> unit
|}]

let param_reading_unconstrained (f @ reading) = f ()
[%%expect.type {|
val param_reading_unconstrained : (unit -> 'a) @ reading -> 'a
|}]

let param_reading_portable (f @ reading) = requires_portable f
[%%expect.type {|
val param_reading_portable : 'a @ reading portable -> unit
|}]

let ret_local_unconstrained x : _ @ local = fun () -> x
[%%expect.type {|
val ret_local_unconstrained : 'a -> (unit -> 'a) @ local
|}]

module Ret_local_constrained = struct
  let f x : _ @ local = fun () -> x

  let use () =
    let r = f 3 in
    requires_unyielding r
end
[%%expect.type {|
module Ret_local_constrained :
  sig
    val f : 'a -> (unit -> 'a) @ local unyielding
    val use : unit -> unit
  end
|}]

let get (x @ read uncontended) = x.contents
[%%expect.type {|
val get : 'a ref @ read uncontended -> 'a @ read uncontended
|}]

let () = requires_uncontended (get { contents = ref 0 })
[%%expect.type {|
|}]

let ret_read (x @ read uncontended) : _ @ read = x.contents
[%%expect.type {|
val ret_read : 'a ref @ read uncontended -> 'a @ read uncontended
|}]

let () = requires_uncontended (ret_read { contents = ref 0 })
[%%expect.type {|
|}]

let ret_write (x @ write uncontended) : _ @ write = x
[%%expect.type {|
val ret_write : 'a @ write uncontended -> 'a @ write uncontended
|}]

let infer_arg_visibility x = param_read_unconstrained x
[%%expect.type {|
val infer_arg_visibility : 'a @ read -> unit
|}]

let call_at_read (y @ read) = infer_arg_visibility y
[%%expect.type {|
val call_at_read : 'a @ read -> unit
|}]

module Sig_forces_unyielding : sig
  val f : 'a @ local unyielding -> 'b @ local unyielding -> unit
end = struct
  let f (x @ local) (y @ local) = use_local x; use_local y
end
[%%expect.type {|
module Sig_forces_unyielding :
  sig val f : 'a @ local unyielding -> 'b @ local unyielding -> unit end
|}]

let coerce_stateless (g @ stateless nonportable) =
  let module M =
    (struct let run () = g () end : Runnable @ stateless)
  in
  M.run ()
[%%expect.type {|
val coerce_stateless : (unit -> unit) @ stateless nonportable -> unit
|}]

let annotate_stateless (g @ stateless nonportable) =
  let module M = (struct let run () = g () end @ stateless) in
  M.run ()
[%%expect.type {|
val annotate_stateless : (unit -> 'a) @ stateless nonportable -> 'a
|}]

let coerce_explicit (g @ stateless nonportable) =
  let module M =
    (struct let run () = g () end : Runnable @ stateless nonportable)
  in
  M.run ()
[%%expect.type {|
val coerce_explicit : (unit -> unit) @ stateless nonportable -> unit
|}]

let ho_yielding (g : _ @ local unyielding -> unit) =
  fun (x @ local) -> g x
[%%expect.type {|
val ho_yielding :
  ('a @ local unyielding -> unit) -> 'a @ local unyielding -> unit
|}]

let ho_uncontended (g : _ @ uncontended immutable -> unit) =
  fun (x @ read) -> g x
[%%expect.type {|
val ho_uncontended :
  ('a @ immutable uncontended -> unit) -> 'a @ read uncontended -> unit
|}]

let ho_pass (x @ local) f = f x
[%%expect.type {|
val ho_pass : 'a @ local -> ('a @ local -> 'b) -> 'b
|}]

let curried (x @ local) (y @ local) =
  requires_unyielding y;
  use_local x
[%%expect.type {|
val curried : 'a @ local -> 'b @ local unyielding -> unit
|}]

(* Misc tests *)

external use_local_unyielding : 'a @ local unyielding -> unit = "%ignore"
[%%expect.type {|
external use_local_unyielding : 'a @ local unyielding -> unit = "%ignore"
|}]

module Sig_forces_yielding : sig
  val f : 'a @ local -> 'b @ local -> unit
end = struct
  let f x y = use_local_unyielding x; use_local_unyielding y
end
[%%expect.error {|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   let f x y = use_local_unyielding x; use_local_unyielding y
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig val f : 'a -> 'b @ local unyielding -> unit end
       is not included in
         sig val f : 'a @ local -> 'b @ local -> unit end
       Values do not match:
         val f : 'a -> 'b @ local unyielding -> unit
       is not included in
         val f : 'a @ local -> 'b @ local -> unit
       The type "'a -> 'b @ local unyielding -> unit"
       is not compatible with the type "'a @ local -> 'b @ local -> unit"
       Type "'b @ local unyielding -> unit" is not compatible with type
         "'b @ local -> unit"
       The argument mode was expected to be "unyielding" but is "yielding"
|}]
[%%expect.type {|
|}]

module Zap_before = struct
  module M = struct
    let f x : _ @ local = fun () -> x
  end

  let () = let r = M.f 1 in requires_unyielding r
end
[%%expect.type {|
module Zap_before :
  sig module M : sig val f : 'a -> (unit -> 'a) @ local unyielding end end
|}]

(* [module type of] forces the variables. *)

module Zap_after = struct
  module M = struct
    let f x : _ @ local = fun () -> x
  end

  module type S = module type of M

  let () = let r = M.f 1 in requires_unyielding r
end
[%%expect.error {|
Line 8, characters 48-49:
8 |   let () = let r = M.f 1 in requires_unyielding r
                                                    ^
Error: This value is "yielding" but is expected to be "unyielding".
|}]
[%%expect.type {|
|}]

module Self = struct
  let f (x @ local) = use_local_unyielding x
  let g x : _ @ local = fun () -> x
end

module Self_check : module type of Self = Self
[%%expect.type {|
module Self :
  sig
    val f : 'a @ local unyielding -> unit
    val g : 'a -> (unit -> 'a) @ local @@ stateless
  end
module Self_check :
  sig
    val f : 'a @ local unyielding -> unit
    val g : 'a -> (unit -> 'a) @ local @@ stateless
  end
|}]

module Functor_arg_stateless (M : Runnable @ stateless) = struct
  let () = requires_portable M.run
end
[%%expect.type {|
module Functor_arg_stateless : functor (M : Runnable @ stateless) -> sig end
|}]

module Functor_arg_unused (M : Runnable @ stateless) = struct end

module Stateless_nonportable : Runnable @ stateless nonportable = struct
  let run () = ()
end

module _ = Functor_arg_unused (Stateless_nonportable)
[%%expect.error {|
Line 7, characters 11-53:
7 | module _ = Functor_arg_unused (Stateless_nonportable)
               ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Modules do not match: sig val run : unit -> unit end @ nonportable
     is not included in Runnable @ portable
     Values do not match:
       val run : unit -> unit (* in a structure at nonportable *)
     is not included in
       val run : unit -> unit (* in a structure at portable *)
     The first is "nonportable"
     but the second is "portable".
|}]
[%%expect.type {|
module Functor_arg_unused : functor (M : Runnable @ stateless) -> sig end
module Stateless_nonportable : Runnable
|}]

module Functor_ret_stateless : sig end -> Runnable @ stateless =
  functor (M : sig end) -> struct
    let run () = ()
  end

module Functor_ret_applied = Functor_ret_stateless (struct end)

let () = requires_portable Functor_ret_applied.run
[%%expect.type {|
module Functor_ret_stateless : sig end -> Runnable @ stateless
module Functor_ret_applied : Runnable
|}]

let partial_app_arg_local (g1 : (int @ local -> int -> unit)) =
  let _ = requires_unyielding (g1 1) in ()
[%%expect.error {|
Line 2, characters 30-36:
2 |   let _ = requires_unyielding (g1 1) in ()
                                  ^^^^^^
Error: This value is "yielding" but is expected to be "unyielding".
|}]
[%%expect.type {|
|}]

let partial_app_fn_local (g2 : (int -> int -> unit) @ local) =
  let _ = requires_unyielding (g2 1) in ()
[%%expect.error {|
Line 2, characters 30-36:
2 |   let _ = requires_unyielding (g2 1) in ()
                                  ^^^^^^
Error: This value is "yielding" but is expected to be "unyielding".
|}]
[%%expect.type {|
|}]

(* Middle comonadic modes infer the best implied mode for the position. *)

let zap_arg_read (x @ read) = ()
[%%expect.type {|
val zap_arg_read : 'a @ read -> unit
|}]

let zap_ret_read x : _ @ read = ()
[%%expect.type {|
val zap_ret_read : 'a -> unit @ read uncontended
|}]

module Zap_clamp_accepts_shared = struct
  module M = struct
    let f (x @ read) = ()
  end

  module type S = module type of M

  let g (y @ read shared) = M.f y
end
[%%expect.type {|
module Zap_clamp_accepts_shared :
  sig
    module M : sig val f : 'a @ read -> unit @@ stateless end
    module type S = sig val f : 'a @ read -> unit @@ stateless end
    val g : 'a @ read -> unit
  end
|}]
