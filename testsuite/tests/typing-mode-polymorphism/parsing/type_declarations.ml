(* TEST
 flags = "-extension unique -extension mode_polymorphism_alpha -extension mode_polymorphism_printing";
 expect;
*)

(*
 * This file tests parsing of polymorphic mode variables and bounds in
 * type declarations
*)

(* Mode variables are not yet supported in type declarations, classes and package types. *)

(* CR-someday mode-polymorphism: Support mode variables in type declarations
   with mode indexed types, and in classes with universal mode variables. *)

(* The following examples are always unsound and need to be rejected *)
module Record_leak = struct
  let stash : string ref option ref = ref None
  let leak (x : string ref) = stash := Some x; x

  type r = { f : string ref @ [< local] -> string ref @ [> global] }

  let r = { f = leak }

  let use (r : r) =
    let s @ local = ref "on the stack" in
    let _ = r.f s in
    ()

  let () = use r
end
[%%expect{|
Line 5, characters 30-39:
5 |   type r = { f : string ref @ [< local] -> string ref @ [> global] }
                                  ^^^^^^^^^
Error: Mode variables are not supported in this position.
|}]

module Gadt_leak = struct
  let stash : string ref option ref = ref None
  let leak (x : string ref) = stash := Some x; x

  type g = G : (string ref @ [< 'm] -> string ref @ [> 'm]) -> g

  let g = G leak

  let use (G f) =
    let s @ local = ref "on the stack" in
    let _ = f s in
    ()

  let () = use g
end
[%%expect{|
Line 5, characters 29-35:
5 |   type g = G : (string ref @ [< 'm] -> string ref @ [> 'm]) -> g
                                 ^^^^^^
Error: Mode variables are not supported in this position.
|}]

module Exn_leak = struct
  let stash : string ref option ref = ref None
  let leak (x : string ref) = stash := Some x; x

  exception E : (string ref @ [< 'm] -> string ref @ [> 'm]) -> exn

  let use = function
    | E f ->
      let s @ local = ref "on the stack" in
      let _ = f s in
      ()
    | _ -> ()

  let () = use (E leak)
end
[%%expect{|
Line 5, characters 30-36:
5 |   exception E : (string ref @ [< 'm] -> string ref @ [> 'm]) -> exn
                                  ^^^^^^
Error: Mode variables are not supported in this position.
|}]

module Constraint_leak = struct
  let stash : string ref option ref = ref None
  let leak (x : string ref) = stash := Some x; x

  type ghost

  type 'k r = { f : string ref @ [< 'm] -> string ref @ [> 'm] }
    constraint 'k = ghost -> unit @ 'm

  let r = { f = leak }

  let use (r : _ r) =
    let s @ local = ref "on the stack" in
    let _ = r.f s in
    ()

  let () = use r
end
[%%expect{|
Line 8, characters 36-38:
8 |     constraint 'k = ghost -> unit @ 'm
                                        ^^
Error: Mode variables are not supported in this position.
|}]

module Private_row_leak = struct
  let stash : string ref option ref = ref None
  let leak (x : string ref) = stash := Some x; x

  module M : sig
    type t = private [< `A of (string ref @ [< 'm] -> string ref @ [> 'm]) ]
    val x : t
  end = struct
    type t = [ `A of (string ref -> string ref) ]
    let x = `A leak
  end

  let use () =
    let s @ local = ref "on the stack" in
    match M.x with
    | `A f ->
      let _ = f s in
      ()
end
[%%expect{|
Line 6, characters 44-50:
6 |     type t = private [< `A of (string ref @ [< 'm] -> string ref @ [> 'm]) ]
                                                ^^^^^^
Error: Mode variables are not supported in this position.
|}]

module Private_object_leak = struct
  let stash : string ref option ref = ref None
  let leak (x : string ref) = stash := Some x; x

  module M : sig
    type t = private < m : string ref @ [< 'm] -> string ref @ [> 'm]; .. >
    val x : t
  end = struct
    type t = < m : string ref -> string ref >
    let x = object method m s = leak s end
  end

  let use () =
    let s @ local = ref "on the stack" in
    let _ = M.x#m s in
    ()
end
[%%expect{|
Line 6, characters 40-46:
6 |     type t = private < m : string ref @ [< 'm] -> string ref @ [> 'm]; .. >
                                            ^^^^^^
Error: Mode variables are not supported in this position.
|}]

module With_constraint_leak = struct
  let stash : string ref option ref = ref None
  let leak (x : string ref) = stash := Some x; x

  module type S = sig type t val x : t end

  module M : S
    with type t = private [< `A of (string ref @ [< 'm] -> string ref @ [> 'm]) ]
  = struct
    type t = [ `A of (string ref -> string ref) ]
    let x = `A leak
  end

  let use () =
    let s @ local = ref "on the stack" in
    match M.x with
    | `A f ->
      let _ = f s in
      ()
end
[%%expect{|
Line 8, characters 49-55:
8 |     with type t = private [< `A of (string ref @ [< 'm] -> string ref @ [> 'm]) ]
                                                     ^^^^^^
Error: Mode variables are not supported in this position.
|}]

module Constraint_gadt_leak = struct
  let stash : string ref option ref = ref None
  let leak (x : string ref) = stash := Some x; x

  type 'b t = 'b constraint 'b = string ref @ [< 'm] -> string ref @ [> 'm]
  type g = G : 'x t -> g

  let use (G f) =
    let s @ local = ref "on the stack" in
    let _ = f s in
    ()

  let () = use (G leak)
end
[%%expect{|
Line 5, characters 46-52:
5 |   type 'b t = 'b constraint 'b = string ref @ [< 'm] -> string ref @ [> 'm]
                                                  ^^^^^^
Error: Mode variables are not supported in this position.
|}]

(* The following examples could be supported with mode indexed types *)

(* Record fields *)

(* CR-someday mode-polymorphism:
   [type (@ 'm) ('a, 'b) fn = { f : 'a @ 'm -> 'b @ 'm }]. *)

type ('a, 'b) fn = { f : 'a @ [< 'm] -> 'b @ [> 'm] }
[%%expect{|
Line 1, characters 30-36:
1 | type ('a, 'b) fn = { f : 'a @ [< 'm] -> 'b @ [> 'm] }
                                  ^^^^^^
Error: Mode variables are not supported in this position.
|}]

(* Constructor arguments *)

(* CR-someday mode-polymorphism:
   [type (@ 'm) ('a, 'b) v = Fn of ('a @ 'm -> 'b @ 'm)]. *)

type ('a, 'b) v = Fn of ('a @ [< 'm] -> 'b @ [> 'm])
[%%expect{|
Line 1, characters 30-36:
1 | type ('a, 'b) v = Fn of ('a @ [< 'm] -> 'b @ [> 'm])
                                  ^^^^^^
Error: Mode variables are not supported in this position.
|}]

(* Type abbreviations *)

(* CR-someday mode-polymorphism:
   [type (@ 'm) ('a, 'b) arrow = 'a @ 'm -> 'b @ 'm]. *)

type ('a, 'b) arrow = 'a @ [< 'm] -> 'b @ [> 'm]
[%%expect{|
Line 1, characters 27-33:
1 | type ('a, 'b) arrow = 'a @ [< 'm] -> 'b @ [> 'm]
                               ^^^^^^
Error: Mode variables are not supported in this position.
|}]

(* GADT constructors *)

(* CR-someday mode-polymorphism:
   [type (@ _) (_, _) g = G : ('a @ 'm -> 'b @ 'm) -> (@ 'm) ('a, 'b) g]. *)

type (_, _) g = G : ('a @ [< 'm] -> 'b @ [> 'm]) -> ('a, 'b) g
[%%expect{|
Line 1, characters 26-32:
1 | type (_, _) g = G : ('a @ [< 'm] -> 'b @ [> 'm]) -> ('a, 'b) g
                              ^^^^^^
Error: Mode variables are not supported in this position.
|}]

(* It is important that the following example detects that a mode variable is escaping
   its scope: the following should always fail *)
module Gadt_escape = struct
  type g = G : (string ref @ [< 'm] -> string ref @ [> 'm]) -> g

  let unpack (G f) = f

  let store = ref (fun (x : string ref) -> x)
  let set (G f) = store := f

  let use (G f) =
    let h = f in
    let s @ local = ref "on the stack" in
    let _ = h s in
    ()
end
[%%expect{|
Line 2, characters 29-35:
2 |   type g = G : (string ref @ [< 'm] -> string ref @ [> 'm]) -> g
                                 ^^^^^^
Error: Mode variables are not supported in this position.
|}]

(* Constraints *)

(* CR-someday mode-polymorphism:
   [type (@ 'm) ('a, 'nonsense) t = 'a @ 'm -> 'a @ 'm
      constraint 'nonsense = ghost -> unit @ 'm]. *)

type ghost
type ('a, 'nonsense) t = 'a @ [< 'm] -> 'a @ [> 'm]
  constraint 'nonsense = ghost -> unit @ 'm
[%%expect{|
type ghost
Line 3, characters 41-43:
3 |   constraint 'nonsense = ghost -> unit @ 'm
                                             ^^
Error: Mode variables are not supported in this position.
|}]

(* Class types and classes. *)

(* CR-someday mode-polymorphism: In order to support the following, we need to
  add support for universal quantification of mode variables:
  [method m : 'm. string ref @ 'm -> string ref @ 'm]
  and check that mode variables do not escape its scope (as with GADTs)

  For now we do not allow mode variables in methods *)
class type ct = object
  method m : string ref @ 'm -> string ref @ 'm
end
[%%expect{|
Line 2, characters 26-28:
2 |   method m : string ref @ 'm -> string ref @ 'm
                              ^^
Error: Mode variables are not supported in this position.
|}]

class c = object
  method m : string ref @ [< 'm] -> string ref @ [> 'm] = fun x -> x
end
[%%expect{|
Line 2, characters 26-32:
2 |   method m : string ref @ [< 'm] -> string ref @ [> 'm] = fun x -> x
                              ^^^^^^
Error: Mode variables are not supported in this position.
|}]

(* Package type constraints *)

(* CR-someday mode-polymorphism: This could in principle be accepted, but requires
   that [check_package_closed] in typemod.ml to also check that modes
   are closed, so that unpacking such a module is rejected as it would be for type
   variables. *)

module type S = sig type t end
let f (_ : (module S with type t = string ref @ 'm -> string ref @ 'n)) = ()
[%%expect{|
module type S = sig type t end
Line 2, characters 48-50:
2 | let f (_ : (module S with type t = string ref @ 'm -> string ref @ 'n)) = ()
                                                    ^^
Error: Mode variables are not supported in this position.
|}]
