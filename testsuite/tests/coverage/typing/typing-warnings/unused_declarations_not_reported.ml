(* TEST
 flags = "-w +37+38+69";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-warnings/unused_declarations_not_reported.ml, an expect test. *)

(* Unused constructors, fields and extension constructors aren't reported
   when their names (or their type's) start with an underscore, when they're
   declared in signatures, or when they rebind another constructor. *)

module M : sig end = struct
  type _t = A
  type _r = { x : int }
  type r = { _y : int }
end
[%%expect.type {|
module M : sig end
|}]


module type S = sig
  type t = A
  type r = { x : int }
  type e = ..
  type e += B
  exception E
end
[%%expect.type {|
module type S =
  sig
    type t = A
    type r = { x : int; }
    type e = ..
    type e += B
    exception E
  end
|}]


module M : sig end = struct
  exception E
  exception F = E
  let _ = fun () -> raise F
end
[%%expect.type {|
module M : sig end
|}]

