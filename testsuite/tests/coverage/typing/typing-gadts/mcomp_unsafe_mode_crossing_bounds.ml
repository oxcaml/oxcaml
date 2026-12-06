(* TEST
   oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-gadts/mcomp_unsafe_mode_crossing_bounds.ml, an expect test. *)

type (_, _) eq = Refl : ('a, 'a) eq
[%%expect.type {|
type (_, _) eq = Refl : ('a, 'a) eq
|}]

(* Two records with [@@unsafe_allow_any_mode_crossing] can only be equal if
   their declared kinds are. Here the kinds differ in a with-bound, [int ref]
   against [string ref], which can't be equal types, so the match is
   refuted. *)
module N1 = struct
  type t : value mod contended with int ref = { mutable x : int }
  [@@unsafe_allow_any_mode_crossing]
end
[%%expect.type {|
module N1 :
  sig
    type t
      : value non_float mod contended with int ref = {
      mutable x : int;
    }
    [@@unsafe_allow_any_mode_crossing]
  end
|}]
module N2 = struct
  type t : value mod contended with string ref = { mutable x : int }
  [@@unsafe_allow_any_mode_crossing]
end
[%%expect.type {|
module N2 :
  sig
    type t
      : value non_float mod contended with string ref = {
      mutable x : int;
    }
    [@@unsafe_allow_any_mode_crossing]
  end
|}]
let g (eq : (N1.t, N2.t) eq) = match eq with _ -> .
[%%expect.type {|
val g : (N1.t, N2.t) eq -> 'a
|}]

