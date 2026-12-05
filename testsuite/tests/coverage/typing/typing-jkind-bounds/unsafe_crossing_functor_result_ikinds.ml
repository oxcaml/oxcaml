(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-jkind-bounds/unsafe_crossing_functor_result_ikinds.ml, an expect test. *)

(* A type whose kind is claimed with [@@unsafe_allow_any_mode_crossing] keeps
   that kind in the result of applying its functor to an anonymous structure,
   from which the type checker rebuilds the declaration. *)

module F (X : sig end) = struct
  type t : value mod portable = { x : int ref }
  [@@unsafe_allow_any_mode_crossing]
end
[%%expect.type {|
module F :
  functor (X : sig end) ->
    sig
      type t : value non_float mod portable = { x : int ref; }
      [@@unsafe_allow_any_mode_crossing]
    end
|}]

module M = F (struct end)
[%%expect.type {|
module M :
  sig
    type t : value non_float mod portable = { x : int ref; }
    [@@unsafe_allow_any_mode_crossing]
  end
|}]


type u : value mod portable = { y : M.t }
[%%expect.type {|
type u = { y : M.t; }
|}]

