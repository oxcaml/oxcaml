(* TEST
   flambda2;
   expect.opt with dump-simplify;
*)

(* The arms of the match in [set] write the value field of a mixed block at two
   types that differ only in whether the value may be null. A field access does
   not record that, so the arms are one [%block_set] and the match disappears.
   The arms would stay apart if a field access recorded more about its
   field. *)

module M : sig
  type n : immediate_or_null
end = struct
  type n = int or_null
end

type ('a : value_or_null) box = { mutable contents : 'a; mutable f : float# }

type (_ : value_or_null) w =
  | Int : int w
  | N : M.n w
[%%expect_fexpr Simplify{|
let $. = Block 0 () in
goto ret ($.)
|}]

let set (type a : value_or_null) (w : a w) (b : a box) (v : a) =
  match w with
  | Int -> b.contents <- v
  | N -> b.contents <- v
[%%expect_fexpr Simplify{|
let code set_0 deleted in
let code loopify(never) size(2) newer_version_of(set_0)
      set_0_1 (w : imm tagged, b : val, v)
        my_closure &my_alloc_region my_depth
        : imm tagged =
  let Psetmixedfield = %block_set.mixed.`imm`.`1`.[`float`].[`0`] (b, v) in
  goto ret (0)
in
let $set_5 = closure set_0_1 @set &toplevel in
let $. = Block 0 ($set_5) in
goto ret ($.)
|}]
