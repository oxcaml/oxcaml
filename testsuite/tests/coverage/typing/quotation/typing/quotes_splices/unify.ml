(* TEST
 flags = "-extension runtime_metaprogramming";
 oxpect;
*)

(* From testsuite/tests/quotation/typing/quotes_splices/unify.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

#syntax quotations on

(** [unify]ing a variable under quotes/splices -- flexibility checks **)

(* Note that [generalize] type schemes have their quantified variables
   normalised to stage 0 (i.e. all of these would become ['a -> 'a]).
   This means in all tests with directly quoted variables we will eventually
   remove the quotes, as we cannot have initial-stage splices.
   However, unification should happen before this. *)

(* <['a]> ~ unit *)
let _ : <['a]> -> <['a]> = fun (() as x) -> x
[%%expect.type {|

|}]

(* $t ~ s  links t to s when t flexible and s instantiable *)
let f = <[
    fun (type a) (x : $(_) expr) (eq : ($(_), a) Type.eq) ->
      $force_variables_equal_intro_left' x eq;
      match eq with Equal -> x
  ]>
[%%expect.error {|
File "_", line 2, characters 7-40:
Error: Unbound value force_variables_equal_intro_left'
|}]
