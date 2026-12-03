(* TEST
 ocamlrunparam = "b=0";
 flags = "";
 setup-ocamlopt.opt-build-env;
 compile_only = "true";
 ocamlopt_opt_exit_status = "2";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* From testsuite/tests/typing-abstract-kinds/basics_ikinds.ml (expect test): an
   item of it that reaches code that no other test in stage 1 reaches, compiled
   with ocamlopt.opt, as oxpect can't run it: the compiler fails after type
   checking it (Subst.typexp: weak variable copy). *)

(*******************************************)
(* Test: Regression test for bug in nondep *)

(* Multiple applications of a functor whose result mentions the parameter's
   abstract kind shouldn't affect each other. *)
type ('a : any) id : value

module F (X : sig kind_ ka end) : sig
  val mk : ('a : X.ka). 'a id -> 'a id
end = struct
  let mk x = x
end

(*********************************************************************)
(* Test: Applying an anonymous functor doesn't split a weak variable *)

(* Unlike the tests above, no kind escapes its scope here, so the scope checks
   won't fix this one and it will probably need an additional fix. Applying the
   functor substitutes [K_anon] for [X] in its result, and [Subst] copies the
   weak variable separately for [c] and [get]. *)
module K_anon = struct kind_ ka = value end
module A_anon =
  (functor (X : sig kind_ ka end) -> struct
    let c = ref (None : (_ : X.ka) id option)
    let get () = !c
  end) (K_anon)
let () = A_anon.c := (None : int id option)
let (_ : bool id option) = A_anon.get ()
