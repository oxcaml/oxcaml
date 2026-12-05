(* TEST
 ocamlrunparam = "b=0";
 flags = "-extension mode_alpha";
 setup-ocamlopt.opt-build-env;
 compile_only = "true";
 ocamlopt_opt_exit_status = "2";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* From testsuite/tests/typing-modes/module.ml (expect test): an item of it that
   reaches code that no other test in stage 1 reaches, compiled with
   ocamlopt.opt, as oxpect can't run it: the compiler fails after type checking
   it (Env.module_declaration_address). *)

(* CR zqian: fix [make_aliases_absent]. *)
module type S = sig
    module type S = sig end

    module type Key = sig
    module M0 : S
    end

    module L : sig
    module M : Key

    module N : sig
        module Label : Key with M

        include sig
            module Key : S
        end
        with module Key = Label
        @@ portable
    end
    end

    include sig
        module L' : S
    end
    with module L' = L
    @@ portable
end
