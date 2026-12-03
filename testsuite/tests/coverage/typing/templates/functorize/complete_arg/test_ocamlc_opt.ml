(* TEST (* DO NOT EDIT. Instead edit functorize/complete_arg/test_byte.ml and run gen-ocamlc-opt.sh. *)
 (* A compound reference [Pair_pq[P:P_stateful[A:A_impl]]{Q}] where the
    arg value [P_stateful[A:A_impl]] is a complete (fully-instantiated)
    parameterised module.

    Quasi-OCaml, writing parameterised units as functors:

    {[
      module A_impl : A = struct let name = "impl" end
      module P_stateful (A : A) : P = struct
        let counter = ref 0
        let inc_count () = incr counter
        let get_count () = !counter
      end
      module Pair_pq (P : P) (Q : Q) = struct
        let bump () = P.inc_count ()
      end
      module Bar_q (Q : Q) = struct
        module Pair_pq_of_static = Pair_pq (P_stateful (A_impl)) (Q)
        let bump () = Pair_pq_of_static.bump ()
      end
    ]}

    [P_stateful[A:A_impl]] is complete, so it exists as its own
    pre-instantiated compilation unit (built with [-instantiate]
    below), with one counter.  Functorizing [Bar_q] must resolve the
    arg value to a [Pgetglobal] of that unit — NOT re-instantiate
    [P_stateful] inside [Make] — so the bundle's [Make (Q_int) ()]
    and a direct [Static = P_stateful(A)(A_impl)] in the consumer
    observe the same counter (asserted by [main_stateful.ml]). *)

 readonly_files = "\
   p.mli a.mli \
   a_impl.mli a_impl.ml \
   p_stateful.mli p_stateful.ml \
   pair_pq.mli pair_pq.ml \
   bar_q.mli bar_q.ml \
   q_int.mli q_int.ml \
   main_stateful.ml \
 ";

 setup-ocamlc.opt-build-env;

 set OCAMLPARAM = "";

 script = "mkdir p q a a_impl p_stateful q_int pair_pq bar_q \
                 instances bundle_bar";
 script;

 src = "p.mli";     dst = "p/";        copy;
 src = "a.mli";     dst = "a/";        copy;
 src = "${test_source_directory}/q.mli \
        ${test_source_directory}/q__.ml";
 dst = "q/";
 copy;
 src = "a_impl.mli a_impl.ml";       dst = "a_impl/";     copy;
 src = "p_stateful.mli p_stateful.ml"; dst = "p_stateful/"; copy;
 src = "q_int.mli q_int.ml";         dst = "q_int/";      copy;
 src = "pair_pq.mli pair_pq.ml";     dst = "pair_pq/";    copy;
 src = "bar_q.mli bar_q.ml";         dst = "bar_q/";  copy;

 set flg_base = "-w -53";
 set flg = "$flg_base -no-alias-deps -nocwd";
 set flg_int_iface = "$flg -w -49";

 (* dune does not pass [-nocwd] to link *)
 set flg_link = "$flg_base -no-alias-deps";

 (* Step 1: build parameters [P], [Q], and [A]. *)

 flags = "$flg -as-parameter -I p";
 module = "p/p.mli";
 ocamlc.opt;

 flags = "$flg_int_iface";
 module = "q/q__.ml";
 ocamlc.opt;

 flags = "$flg -as-parameter -H q -open-cmi q/q__.cmi";
 module = "q/q.mli";
 ocamlc.opt;

 flags = "$flg -as-parameter -I a";
 module = "a/a.mli";
 ocamlc.opt;

 (* Step 2: build [A_impl] (argument for [A]) and [Q_int] (trivial
    argument for [Q]). *)

 flags = "$flg -as-argument-for A -I a -I a_impl";
 module = "a_impl/a_impl.mli a_impl/a_impl.ml";
 ocamlc.opt;

 flags = "$flg -as-argument-for Q -I q -I q_int";
 module = "q_int/q_int.mli q_int/q_int.ml";
 ocamlc.opt;

 (* Step 3: build [P_stateful], parameterised by [A] and used as an
    argument for [P].  Has a module-level counter — a *fresh* counter
    for each instantiation of [P_stateful]. *)

 flags = "$flg -as-argument-for P -parameter A -I p -I a -I p_stateful";
 module = "p_stateful/p_stateful.mli p_stateful/p_stateful.ml";
 ocamlc.opt;

 (* Step 4: pre-instantiate [P_stateful[A:A_impl]] into [instances/] —
    this creates the static compilation unit whose counter will be
    shared. *)

 flags = "$flg -I p -I a -I a_impl -I p_stateful -instantiate";
 module = "";
 program = "instances/p_stateful-A_impl.cmo";
 all_modules = "p_stateful/p_stateful.cmo a_impl/a_impl.cmo";
 ocamlc.opt;

 (* Step 5: build [Pair_pq], parameterised by both [P] and [Q].  Its
    [bump] calls [P.inc_count ()]. *)

 flags = "$flg -parameter P -parameter Q -I p -I q -I pair_pq";
 module = "pair_pq/pair_pq.mli pair_pq/pair_pq.ml";
 ocamlc.opt;

 (* Step 6: build [Bar_q] (parameterised by [Q] only) whose body
    references [Pair_pq[P:P_stateful[A:A_impl]]{Q}] — the visible arg
    for [P] is the complete instance [P_stateful[A:A_impl]]. *)

 flags = "$flg -parameter Q -I p -I a -I a_impl -I p_stateful \
   -I instances -I q -I pair_pq -I bar_q";
 module = "bar_q/bar_q.mli bar_q/bar_q.ml";
 ocamlc.opt;

 (* Step 7: functorize [Bar_q].  The complete arg [P_stateful[A:A_impl]]
    is resolved via [Pgetglobal] to the pre-instantiated compilation
    unit — no local re-instantiation. *)

 flags = "$flg -functorize -I p -I a -I a_impl -I p_stateful \
   -I instances -I q -I pair_pq -I bar_q Bar_q";
 module = "";
 program = "bundle_bar/bundle.cmo";
 all_modules = "";
 ocamlc.opt;

 (* Step 8: consume the bundle.  [main_stateful.ml] aliases the static
    instance via [@jane.non_erasable.instances] and observes that its
    counter is shared with the bundle's usage. *)

 flags = "$flg -I bundle_bar -I p -I a -I a_impl -I p_stateful \
   -I instances -I q -I q_int -I pair_pq -I bar_q";
 module = "main_stateful.ml";
 ocamlc.opt;

 flags = "$flg_link";
 module = "";
 program = "$test_build_directory/test_stateful.bc";
 all_modules = "\
   a_impl/a_impl.cmo \
   p_stateful/p_stateful.cmo \
   instances/p_stateful-A_impl.cmo \
   q_int/q_int.cmo \
   pair_pq/pair_pq.cmo \
   bar_q/bar_q.cmo \
   bundle_bar/bundle.cmo \
   main_stateful.cmo \
 ";
 ocamlc.opt;

 stdout = "test_stateful.output";
 stderr = "test_stateful.output";
 output = "test_stateful.output";
 (* The program asserts; a clean exit is the test. *)
 run;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/templates/functorize/complete_arg/test_ocamlc_opt.ml.
   Derived from testsuite/tests/templates/functorize/complete_arg/test_native.ml.
   Copies of ../../dunelike/q.mli, ../../dunelike/q__.ml, a.mli, a_impl.ml, a_impl.mli, bar_q.ml, bar_q.mli, main_stateful.ml, p.mli, p_stateful.ml, p_stateful.mli, pair_pq.ml, pair_pq.mli, q_int.ml, q_int.mli from testsuite/tests/templates/functorize/complete_arg. *)
