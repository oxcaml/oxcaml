(* Kind error messages for violations that no source program in the testsuite
   produces: kinds that ran out of fuel, kinds whose history says that a .cmi
   file is missing, violations that record a missing .cmi file, kind aliases
   left unexpanded, and the message for a non-representable type. *)

open Jkind_test_util

let env = typecheck "kind_ k0 kind_ k1 = k0 kind_ k2 = k1"

let value = Jkind.Builtin.value ~why:Boxed

let immediate = Jkind.Builtin.immediate ~why:Enumeration

let not_a_subjkind ?missing_cmi k1 k2 =
  Jkind.Violation.of_ ~context ?missing_cmi env
    (Not_a_subjkind (k1, k2, [Layout_disagreement Incompatible]))

let print name v = Printf.printf "-- %s:\n%s\n" name (report env v)

let foo_t = Path.Pdot (Path.Pident (Ident.create_persistent "Foo"), "t")

let () =
  (* The note about running out of fuel is only given without ikinds. *)
  let ikinds = !Clflags.ikinds in
  Clflags.ikinds := false;
  Fun.protect
    ~finally:(fun () -> Clflags.ikinds := ikinds)
    (fun () ->
      let out_of_fuel jk =
        { jk with Types.ran_out_of_fuel_during_normalize = true }
      in
      print "first kind ran out of fuel"
        (not_a_subjkind (out_of_fuel value) immediate);
      print "second kind ran out of fuel"
        (not_a_subjkind value (out_of_fuel immediate)))

let () =
  (* A missing .cmi file can be recorded in the history of the first kind. *)
  print "history: missing cmi"
    (not_a_subjkind
       (Jkind.History.update_reason value (Missing_cmi foo_t))
       immediate);
  print "history: any because of a missing cmi"
    (not_a_subjkind
       (Jkind.History.update_reason value (Any_creation (Missing_cmi foo_t)))
       immediate);
  (* No library is suggested for a path that isn't in a compilation unit. *)
  print "missing cmi for a local path"
    (not_a_subjkind
       ~missing_cmi:(Path.Pident (Ident.create_local "local"))
       value immediate)

let () =
  (* [is_missing_cmi] says whether a violation records a missing .cmi file
     (compiling then falls back to a generic value instead of failing). *)
  let print name v =
    Printf.printf "-- is_missing_cmi, %s: %b\n" name
      (Jkind.Violation.is_missing_cmi v)
  in
  print "with a missing cmi"
    (not_a_subjkind ~missing_cmi:foo_t value immediate);
  print "without" (not_a_subjkind value immediate)

(* The kind [p], unexpanded. *)
let kconstr p : Types.jkind_lr =
  { value with
    jkind = Jkind.Base_and_axes.jkind_desc_of_const (Jkind.Const.of_path p)
  }

let () =
  (* The second kind of a [No_intersection] isn't normalized, so its aliases are
     only expanded when reporting the error: here to the abstract kind [k0]. *)
  let k2, _ = Env.find_jkind_by_name (Longident.Lident "k2") env in
  let no_intersection env k =
    Jkind.Violation.of_ ~context env (No_intersection (immediate, k))
  in
  print "alias of an alias" (no_intersection env (kconstr k2));
  (* An alias of a kind that isn't in the environment, as when its .cmi file is
     missing. *)
  let missing = Path.Pident (Ident.create_local "missing") in
  let alias = Ident.create_local "alias" in
  let env =
    Env.add_jkind ~check:false alias
      { jkind_manifest = Some (Jkind.Const.of_path missing);
        jkind_attributes = [];
        jkind_uid = Shape.Uid.internal_not_actually_unique;
        jkind_loc = Location.none
      }
      env
  in
  Printf.printf "-- alias of a missing kind:\n%s\n"
    (report env (no_intersection env (kconstr (Path.Pident alias))))

let () =
  (* CR-someday lwhite: this doesn't say that a representable layout was
     expected: its preamble is only printed when [display_histories] is
     false. *)
  print_endline "-- with an offender, for a type that must be representable:";
  print_endline
    (to_lines
       (Jkind.Violation.report_with_offender_sort
          ~offender:(fun ppf -> Format_doc.fprintf ppf "the type t")
          env)
       (not_a_subjkind (Jkind.Builtin.any ~why:Dummy_jkind) value))
