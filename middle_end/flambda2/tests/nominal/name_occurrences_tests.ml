open Flambda2_identifiers
open Flambda2_kinds
open Flambda2_nominal
module NO = Name_occurrences

let failures = ref 0

let check name cond =
  if not cond
  then (
    incr failures;
    Format.printf "FAILED: %s@." name)

let checkf cond fmt = Format.kasprintf (fun name -> check name cond) fmt

(* Name modes, from the bottom of the lattice in [Name_mode] to the top *)

let modes = [Name_mode.in_types; Name_mode.phantom; Name_mode.normal]

let rank mode =
  match (mode : Name_mode.t) with In_types -> 0 | Phantom -> 1 | Normal -> 2

let test_name_mode () =
  let iter_pairs f = List.iter (fun m1 -> List.iter (f m1) modes) modes in
  let sign n = compare n 0 in
  iter_pairs (fun m1 m2 ->
      let expected = compare (rank m1) (rank m2) in
      let name =
        Format.asprintf "%a %a" Name_mode.print m1 Name_mode.print m2
      in
      checkf
        (Option.map sign (Name_mode.compare_partial_order m1 m2) = Some expected)
        "compare_partial_order %s" name;
      checkf
        (sign (Name_mode.compare_total_order m1 m2) = expected)
        "compare_total_order %s" name;
      checkf (Name_mode.equal m1 m2 = (expected = 0)) "Name_mode.equal %s" name;
      let module OA = Name_mode.Or_absent in
      let p1 = OA.present m1 and p2 = OA.present m2 in
      checkf
        (Option.map sign (OA.compare_partial_order p1 p2) = Some expected)
        "Or_absent.compare_partial_order %s" name;
      if Name_mode.can_be_in_terms m1 && Name_mode.can_be_in_terms m2
      then (
        let max = if expected >= 0 then m1 else m2 in
        checkf
          (Name_mode.equal (Name_mode.join_in_terms m1 m2) max)
          "join_in_terms %s" name;
        checkf
          (OA.equal (OA.join_in_terms p1 p2) (OA.present max))
          "Or_absent.join_in_terms %s" name));
  List.iter
    (fun m ->
      let module OA = Name_mode.Or_absent in
      let p = OA.present m in
      check "Absent is below Present"
        (OA.compare_partial_order OA.absent p = Some (-1)
        && OA.compare_partial_order p OA.absent = Some 1);
      check "Absent is neutral for join"
        (OA.equal (OA.join_in_terms OA.absent p) p
        && OA.equal (OA.join_in_terms p OA.absent) p))
    modes

(* Numbers of occurrences of one name at each mode: this is the model against
   which [Name_occurrences] is checked. *)

type counts =
  { normal : int;
    phantom : int;
    in_types : int
  }

let total { normal; phantom; in_types } = normal + phantom + in_types

let print_counts ppf { normal; phantom; in_types } =
  Format.fprintf ppf "{normal=%d; phantom=%d; in_types=%d}" normal phantom
    in_types

let all_counts =
  let upto_3 = [0; 1; 2; 3] in
  List.concat_map
    (fun normal ->
      List.concat_map
        (fun phantom ->
          List.map (fun in_types -> { normal; phantom; in_types }) upto_3)
        upto_3)
    upto_3

let downgrade { normal; phantom; in_types } (mode : Name_mode.t) =
  match mode with
  | Normal -> { normal; phantom; in_types }
  | Phantom -> { normal = 0; phantom = phantom + normal; in_types }
  | In_types ->
    { normal = 0; phantom = 0; in_types = in_types + phantom + normal }

let greatest_name_mode { normal; phantom; in_types } =
  if normal > 0
  then Name_mode.Or_absent.present Name_mode.normal
  else if phantom > 0
  then Name_mode.Or_absent.present Name_mode.phantom
  else if in_types > 0
  then Name_mode.Or_absent.present Name_mode.in_types
  else Name_mode.Or_absent.absent

let num_occurrences n : Num_occurrences.t =
  match n with 0 -> Zero | 1 -> One | _ -> More_than_one

let rec repeat n f acc = if n = 0 then acc else repeat (n - 1) f (f acc)

(* [add] is e.g. [NO.add_variable] for some variable *)
let build ~add { normal; phantom; in_types } =
  NO.empty
  |> repeat in_types (fun t -> add t Name_mode.in_types)
  |> repeat normal (fun t -> add t Name_mode.normal)
  |> repeat phantom (fun t -> add t Name_mode.phantom)

let test_counts_of_variable var other_var =
  let add t mode = NO.add_variable t var mode in
  let check_matches what t counts =
    let checkf cond fn =
      checkf cond "%s: %s should match %a, but is %a" fn what print_counts
        counts NO.print t
    in
    checkf (NO.equal t (build ~add counts)) "equal";
    checkf (NO.is_empty t = (total counts = 0)) "is_empty";
    checkf (NO.mem_var t var = (total counts > 0)) "mem_var";
    checkf
      (NO.count_variable t var = num_occurrences (total counts))
      "count_variable";
    checkf
      (NO.count_variable_normal_mode t var = num_occurrences counts.normal)
      "count_variable_normal_mode";
    checkf
      (let by_mode = NO.count_variable_by_name_mode t var in
       by_mode.normal = num_occurrences counts.normal
       && by_mode.phantom = num_occurrences counts.phantom)
      "count_variable_by_name_mode";
    checkf
      (Name_mode.Or_absent.equal
         (NO.greatest_name_mode_var t var)
         (greatest_name_mode counts))
      "greatest_name_mode_var"
  in
  List.iter
    (fun counts ->
      let t = build ~add counts in
      let what = Format.asprintf "%a" print_counts counts in
      check_matches what t counts;
      List.iter
        (fun mode ->
          check_matches
            (Format.asprintf "downgrade %s to %a" what Name_mode.print mode)
            (NO.downgrade_occurrences_at_strictly_greater_name_mode t mode)
            (downgrade counts mode))
        modes;
      let incr n = if n = 0 then 0 else n + 1 in
      check_matches
        ("increase_counts " ^ what)
        (NO.increase_counts t)
        { normal = incr counts.normal;
          phantom = incr counts.phantom;
          in_types = incr counts.in_types
        };
      let zero = { normal = 0; phantom = 0; in_types = 0 } in
      check_matches ("remove_var " ^ what) (NO.remove_var t ~var) zero;
      List.iter
        (fun mode ->
          let without = NO.singleton_variable var mode in
          check_matches ("diff " ^ what) (NO.diff t ~without) zero)
        modes;
      let without = NO.singleton_variable other_var Name_mode.normal in
      check_matches
        ("diff of another variable " ^ what)
        (NO.diff t ~without) counts;
      List.iter
        (fun counts2 ->
          check_matches
            (Format.asprintf "union %s %a" what print_counts counts2)
            (NO.union t (build ~add counts2))
            { normal = counts.normal + counts2.normal;
              phantom = counts.phantom + counts2.phantom;
              in_types = counts.in_types + counts2.in_types
            })
        all_counts)
    all_counts

(* Downgrading must treat all kinds of names in the same manner *)
let test_downgrade_of_other_names ~adds =
  List.iter
    (fun (what, add) ->
      List.iter
        (fun counts ->
          List.iter
            (fun mode ->
              checkf
                (NO.equal
                   (NO.downgrade_occurrences_at_strictly_greater_name_mode
                      (build ~add counts) mode)
                   (build ~add (downgrade counts mode)))
                "downgrade of %s %a to %a" what print_counts counts
                Name_mode.print mode)
            modes)
        all_counts)
    adds

(* More occurrences than can be counted precisely *)
let test_many_occurrences var =
  let check_mode mode =
    let t =
      repeat 25 (fun t -> NO.union t t) (NO.singleton_variable var mode)
    in
    let check_still_at_mode what t =
      checkf
        (NO.count_variable t var = num_occurrences 2
        && Name_mode.Or_absent.equal
             (NO.greatest_name_mode_var t var)
             (Name_mode.Or_absent.present mode))
        "many occurrences at %a: %s" Name_mode.print mode what
    in
    check_still_at_mode "union" t;
    check_still_at_mode "add_variable" (NO.add_variable t var mode);
    check_still_at_mode "increase_counts" (NO.increase_counts t);
    List.iter
      (fun max_mode ->
        let t =
          NO.downgrade_occurrences_at_strictly_greater_name_mode
            (NO.add_variable t var Name_mode.normal)
            max_mode
        in
        checkf
          (Name_mode.Or_absent.equal
             (NO.greatest_name_mode_var t var)
             (Name_mode.Or_absent.present max_mode)
          || Name_mode.is_normal max_mode)
          "many occurrences at %a: downgrade to %a" Name_mode.print mode
          Name_mode.print max_mode)
      modes
  in
  List.iter
    (fun mode ->
      try check_mode mode
      with exn ->
        checkf false "many occurrences at %a: %s" Name_mode.print mode
          (Printexc.to_string exn))
    modes

let test_continuations k1 k2 =
  let t =
    NO.union
      (NO.add_continuation NO.empty k1 ~has_traps:true)
      (NO.singleton_continuation_in_trap_action k1)
  in
  let t' = NO.union t (NO.singleton_continuation k2) in
  let k2_only = NO.singleton_continuation k2 in
  check "remove_continuation"
    (NO.equal (NO.remove_continuation t' ~continuation:k1) k2_only);
  List.iter
    (fun (what, without) ->
      checkf (NO.is_empty (NO.diff t ~without)) "diff of continuation: %s" what;
      checkf
        (NO.equal (NO.diff t' ~without) k2_only)
        "diff of one continuation: %s" what)
    [ "singleton", NO.singleton_continuation k1;
      "with traps", NO.add_continuation NO.empty k1 ~has_traps:true;
      "trap action", NO.singleton_continuation_in_trap_action k1 ];
  check "diff of another continuation"
    (NO.equal (NO.diff t ~without:(NO.singleton_continuation k2)) t)

let test_code_ids code_id =
  let newer =
    NO.add_newer_version_of_code_id NO.empty code_id Name_mode.normal
  in
  let code = NO.singleton_code_id code_id Name_mode.normal in
  check "diff removes newer version of"
    (NO.is_empty (NO.diff newer ~without:code));
  check "diff by newer version of keeps code ID"
    (NO.equal (NO.diff code ~without:newer) code);
  check "promoting newer version of"
    (NO.equal
       (NO.with_only_names_and_code_ids_promoting_newer_version_of newer)
       code)

let test_domains var1 var2 =
  let t1 = NO.singleton_variable var1 Name_mode.normal in
  let t1' = NO.singleton_variable var1 Name_mode.in_types in
  let t2 = NO.singleton_variable var2 Name_mode.normal in
  let t12 = NO.union t1 t2 in
  check "subset_domain" (NO.subset_domain t1' t12);
  check "not subset_domain" (not (NO.subset_domain t12 t1));
  check "inter_domain" (NO.inter_domain_is_non_empty t1 t1');
  check "not inter_domain" (not (NO.inter_domain_is_non_empty t1 t2));
  let renaming = Renaming.add_variable Renaming.empty var1 var2 in
  check "apply_renaming" (NO.equal (NO.apply_renaming t1 renaming) t2);
  check "apply_renaming permutes"
    (NO.equal (NO.apply_renaming t12 renaming) t12);
  check "affected_by_renaming" (NO.affected_by_renaming t1 renaming);
  check "not affected_by_renaming"
    (not (NO.affected_by_renaming t1 Renaming.empty))

let () =
  let comp_unit = Compilation_unit.of_string "Test" in
  let unit_info = Unit_info.make_dummy ~input_name:"test" comp_unit in
  Env.set_current_unit unit_info;
  let var1 = Variable.create "x" Flambda_kind.value in
  let var2 = Variable.create "y" Flambda_kind.value in
  let symbol = Symbol.create comp_unit (Linkage_name.of_string "camlTest__s") in
  let function_slot = Function_slot.create comp_unit ~name:"f" ~size:3 in
  let value_slot =
    Value_slot.create comp_unit ~name:"v" ~is_always_immediate:false
      Flambda_kind.value
  in
  let code_id =
    Code_id.create ~name:"code" ~slot_stamp:None ~debug:Debuginfo.none comp_unit
  in
  let k1 = Continuation.create () in
  let k2 = Continuation.create () in
  test_name_mode ();
  test_counts_of_variable var1 var2;
  test_downgrade_of_other_names
    ~adds:
      [ ("symbol", fun t mode -> NO.add_symbol t symbol mode);
        ( "function slot in projection",
          fun t mode -> NO.add_function_slot_in_projection t function_slot mode
        );
        ( "function slot in declaration",
          fun t mode -> NO.add_function_slot_in_declaration t function_slot mode
        );
        ( "value slot in projection",
          fun t mode -> NO.add_value_slot_in_projection t value_slot mode );
        ( "value slot in declaration",
          fun t mode -> NO.add_value_slot_in_declaration t value_slot mode );
        ("code ID", fun t mode -> NO.add_code_id t code_id mode);
        ( "newer version of code ID",
          fun t mode -> NO.add_newer_version_of_code_id t code_id mode ) ];
  test_many_occurrences var1;
  test_continuations k1 k2;
  test_code_ids code_id;
  test_domains var1 var2;
  if !failures > 0
  then (
    Format.printf "%d failures@." !failures;
    exit 1)
