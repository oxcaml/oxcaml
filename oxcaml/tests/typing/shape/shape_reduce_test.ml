(* Tests of [Shape_reduce] through its interface: reduction, its limits, the
   projections that Merlin relies on, resolution of uids, diagnostics and the
   correctness of memoization. *)

open Shape
module MB = Misc.Maybe_bounded

(* Print identifiers without their stamps. *)
let () = Clflags.unique_ids := false

let section name = Printf.printf "== %s\n" name

let to_string pp x =
  let b = Buffer.create 80 in
  let ppf = Format.formatter_of_buffer b in
  Format.pp_set_margin ppf 1000;
  Format.fprintf ppf "%a@?" pp x;
  String.map (function '\n' -> ' ' | c -> c) (Buffer.contents b)

let shape s = String.trim (to_string Shape.print s)

let result r = String.trim (to_string Shape_reduce.print_result r)

let uid name = Uid.of_compilation_unit_id (Compilation_unit.of_string name)

let u1 = uid "U1"

let u2 = uid "U2"

let u3 = uid "U3"

let int = predef Int []

let str_ = predef String []

let value = Layout.scannable

let x = Ident.create_local "x"

let y = Ident.create_local "y"

(* [id_app s] reduces to [s], through the substitution of a variable without
   uid, which builds a new normal form equal to that of [s]. *)
let id_app s = app (abs x (var' None x)) ~arg:s

let reduce s = Shape_reduce.local_reduce Env.empty s

let () =
  section "results";
  List.iter
    (fun r -> print_endline (result r))
    Shape_reduce.
      [ Resolved u1;
        Resolved_alias (u1, Resolved u2);
        Unresolved (proj (comp_unit "A") (Item.make "x" Value));
        Approximated (Some u1);
        Approximated None;
        Internal_error_missing_uid ]

let () =
  section "reduction";
  let cases =
    [ "beta reduction", app (abs x (var u1 x)) ~arg:(leaf u2);
      (* The uid of the application is kept. *)
      "application with a uid", app ~uid:u3 (abs x (var' None x)) ~arg:(leaf u2);
      (* The argument has no uid, so the variable's is used. *)
      "argument without uid", app (abs x (var u1 x)) ~arg:int;
      "stuck application", app (var u1 x) ~arg:int;
      ( "projection",
        proj
          (str (Item.Map.singleton (Item.make "a" Value) (leaf u1)))
          (Item.make "a" Value) );
      "projection with a uid", proj ~uid:u2 (var u1 x) (Item.make "a" Value);
      ( "projection of a missing item",
        proj (str ~uid:u1 Item.Map.empty |> alias) (Item.make "a" Value) );
      "free variable", var u1 x;
      "alias", alias ~uid:u1 (leaf u2);
      (* CR-someday: the reduced error should be approximated, as it is when
         reducing for uids, but reading back normal forms forgets
         approximations. *)
      "error", error ~uid:u1 "message";
      "mu", mu (Rec_var_ident.mk_fresh ()) (id_app int);
      "rec var", rec_var (Rec_var_ident.mk_fresh ());
      "mutrec", proj_decl (mutrec (Ident.Map.singleton x (id_app int))) x;
      "constr", constr x [id_app int];
      "unboxed tuple", unboxed_tuple [id_app int];
      ( "poly variant",
        poly_variant [{ pv_constr_name = "A"; pv_constr_args = [id_app int] }] );
      "unknown", unknown_type ~uid:u1 ();
      "at layout", at_layout (id_app (unknown_type ())) value ]
  in
  List.iter
    (fun (name, s) -> Printf.printf "%s: %s\n" name (shape (reduce s)))
    cases

(* The type of a variant [t = A of int * string | B of { b : int } | C], an
   unboxed variant and a record. *)
let variant =
  let arg ?name ?uid sh =
    { field_name = name; field_uid = uid; field_value = sh, Some value }
  in
  Shape.variant ~uid:u1
    [ { name = "A";
        constr_uid = Some (uid "A");
        kind = [| Some value; Some value |];
        is_constant = false;
        args = [arg int; arg ~uid:u2 str_]
      };
      { name = "B";
        constr_uid = Some (uid "B");
        kind = [| Some value |];
        is_constant = false;
        args =
          [ { field_name = Some "b";
              field_uid = Some (uid "b");
              field_value = int, None
            } ]
      };
      { name = "C";
        constr_uid = Some (uid "C");
        kind = [||];
        is_constant = true;
        args = []
      } ]

let unboxed_variant arg_name =
  variant_unboxed ~uid:u1
    ~variant_uid:(Some (uid "U"))
    ~arg_uid:(Some (uid "f"))
    "U" arg_name int value

let record =
  Shape.record ~uid:u1 Record_boxed
    ["x", Some (uid "x"), int, value; "y", None, set_uid str_ u2, value]

let () =
  section "projections for Merlin";
  (* Projecting a constructor out of a variant gives its arguments, as a tuple,
     or a record for an inline record. Projecting a label out of a record gives
     the label's type, with the label's uid if it has none. *)
  let c name = Item.make name Constructor in
  let cases =
    [ "constructor with a tuple", variant, c "A";
      "constructor with an inline record", variant, c "B";
      "missing constructor", variant, c "D";
      "constructor of an unboxed variant", unboxed_variant None, c "U";
      ( "constructor of an unboxed record variant",
        unboxed_variant (Some "f"),
        c "U" );
      "missing constructor of an unboxed variant", unboxed_variant None, c "D";
      "label", record, Item.make "x" Label;
      "label with a type with a uid", record, Item.make "y" Label;
      "unboxed label", record, Item.make "x" Unboxed_label;
      "missing label", record, Item.make "z" Label ]
  in
  List.iter
    (fun (name, s, item) ->
      Printf.printf "%s: %s\n" name (shape (reduce (proj (alias s) item))))
    cases

let () =
  section "uids";
  (* [local_reduce_for_uid] finds the uid of the definition a shape reduces to,
     following aliases. *)
  let cases =
    [ "leaf", leaf u1;
      "alias", alias ~uid:u1 (alias ~uid:u2 (leaf u3));
      ( "stuck on a compilation unit",
        proj (app (comp_unit "A") ~arg:int) (Item.make "x" Value) );
      "free variable", proj (var u1 x) (Item.make "x" Value);
      "abstraction", abs ~uid:u1 x int;
      "structure", str ~uid:u1 Item.Map.empty;
      "compilation unit", comp_unit ~uid:u1 "A";
      "error", error ~uid:u1 "message";
      "approximated", proj (leaf u1) (Item.make "x" Value);
      "approximated without uid", proj (leaf' None) (Item.make "x" Value);
      "mu", mu ~uid:u1 (Rec_var_ident.mk_fresh ()) int;
      "rec var", rec_var ~uid:u1 (Rec_var_ident.mk_fresh ());
      "type", set_uid (tuple [int; str_]) u1;
      "missing uid", tuple [int; str_] ]
  in
  List.iter
    (fun (name, s) ->
      Printf.printf "%s: %s\n" name
        (result (Shape_reduce.local_reduce_for_uid Env.empty s)))
    cases

let () =
  section "variables of the environment";
  (* Module [m0] is bound to the shape of [m1], [m1] to that of [m2], and so on.
     Looking these up uses fuel: [local_reduce] has enough for 10. *)
  let ms =
    Array.init 13 (fun i -> Ident.create_local (Printf.sprintf "m%d" i))
  in
  let env =
    Array.fold_left
      (fun (env, i) m ->
        let shape =
          if i = 12 then var u1 m (* bound to itself *) else var u1 ms.(i + 1)
        in
        Env.add_module ~shape m Mp_present (Types.Mty_signature []) env, i + 1)
      (Env.empty, 0) ms
    |> fst
  in
  let lookup i = shape (Shape_reduce.local_reduce env (var u2 ms.(i))) in
  Printf.printf "m12 (bound to itself): %s\n" (lookup 12);
  Printf.printf "m0 (12 lookups): %s\n" (lookup 0);
  (* CR-someday: [m3] needs only 9 lookups, but the reductions of [m4] to [m12]
     were memoized when the fuel ran out reducing [m0], so it is not reduced
     either. Memoized results should not depend on the fuel. *)
  Printf.printf "m3 (9 lookups): %s\n" (lookup 3);
  Printf.printf "unbound: %s\n"
    (shape (Shape_reduce.local_reduce env (var u2 (Ident.create_local "z"))))

(* An instance of [Shape_reduce.Make] whose parameters are set by each test, and
   which reads the shapes of compilation units from [units]. *)
let fuel = ref MB.Unbounded

let fuel_for_compilation_units = ref MB.Unbounded

let max_steps = ref MB.Unbounded

let max_depth = ref MB.Unbounded

let units : (string * Shape.t) list ref = ref []

module R = Shape_reduce.Make (struct
  let fuel () = !fuel

  let projection_rules_for_merlin_enabled = false

  let fuel_for_compilation_units () = !fuel_for_compilation_units

  let max_shape_reduce_steps_per_variable () = !max_steps

  let max_compilation_unit_depth () = !max_depth

  let read_unit_shape ~diagnostics ~unit_name =
    match List.assoc_opt unit_name !units with
    | Some s ->
      Shape_reduce.Diagnostics.count_cms_file_loaded diagnostics;
      Some s
    | None ->
      Shape_reduce.Diagnostics.add_cms_file_missing diagnostics
        (unit_name ^ ".cms");
      None
end)

let with_params ?(fu = MB.Unbounded) ?(fcu = MB.Unbounded)
    ?(steps = MB.Unbounded) ?(depth = MB.Unbounded) f =
  fuel := fu;
  fuel_for_compilation_units := fcu;
  max_steps := steps;
  max_depth := depth;
  Fun.protect f ~finally:(fun () ->
      fuel := MB.Unbounded;
      fuel_for_compilation_units := MB.Unbounded;
      max_steps := MB.Unbounded;
      max_depth := MB.Unbounded)

let () =
  section "compilation units and limits";
  (* Reductions are memoized, so each case uses a different unit [An], all with
     the same shape. *)
  let a = str (Item.Map.singleton (Item.make "x" Value) (leaf u1)) in
  units
    := [ "A1", a;
         "A2", a;
         "A3", a;
         "A4", a;
         "A5", a;
         "B", proj (comp_unit "A2") (Item.make "x" Value) ];
  let x_of name = proj (comp_unit name) (Item.make "x" Value) in
  let d = Shape_reduce.Diagnostics.create_diagnostics () in
  let reduce ?(diagnostics = Shape_reduce.Diagnostics.no_diagnostics) s =
    shape (R.reduce ~diagnostics Env.empty s)
  in
  Printf.printf "A.x: %s\n" (reduce ~diagnostics:d (x_of "A1"));
  Printf.printf "missing unit: %s\n" (reduce ~diagnostics:d (x_of "Missing"));
  Printf.printf "B.x, through A: %s\n"
    (with_params ~depth:(MB.of_int 1) (fun () -> reduce (id_app (x_of "B"))));
  Printf.printf "A.x, without fuel for units: %s\n"
    (with_params ~fcu:(MB.of_int 0) (fun () -> reduce (x_of "A3")));
  Printf.printf "A.x, at most 1 step: %s\n"
    (with_params ~steps:(MB.of_int 1) (fun () -> reduce (x_of "A4")));
  (* [fuel] is decremented by lookups in the environment, of which there are
     none here, and only stops reduction once negative. *)
  Printf.printf "A.x, without fuel: %s\n"
    (with_params ~fu:(MB.of_int 0) (fun () -> reduce (x_of "A5")));
  Printf.printf "projection rules disabled: %s\n"
    (reduce (proj variant (Item.make "A" Constructor)));
  let open Shape_reduce.Diagnostics in
  Printf.printf "diagnostics: steps=%d unit lookups=%d loaded=%d missing=%s\n"
    (reduction_steps d)
    (computation_unit_lookups d)
    (cms_files_loaded d)
    (String.concat "," (cms_files_missing d));
  count_cms_file_cached d;
  add_cms_file_unreadable d "u.cms";
  add_cms_file_unreadable d "v.cms";
  Printf.printf "cached=%d unreadable=%s\n" (cms_files_cached d)
    (String.concat "," (cms_files_unreadable d));
  (* Without diagnostics, nothing is counted. *)
  let n = no_diagnostics in
  count_cms_file_loaded n;
  count_cms_file_cached n;
  add_cms_file_missing n "m.cms";
  add_cms_file_unreadable n "u.cms";
  Printf.printf "no diagnostics: %d %d %d %d [%s] [%s]\n" (reduction_steps n)
    (computation_unit_lookups n)
    (cms_files_loaded n) (cms_files_cached n)
    (String.concat "," (cms_files_missing n))
    (String.concat "," (cms_files_unreadable n))

let () =
  section "memoization";
  (* Reduction memoizes normal forms, comparing them with their hash and then
     their contents. [wrap s] puts [s] at the end of a long tuple, out of the
     reach of hashing, so that the normal forms of [wrap a] and [wrap b] have
     the same hash, and must be compared to be told apart. For each pair, the
     reduction of [(wrap a, wrap b)] must be [(wrap a', wrap b')], where [a']
     and [b'] are the reductions of [a] and [b]: here [a] and [b] are already
     reduced, or [b] is [id_app a], which reduces to (a copy of) [a]. Prints
     only failures. *)
  let wrap s = tuple (List.init 12 (fun _ -> int) @ [s]) in
  let rv = Rec_var_ident.mk_fresh () and rv' = Rec_var_ident.mk_fresh () in
  let float64 = Layout.base Float64 in
  let cstr ?(name = "C") ?(kind = [| Some value |]) ?field_name
      ?(layout = Some value) ?field_uid arg =
    Shape.variant
      [ { name;
          constr_uid = None;
          kind;
          is_constant = false;
          args = [{ field_name; field_uid; field_value = arg, layout }]
        } ]
  in
  let check name a b expected =
    let s = tuple [wrap a; wrap b] in
    let r = reduce s in
    if not (Shape.equal r expected) then Printf.printf "%s: %s\n" name (shape r)
  in
  let pv name args =
    poly_variant [{ pv_constr_name = name; pv_constr_args = args }]
  in
  let uv ?(name = "U") ?variant_uid ?arg_name ?arg_uid ?(layout = value) arg =
    variant_unboxed ~variant_uid ~arg_uid name arg_name arg layout
  in
  let rcd ?(kind = Record_boxed) ?(name = "f") ?uid ?(layout = value) t =
    Shape.record kind [name, uid, t, layout]
  in
  (* The abstractions in different environments reduce to [abs x int]. *)
  check "abstraction environments"
    (app (abs y (abs x int)) ~arg:int)
    (app (abs y (abs x int)) ~arg:str_)
    (tuple [wrap (abs x int); wrap (abs x int)]);
  let different =
    [ "abstraction variables", abs x int, abs y int;
      "abstraction bodies", abs x int, abs x str_;
      "aliases", alias int, alias str_;
      "errors", error "a", error "b";
      "mu variables", mu rv int, mu rv' int;
      "mu bodies", mu rv int, mu rv str_;
      "rec vars", rec_var rv, rec_var rv';
      ( "mutrecs",
        mutrec (Ident.Map.singleton x int),
        mutrec (Ident.Map.singleton x str_) );
      "declaration projections", proj_decl int x, proj_decl int y;
      "constrs", constr x [int], constr y [int];
      "constr arguments", constr x [int], constr x [str_];
      "tuples", tuple [int], tuple [str_];
      "unboxed tuples", unboxed_tuple [int], unboxed_tuple [str_];
      "predefs", predef Array [int], predef Lazy_t [int];
      "predef arguments", predef Array [int], predef Array [str_];
      "poly variant names", pv "A" [int], pv "B" [int];
      "poly variant arguments", pv "A" [int], pv "A" [str_];
      "variant arguments", cstr int, cstr str_;
      "variant layouts", cstr int, cstr ~layout:(Some float64) int;
      "variant names", cstr int, cstr ~name:"D" int;
      "unboxed variant names", uv int, uv ~name:"V" int;
      "unboxed variant uids", uv int, uv ~variant_uid:u1 int;
      "unboxed variant field names", uv int, uv ~arg_name:"f" int;
      "unboxed variant field uids", uv int, uv ~arg_uid:u1 int;
      "unboxed variant layouts", uv int, uv ~layout:float64 int;
      "unboxed variant arguments", uv int, uv str_;
      "record kinds", rcd int, rcd ~kind:Record_floats int;
      "record field names", rcd int, rcd ~name:"g" int;
      "record field uids", rcd int, rcd ~uid:u1 int;
      "record field layouts", rcd int, rcd ~layout:float64 int;
      "record fields", rcd int, rcd str_;
      "at layouts", at_layout int value, at_layout int float64;
      "at layout shapes", at_layout int value, at_layout str_ value;
      ( "structures",
        str (Item.Map.singleton (Item.make "a" Value) int),
        str (Item.Map.singleton (Item.make "a" Value) str_) );
      "kinds", tuple [], unboxed_tuple [] ]
  in
  let same =
    [ "abstraction", abs x int;
      "alias", alias int;
      "error", error "a";
      "mu", mu rv int;
      "rec var", rec_var rv;
      "mutrec", mutrec (Ident.Map.singleton x int);
      "declaration projection", proj_decl int x;
      "constr", constr x [int];
      "tuple", tuple [int];
      "unboxed tuple", unboxed_tuple [int];
      "predef", predef Array [int];
      "arrow", arrow ();
      "poly variant", pv "A" [int];
      "variant", cstr int;
      "unboxed variant", uv int;
      "record", rcd int;
      "unknown", unknown_type ();
      "at layout", at_layout int value ]
  in
  List.iter
    (fun (name, a, b) -> check name a b (tuple [wrap a; wrap b]))
    different;
  List.iter
    (fun (name, a) -> check name a (id_app a) (tuple [wrap a; wrap a]))
    same
