(* Tests of [Shape] through its interface: uids, items, recursive variables,
   predefined types, equality, printing and the smart constructors. *)

open Shape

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

let layout l = Format_doc.asprintf "%a" Layout.format l

let base = Jkind_types.Sort.to_string_base

(* Check that [compare] orders [xs], which are listed in increasing order,
   consistently: [compare] is 0 exactly on the diagonal and antisymmetric.
   Prints only failures. *)
let check_order name compare print xs =
  List.iteri
    (fun i x ->
      List.iteri
        (fun j y ->
          let c = compare x y in
          let ok = if i < j then c < 0 else if i = j then c = 0 else c > 0 in
          if not ok
          then
            Printf.printf "%s: compare %s %s = %d\n" name (print x) (print y) c)
        xs)
    xs

let unit_info kind name =
  Unit_info.make_with_known_compilation_unit ~source_file:(name ^ ".ml") kind
    name
    (Compilation_unit.of_string name)

let () =
  section "uids";
  let cu = Uid.of_compilation_unit_id (Compilation_unit.of_string "A") in
  let cu_name =
    Uid.of_compilation_unit_name (Compilation_unit.Name.of_string "B")
  in
  let item_none = Uid.mk ~current_unit:None in
  let item_impl = Uid.mk ~current_unit:(Some (unit_info Impl "M")) in
  let item_intf = Uid.mk ~current_unit:(Some (unit_info Intf "M")) in
  let predef = Uid.of_predef_id (Ident.create_predef "int") in
  let unboxed = Uid.unboxed_version predef in
  let all =
    [ cu;
      cu_name;
      item_none;
      item_impl;
      item_intf;
      Uid.internal_not_actually_unique;
      predef;
      unboxed ]
  in
  List.iter
    (fun uid ->
      Printf.printf "%s: for_actual_declaration=%b\n" (to_string Uid.print uid)
        (Uid.for_actual_declaration uid))
    all;
  (* Uids of different kinds, and items with the same comp_unit and origin but
     different ids, compare in this order. *)
  check_order "uid" Uid.compare (to_string Uid.print)
    [cu; item_none; Uid.internal_not_actually_unique; predef; unboxed];
  check_order "items by id" Uid.compare (to_string Uid.print)
    [item_impl; item_intf];
  (* Two items with the same id differ by their comp_unit, then by their
     origin. *)
  Uid.reinit ();
  let x_impl = Uid.mk ~current_unit:(Some (unit_info Impl "X")) in
  Uid.reinit ();
  let y_impl = Uid.mk ~current_unit:(Some (unit_info Impl "Y")) in
  Uid.reinit ();
  let x_intf = Uid.mk ~current_unit:(Some (unit_info Intf "X")) in
  Printf.printf "same id: X/Y %b, impl/intf %b, X = X %b\n"
    (Uid.compare x_impl y_impl <> 0)
    (Uid.compare x_impl x_intf <> 0)
    (Uid.equal x_impl x_impl);
  Printf.printf "unboxed versions: %d\n"
    (compare (Uid.compare (Uid.unboxed_version cu) unboxed) 0);
  flush stdout;
  (match Uid.of_predef_id (Ident.create_local "int") with
  | _ -> print_endline "of_predef_id of a local ident: no error"
  | exception Misc.Fatal_error ->
    print_endline "of_predef_id of a local ident: fatal error");
  (* [output] writes the uid to a channel. *)
  let file = Filename.temp_file "uid" ".txt" in
  let oc = open_out file in
  Uid.output oc predef;
  close_out oc;
  let ic = open_in file in
  let len = in_channel_length ic in
  let contents = really_input_string ic len in
  close_in ic;
  Sys.remove file;
  (* CR-someday: [Uid.output] never flushes the formatter it creates, so it
     writes nothing; it should write "<predef:int>". *)
  Printf.printf "output: %S\n" contents

let () =
  section "recursive variables";
  Rec_var_ident.reinit ();
  Current_unit.unset ();
  let a = Rec_var_ident.mk_fresh () in
  let b = Rec_var_ident.mk_fresh () in
  Current_unit.set (unit_info Impl "M");
  Rec_var_ident.reinit ();
  let c = Rec_var_ident.mk_fresh () in
  Current_unit.unset ();
  Printf.printf "%s %s %s\n"
    (to_string Rec_var_ident.print a)
    (to_string Rec_var_ident.print b)
    (to_string Rec_var_ident.print c);
  Printf.printf "equal a a %b, a b %b, a c %b\n" (Rec_var_ident.equal a a)
    (Rec_var_ident.equal a b) (Rec_var_ident.equal a c);
  (* [a] and [c] have the same id but are from different units. *)
  check_order "rec var" Rec_var_ident.compare
    (to_string Rec_var_ident.print)
    [a; c; b];
  let env xs =
    List.fold_left (fun m (k, v) -> Rec_var_env.add k v m) Rec_var_env.empty xs
  in
  let m1 = env [a, 1; b, 2] and m2 = env [b, 2; a, 1] in
  let m3 = env [a, 1; b, 3] in
  Printf.printf "env equal: same %b, equal %b, different %b\n"
    (Rec_var_env.equal Int.equal m1 m1)
    (Rec_var_env.equal Int.equal m1 m2)
    (Rec_var_env.equal Int.equal m1 m3);
  Printf.printf "env hash of equal envs equal: %b\n"
    (Rec_var_env.hash Hashtbl.hash m1 = Rec_var_env.hash Hashtbl.hash m2)

let kinds : Sig_component_kind.t list =
  [ Value;
    Type;
    Constructor;
    Label;
    Unboxed_label;
    Module;
    Module_type;
    Extension_constructor;
    Class;
    Class_type;
    Jkind ]

let () =
  section "items";
  List.iter
    (fun kind ->
      let item = Item.make "x" kind in
      Printf.printf
        "%s: name=%s kind=%s in types=%b constructor=%b label=%b \
         unboxed_label=%b\n"
        (to_string Item.print item)
        (Item.name item)
        (Sig_component_kind.to_string (Item.kind item))
        (Sig_component_kind.can_appear_in_types kind)
        (Item.is_constructor item) (Item.is_label item)
        (Item.is_unboxed_label item))
    kinds;
  (* Items with the same name and different kinds are different. *)
  List.iter
    (fun k1 ->
      List.iter
        (fun k2 ->
          let c = Item.compare ("x", k1) ("x", k2)
          and c' = Item.compare ("x", k2) ("x", k1) in
          if c = 0 <> (k1 = k2) || compare c 0 <> -compare c' 0
          then
            Printf.printf "item compare %s %s = %d\n"
              (Sig_component_kind.to_string k1)
              (Sig_component_kind.to_string k2)
              c)
        kinds)
    kinds;
  let id = Ident.create_local "x" in
  List.iter
    (fun item -> print_endline (to_string Item.print item))
    [ Item.value id;
      Item.type_ id;
      Item.constr id;
      Item.label id;
      Item.unboxed_label id;
      Item.module_ id;
      Item.module_type id;
      Item.extension_constructor id;
      Item.class_ id;
      Item.class_type id;
      Item.jkind id ]

let simd : Predef.simd_vec_split list =
  [ Int8x16;
    Int16x8;
    Int32x4;
    Int64x2;
    Float16x8;
    Float32x4;
    Float64x2;
    Int8x32;
    Int16x16;
    Int32x8;
    Int64x4;
    Float16x16;
    Float32x8;
    Float64x4;
    Int8x64;
    Int16x32;
    Int32x16;
    Int64x8;
    Float16x32;
    Float32x16;
    Float64x8 ]

let unboxed : Predef.unboxed list =
  Predef.
    [ Unboxed_float;
      Unboxed_float32;
      Unboxed_nativeint;
      Unboxed_int64;
      Unboxed_int32;
      Unboxed_int16;
      Unboxed_int8;
      Unboxed_mask;
      Unboxed_unit ]
  @ List.map (fun s -> Predef.Unboxed_simd s) simd

let predefs : Predef.t list =
  Predef.
    [ Array;
      Bytes;
      Char;
      Extension_constructor;
      Float;
      Float32;
      Floatarray;
      Int;
      Int8;
      Int16;
      Int32;
      Int64;
      Lazy_t;
      Mask;
      Nativeint;
      String;
      Exception ]
  @ List.map (fun s -> Predef.Simd s) simd
  @ List.map (fun u -> Predef.Unboxed u) unboxed

let () =
  section "predefined types";
  (* [equal] is equality: every predefined type is equal to itself only. *)
  List.iteri
    (fun i p ->
      List.iteri
        (fun j q ->
          if Predef.equal p q <> (i = j)
          then
            Printf.printf "equal %s %s = %b\n" (Predef.to_string p)
              (Predef.to_string q) (Predef.equal p q))
        predefs)
    predefs;
  (* A vector type [<scalar><bits>x<lanes>] has [bits * lanes / 8] bytes, and
     its unboxed version has the layout of a vector of that many bits. *)
  List.iter
    (fun s ->
      let name = Predef.to_string (Predef.Simd s) in
      let x = String.index name 'x' in
      let digits = String.sub name 0 x in
      let i = ref (String.length digits) in
      while !i > 0 && digits.[!i - 1] >= '0' && digits.[!i - 1] <= '9' do
        decr i
      done;
      let bits =
        int_of_string (String.sub digits !i (String.length digits - !i))
      in
      let lanes =
        int_of_string (String.sub name (x + 1) (String.length name - x - 1))
      in
      let size = Predef.simd_vec_split_to_byte_size s in
      let expected_layout = Printf.sprintf "vec%d" (bits * lanes) in
      let unboxed_layout =
        layout (Predef.to_layout (Predef.Unboxed (Predef.Unboxed_simd s)))
      in
      if
        size <> bits * lanes / 8
        || unboxed_layout <> expected_layout
        || layout (Predef.to_layout (Predef.Simd s)) <> "value"
      then
        Printf.printf "%s: %d bytes, layouts %s %s\n" name size
          (layout (Predef.to_layout (Predef.Simd s)))
          unboxed_layout)
    simd;
  (* Boxed predefined types are values. *)
  List.iter
    (fun p ->
      match p with
      | Predef.Unboxed _ -> ()
      | _ ->
        if layout (Predef.to_layout p) <> "value"
        then
          Printf.printf "%s: %s\n" (Predef.to_string p)
            (layout (Predef.to_layout p)))
    predefs;
  List.iter
    (fun u ->
      match u with
      | Predef.Unboxed_simd _ -> ()
      | _ ->
        Printf.printf "%s: %s %s\n"
          (Predef.to_string (Predef.Unboxed u))
          (base (Predef.unboxed_type_to_base_layout u))
          (base (Predef.to_base_layout (Predef.Unboxed u))))
    unboxed;
  Printf.printf "int: %s\n" (base (Predef.to_base_layout Predef.Int));
  print_endline (to_string Predef.print Predef.Exception)

(* Shapes used below. *)
let uid1 = Uid.of_compilation_unit_id (Compilation_unit.of_string "U1")

let uid2 = Uid.of_compilation_unit_id (Compilation_unit.of_string "U2")

let x = Ident.create_local "x"

let y = Ident.create_local "y"

let t_id = Ident.create_local "t"

let u_id = Ident.create_local "u"

let int = predef Int []

let str_ = predef String []

let rv = Rec_var_ident.mk_fresh ()

let value = Layout.scannable

let float64 = Layout.base Float64

let constructor ?(name = "C") ?(field_name = None) ?(kind = [| Some value |])
    ?(is_constant = false) arg =
  { name;
    constr_uid = None;
    kind;
    is_constant;
    args = [{ field_name; field_uid = None; field_value = arg }]
  }

(* Shapes whose hashes only see the start of their lists: two lists of more than
   ten shapes that differ only at the end have the same hash. *)
let long last = List.init 12 (fun _ -> int) @ [last]

let () =
  section "equality";
  (* Each case is two shapes built separately, and whether they are equal.
     Different shapes are chosen so that their hashes are equal, so that [equal]
     must compare their contents. *)
  let cases =
    [ "var", var uid1 x, var uid1 x, true;
      "alias", alias int, alias int, true;
      "error", error "e", error "e", true;
      "abs", abs x int, abs x int, true;
      "abs, different variables", abs x int, abs y int, false;
      "app", app int ~arg:str_, app int ~arg:str_, true;
      ( "app, different arguments",
        app int ~arg:(tuple (long int)),
        app int ~arg:(tuple (long str_)),
        false );
      ( "app, different functions",
        app (tuple (long int)) ~arg:int,
        app (tuple (long str_)) ~arg:int,
        false );
      "leaf", leaf uid1, leaf uid1, true;
      "mu", mu rv int, mu rv int, true;
      "rec var", rec_var rv, rec_var rv, true;
      ( "struct",
        str (Item.Map.singleton (Item.value x) int),
        str (Item.Map.singleton (Item.value x) int),
        true );
      ( "proj",
        proj (var uid1 x) (Item.value y),
        proj (var uid1 x) (Item.value y),
        true );
      ( "proj, different items",
        proj (var uid1 x) (Item.value y),
        proj (var uid1 x) (Item.type_ y),
        false );
      ( "proj, different structures",
        proj (tuple (long int)) (Item.value y),
        proj (tuple (long str_)) (Item.value y),
        false );
      ( "proj, different uids",
        proj ~uid:uid1 (var uid1 x) (Item.value y),
        proj ~uid:uid2 (var uid1 x) (Item.value y),
        false );
      "comp unit", comp_unit "A", comp_unit "A", true;
      "constr", constr t_id [int], constr t_id [int], true;
      ( "constr, different arguments",
        constr t_id (long int),
        constr t_id (long str_),
        false );
      ( "mutrec",
        mutrec (Ident.Map.singleton t_id int),
        mutrec (Ident.Map.singleton t_id int),
        true );
      "proj decl", proj_decl int t_id, proj_decl int t_id, true;
      ( "proj decl, different declarations",
        proj_decl int t_id,
        proj_decl int u_id,
        false );
      ( "proj decl, different shapes",
        proj_decl (tuple (long int)) t_id,
        proj_decl (tuple (long str_)) t_id,
        false );
      "tuple", tuple [int], tuple [int], true;
      "tuple, different elements", tuple (long int), tuple (long str_), false;
      "unboxed tuple", unboxed_tuple [int], unboxed_tuple [int], true;
      "predef", predef Array [int], predef Array [int], true;
      ( "predef, different arguments",
        predef Array (long int),
        predef Array (long str_),
        false );
      "arrow", arrow (), arrow (), true;
      ( "poly variant",
        poly_variant [{ pv_constr_name = "A"; pv_constr_args = [int] }],
        poly_variant [{ pv_constr_name = "A"; pv_constr_args = [int] }],
        true );
      ( "poly variant, different arguments",
        poly_variant [{ pv_constr_name = "A"; pv_constr_args = long int }],
        poly_variant [{ pv_constr_name = "A"; pv_constr_args = long str_ }],
        false );
      ( "variant",
        variant [constructor (int, Some value)],
        variant [constructor (int, Some value)],
        true );
      ( "variant, different layouts",
        variant
          (List.init 12 (fun _ -> constructor (int, Some value))
          @ [constructor (int, Some value)]),
        variant
          (List.init 12 (fun _ -> constructor (int, Some value))
          @ [constructor (int, Some float64)]),
        false );
      ( "variant, different arguments",
        variant
          (List.init 12 (fun _ -> constructor (int, Some value))
          @ [constructor (int, Some value)]),
        variant
          (List.init 12 (fun _ -> constructor (int, Some value))
          @ [constructor (str_, Some value)]),
        false );
      ( "variant, different field names",
        variant
          (List.init 12 (fun _ -> constructor (int, Some value))
          @ [constructor (int, Some value)]),
        variant
          (List.init 12 (fun _ -> constructor (int, Some value))
          @ [constructor ~field_name:(Some "f") (int, Some value)]),
        false );
      ( "variant, different constructor names",
        variant
          (List.init 12 (fun _ -> constructor (int, Some value))
          @ [constructor (int, Some value)]),
        variant
          (List.init 12 (fun _ -> constructor (int, Some value))
          @ [constructor ~name:"D" (int, Some value)]),
        false );
      ( "variant, different representations",
        variant
          (List.init 12 (fun _ -> constructor (int, Some value))
          @ [constructor (int, Some value)]),
        variant
          (List.init 12 (fun _ -> constructor (int, Some value))
          @ [constructor ~kind:[| None |] (int, Some value)]),
        false );
      ( "variant, different constancy",
        variant
          (List.init 12 (fun _ -> constructor (int, Some value))
          @ [constructor (int, Some value)]),
        variant
          (List.init 12 (fun _ -> constructor (int, Some value))
          @ [constructor ~is_constant:true (int, Some value)]),
        false );
      ( "unboxed variant",
        variant_unboxed ~variant_uid:None ~arg_uid:None "C" (Some "f") int value,
        variant_unboxed ~variant_uid:None ~arg_uid:None "C" (Some "f") int value,
        true );
      ( "record",
        record Record_boxed ["f", None, int, value],
        record Record_boxed ["f", None, int, value],
        true );
      ( "record, different fields",
        record Record_boxed
          (List.init 12 (fun _ -> "f", None, int, value)
          @ ["f", None, int, value]),
        record Record_boxed
          (List.init 12 (fun _ -> "f", None, int, value)
          @ ["g", None, int, value]),
        false );
      "unknown", unknown_type (), unknown_type (), true;
      "at layout", at_layout int value, at_layout int value, true;
      "approximated", proj (leaf uid1) (Item.value x), leaf uid1, false;
      "different kinds", tuple [], unboxed_tuple [], false ]
  in
  List.iter
    (fun (name, a, b, expected) ->
      if Shape.equal a b <> expected || Shape.equal b a <> expected
      then Printf.printf "%s: equal = %b\n" name (not expected))
    cases;
  (* Record kinds. *)
  let kinds =
    [ Record_unboxed;
      Record_unboxed_product;
      Record_boxed;
      Record_mixed [| value |];
      Record_mixed [| float64 |];
      Record_floats ]
  in
  List.iteri
    (fun i k1 ->
      List.iteri
        (fun j k2 ->
          if equal_record_kind k1 k2 <> (i = j)
          then Printf.printf "record kinds %d %d: equal = %b\n" i j (i <> j))
        kinds)
    kinds

let () =
  section "printing";
  let cases =
    [ "nested abstractions", abs x (abs y (var uid1 x));
      "abstraction with a uid", abs ~uid:uid1 x (abs y (var uid1 x));
      "leaf", leaf uid1;
      "leaf without uid", leaf' None;
      "mu", mu rv (tuple [int; rec_var rv]);
      "rec var with a uid", rec_var ~uid:uid1 rv;
      "proj", proj (var uid1 x) (Item.value y);
      "proj with a uid", proj ~uid:uid2 (var uid1 x) (Item.value y);
      "comp unit", comp_unit "A";
      "empty struct", str Item.Map.empty;
      "struct", str ~uid:uid1 (Item.Map.singleton (Item.value x) int);
      "alias", alias ~uid:uid1 int;
      "error", error "message";
      "predef with arguments", predef Array [int; str_];
      ( "poly variant",
        poly_variant
          [ { pv_constr_name = "A"; pv_constr_args = [int; str_] };
            { pv_constr_name = "B"; pv_constr_args = [] } ] );
      ( "unboxed variant",
        variant_unboxed ~variant_uid:(Some uid1) ~arg_uid:(Some uid2) "C"
          (Some "f") int value );
      ( "unboxed variant without a field name",
        variant_unboxed ~variant_uid:None ~arg_uid:None "C" None int value );
      "proj decl", proj_decl (mutrec (Ident.Map.singleton t_id int)) t_id;
      "proj decl with a uid", proj_decl ~uid:uid1 int t_id;
      "approximated", proj (leaf uid1) (Item.value x);
      "unknown", unknown_type ~uid:uid1 ();
      "at layout", at_layout (unknown_type ()) float64 ]
  in
  List.iter (fun (name, s) -> Printf.printf "%s: %s\n" name (shape s)) cases;
  List.iter
    (fun kind ->
      Printf.printf "record %s\n"
        (shape (record kind ["f", Some uid1, int, value])))
    [ Record_unboxed;
      Record_unboxed_product;
      Record_boxed;
      Record_mixed [| value |];
      Record_floats ]

let () =
  section "constructors";
  (* [set_uid] sets the uid of every kind of shape, keeping its contents. *)
  let shapes =
    [ var uid1 x;
      abs x int;
      app int ~arg:int;
      str Item.Map.empty;
      alias int;
      leaf uid1;
      proj (var uid1 x) (Item.value y);
      comp_unit "A";
      error "e";
      mu rv int;
      rec_var rv;
      constr t_id [];
      tuple [];
      unboxed_tuple [];
      int;
      arrow ();
      poly_variant [];
      variant [];
      variant_unboxed ~variant_uid:None ~arg_uid:None "C" None int value;
      record Record_boxed [];
      mutrec Ident.Map.empty;
      proj_decl int t_id;
      unknown_type ();
      at_layout int value ]
  in
  List.iter
    (fun s ->
      let s' = set_uid s uid2 in
      let s'' = set_uid_if_none s' uid1 in
      let contents_kept = Shape.equal (set_uid s' uid1) (set_uid s uid1) in
      if s'.uid <> Some uid2 || s''.uid <> Some uid2 || not contents_kept
      then Printf.printf "set_uid %s: %s\n" (shape s) (shape s'))
    shapes;
  Printf.printf "set_uid_if_none on a shape without uid: %s\n"
    (shape (set_uid_if_none int uid1));
  Printf.printf "strip_head_aliases: %s\n"
    (shape (strip_head_aliases (alias (alias ~uid:uid1 (tuple [int; str_])))));
  Printf.printf "strip_head_aliases without alias: %s\n"
    (shape (strip_head_aliases (tuple [alias int; str_])));
  Printf.printf "set_approximated: %b %b\n"
    (set_approximated ~approximated:true int).approximated
    (set_approximated ~approximated:false (proj (leaf uid1) (Item.value x)))
      .approximated;
  (* The [_proj] functions of [Map] add the projection of a shape. *)
  let m = str ~uid:uid1 Item.Map.empty in
  List.iter
    (fun (add, item) ->
      let map = add Map.empty x m in
      if not (Shape.equal (Item.Map.find item map) (proj m item))
      then Printf.printf "%s: wrong projection\n" (to_string Item.print item))
    Map.
      [ add_value_proj, Item.value x;
        add_type_proj, Item.type_ x;
        add_constr_proj, Item.constr x;
        add_label_proj, Item.label x;
        add_unboxed_label_proj, Item.unboxed_label x;
        add_module_proj, Item.module_ x;
        add_module_type_proj, Item.module_type x;
        add_extcons_proj, Item.extension_constructor x;
        add_class_proj, Item.class_ x;
        add_class_type_proj, Item.class_type x;
        add_jkind_proj, Item.jkind x ];
  (* Projecting a missing item out of a structure gives the structure,
     approximated. *)
  Printf.printf "missing item: %s\n"
    (shape (proj (str ~uid:uid1 Item.Map.empty) (Item.value x)))

let () =
  section "shapes of paths";
  (* [find_shape] returns a leaf named after the namespace and identifier, so
     that the result shows how each path was looked up. *)
  let find_shape ns id =
    comp_unit (Sig_component_kind.to_string ns ^ " " ^ Ident.name id)
  in
  let m = Ident.create_local "M" and t = Ident.create_local "t" in
  let mt = Path.Pdot (Pident m, "t") in
  let cases : (string * Sig_component_kind.t * Path.t) list =
    [ "M.t.C", Constructor, Pextra_ty (mt, Pcstr_ty "C");
      "M.t.lbl", Label, Pextra_ty (mt, Pcstr_ty "lbl");
      ( "M.t.C.lbl",
        Label,
        Pextra_ty (Pextra_ty (mt, Pcstr_ty "C"), Pcstr_ty "lbl") );
      ( "t#.lbl",
        Unboxed_label,
        Pextra_ty (Pextra_ty (Pident t, Punboxed_ty), Pcstr_ty "lbl") );
      "t.lbl#", Unboxed_label, Pextra_ty (Pident t, Pcstr_ty "lbl");
      "extension constructor E", Type, Pextra_ty (Pident t, Pext_ty);
      "t#", Type, Pextra_ty (Pident t, Punboxed_ty);
      "F(M)", Module, Papply (Pident t, Pident m) ]
  in
  List.iter
    (fun (name, namespace, path) ->
      Printf.printf "%s: %s\n" name
        (shape (of_path ~find_shape ~namespace path)))
    cases

(* Two shapes [make_a i] and [make_b j], for different [i] and [j], with the
   same hash. *)
let colliding ?make_b make_a =
  let make_b = Option.value make_b ~default:make_a in
  let seen = Hashtbl.create 100_000 in
  let rec search i =
    if i > 1_000_000
    then None
    else
      let a = make_a i and b = make_b i in
      match Hashtbl.find_opt seen (Shape.hash b) with
      | Some a' -> Some (a', b)
      | None ->
        Hashtbl.add seen (Shape.hash a) a;
        search (i + 1)
  in
  search 0

let () =
  section "equality of shapes with the same hash";
  (* Shapes are compared by hash first; these different shapes are found to have
     the same hash, so [equal] must compare their contents. *)
  let cases =
    [ ( "projections of different items",
        (fun i -> proj (var uid1 x) (Item.make (string_of_int i) Value)),
        None );
      ( "projections of different declarations",
        (fun i -> proj_decl int (Ident.create_local (string_of_int i))),
        None );
      ( "different kinds",
        (fun i -> comp_unit (string_of_int i)),
        Some (fun i -> error (string_of_int i)) ) ]
  in
  List.iter
    (fun (name, make_a, make_b) ->
      match colliding ?make_b make_a with
      | None -> Printf.printf "%s: no collision found\n" name
      | Some (a, b) -> Printf.printf "%s: equal = %b\n" name (Shape.equal a b))
    cases

let () =
  section "printing types";
  let cases =
    [ "constr", constr t_id [int; tuple [int; str_]];
      "unboxed tuple", unboxed_tuple [int; str_];
      "arrow", arrow ();
      ( "variant",
        variant ~uid:uid1
          [ { name = "A";
              constr_uid = Some uid2;
              kind = [||];
              is_constant = true;
              args = []
            };
            { name = "B";
              constr_uid = None;
              kind = [| Some value; Some value |];
              is_constant = false;
              args =
                [ { field_name = None;
                    field_uid = Some uid2;
                    field_value = int, Some value
                  };
                  { field_name = Some "f";
                    field_uid = Some uid1;
                    field_value = tuple [int; str_], Some value
                  } ]
            } ] );
      "app_list", app_list (var uid1 x) [int; str_];
      "abs_list", abs_list int [x; y] ]
  in
  List.iter (fun (name, s) -> Printf.printf "%s: %s\n" name (shape s)) cases
