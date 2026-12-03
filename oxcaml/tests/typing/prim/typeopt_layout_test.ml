(* [Typeopt]'s computations of layouts, through its interface, in cases that
   programs can't reach: sorts whose extensions are disabled (programs can't
   name the types, so these only arise from types defined with the extensions
   enabled), and misuses such as the return layout of a non-function. Errors are
   printed as the compiler reports them. *)

let () = ignore Printtyp.type_expr

let attempt name f =
  match f () with
  | () -> Format.printf "%s: ok@." name
  | exception Misc.Fatal_error -> Format.printf "%s: fatal error@." name
  | exception exn -> (
    (* CR-someday: the error for a [vec512] sort with stable SIMD fails an
       assertion when reported. *)
    match
      match Location.error_of_exn exn with
      | Some (`Ok report) -> Format.asprintf "%a" Location.print_report report
      | _ -> raise exn
    with
    | s -> Format.printf "%s:@.%s@." name s
    | exception Assert_failure _ ->
      Format.printf "%s: assertion failure when reporting the error@." name)

let base b = Jkind.Sort.Const.base b

let consts : (string * Jkind.Sort.Const.t) list =
  [ "void", base Void;
    "float32", base Float32;
    "vec128", base Vec128;
    "float64", base Float64;
    "untagged_immediate", base Untagged_immediate;
    "product", Jkind.Sort.Const.product [base Scannable; base Scannable] ]

let layouts_of_sorts () =
  List.iter
    (fun (name, c) ->
      attempt name (fun () -> ignore (Typeopt.layout_of_sort Location.none c)))
    consts

let typecheck src =
  let lexbuf = Lexing.from_string src in
  Location.init lexbuf "test.ml";
  let str = Parse.implementation lexbuf in
  let _, _, _, _, _, env =
    Typemod.type_structure (Lazy.force Env.initial) str
  in
  env

(* Value kinds and array kinds of types that are not values, or whose layouts
   are not known: typing only asks for them on types it has checked. *)
let value_kinds () =
  Language_extension.enable Layouts Language_extension.Alpha;
  let env =
    typecheck
      "kind_ k type abstract_kind : k type any_layout : any\n\
       type a8 : bits8 addressable\n\
       external prim : int -> int = \"%identity\"\n\
       type ('a, 'b, 'c) ba"
  in
  let constr name =
    let p, _ = Env.find_type_by_name (Longident.Lident name) env in
    Btype.newgenty (Tconstr (p, [], ref Types.Mnil))
  in
  let missing_path =
    Path.Pdot (Path.Pident (Ident.create_persistent "Missing"), "t")
  in
  let missing_layout =
    Btype.newgenty
      (Tof_kind (Jkind.Builtin.any ~why:(Missing_cmi missing_path)))
  in
  let unboxed_float = Predef.type_unboxed_float in
  attempt "value kind of float#" (fun () ->
      ignore (Typeopt.value_kind env Location.none unboxed_float));
  attempt "value kind of a missing type" (fun () ->
      ignore (Typeopt.value_kind env Location.none missing_layout));
  attempt "value field of a missing type" (fun () ->
      ignore
        (Typeopt.refine_mixed_block_element env Location.none missing_layout
           (Value Lambda.generic_value)));
  attempt "array of an abstract kind" (fun () ->
      ignore
        (Typeopt.array_kind_of_elt env Location.none (constr "abstract_kind")));
  attempt "array of any" (fun () ->
      ignore (Typeopt.array_kind_of_elt env Location.none (constr "any_layout")));
  (* Addressable layouts in arrays of unboxed products. *)
  let product tys =
    Btype.newgenty (Tunboxed_tuple (List.map (fun ty -> None, ty) tys))
  in
  attempt "array of an addressable bits8 and a string" (fun () ->
      ignore
        (Typeopt.array_kind_of_elt env Location.none
           (product [constr "a8"; Predef.type_string])));
  attempt "array of an addressable bits8 and an int" (fun () ->
      ignore
        (Typeopt.array_kind_of_elt env Location.none
           (product [constr "a8"; Predef.type_int])));
  (* The compiler never builds nested quantifications. *)
  let iarray =
    Btype.newgenty
      (Tconstr (Predef.path_iarray, [Predef.type_int], ref Types.Mnil))
  in
  let poly ty = Btype.newgenty (Tpoly (ty, [])) in
  Format.printf "mutability of a doubly quantified immutable array: %s@."
    (match Typeopt.array_type_mut env (poly (poly iarray)) with
    | Mutable -> "mutable"
    | Immutable | Immutable_unique -> "immutable");
  (* Translation only asks to specialize unknown kinds and layouts. *)
  let ba =
    let p, _ = Env.find_type_by_name (Longident.Lident "ba") env in
    let i = Predef.type_int in
    Btype.newgenty (Tconstr (p, [i; i; i], ref Types.Mnil))
  in
  let kind, layout =
    Typeopt.bigarray_specialize_kind_and_layout env ~kind:Pbigarray_float64
      ~layout:Pbigarray_c_layout ba
  in
  Format.printf "known bigarray kind and layout kept: %b@."
    (kind = Lambda.Pbigarray_float64 && layout = Lambda.Pbigarray_c_layout)

let () = value_kinds ()

(* Array kinds of elements whose layouts are sort variables of layout
   polymorphism, which translation never asks for. *)
let sort_variables () =
  Language_extension.enable Layout_poly Language_extension.Alpha;
  let env =
    typecheck
      "let poly_ id x = x\n\
       let univ : ((repr_ 'a). 'a -> unit) -> unit = fun _ -> ()\n\
       type s = A"
  in
  let rec arg ty =
    match Types.get_desc ty with
    | Tarrow (_, a, _, _) -> a
    | Trepr (ty, _) | Tpoly (ty, _) -> arg ty
    | _ -> assert false
  in
  let value_type name =
    (snd (Env.find_value_by_name (Longident.Lident name) env)).val_type
  in
  let s =
    let p, _ = Env.find_type_by_name (Longident.Lident "s") env in
    Btype.newgenty (Tconstr (p, [], ref Types.Mnil))
  in
  let array_of name ty =
    attempt name (fun () ->
        ignore (Typeopt.array_kind_of_elt env Location.none ty))
  in
  let product ty =
    Btype.newgenty (Tunboxed_tuple [None, ty; None, Predef.type_string])
  in
  let ignorable_product ty =
    Btype.newgenty (Tunboxed_tuple [None, ty; None, s])
  in
  List.iter
    (fun (name, ty) ->
      array_of name ty;
      array_of (name ^ " in a product") (product ty);
      array_of (name ^ " in an ignorable product") (ignorable_product ty))
    ["genvar", arg (value_type "id"); "univar", arg (arg (value_type "univ"))]

let () = sort_variables ()

let () =
  Language_extension.disable_all ();
  Format.printf "--- without extensions@.";
  layouts_of_sorts ();
  (* The type is printed in the error. *)
  let env = typecheck "type t = int" in
  let t, _ = Env.find_type_by_name (Longident.Lident "t") env in
  let ty = Btype.newgenty (Tconstr (t, [], ref Types.Mnil)) in
  attempt "void, with a type" (fun () ->
      ignore (Typeopt.layout env Location.none (base Void) ty));
  attempt "float64, not void" (fun () ->
      ignore (Typeopt.layout_of_non_void_sort (base Float64)));
  Language_extension.enable Layouts Language_extension.Stable;
  Format.printf "--- with layouts only@.";
  layouts_of_sorts ();
  Language_extension.enable SIMD Language_extension.Stable;
  Format.printf "--- with layouts and stable SIMD@.";
  attempt "vec512" (fun () ->
      ignore (Typeopt.layout_of_sort Location.none (base Vec512)));
  attempt "univar" (fun () ->
      ignore
        (Typeopt.layout_of_sort Location.none
           (Jkind.Sort.Const.univar { name = None })));
  attempt "return of a non-function" (fun () ->
      ignore
        (Typeopt.function_return_layout env Location.none (base Scannable) ty));
  attempt "second return of a non-function" (fun () ->
      ignore
        (Typeopt.function2_return_layout env Location.none (base Scannable) ty))
