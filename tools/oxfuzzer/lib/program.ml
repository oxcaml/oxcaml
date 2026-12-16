(* Final program lowering from the generator IR into OxCaml code. *)
open Asttypes
open Parsetree_helpers
module Binding = Ir.Binding
module Eff = Ir.Eff
module Exn = Ir.Exn
module Expr = Ir.Expr
module Function = Ir.Function
module Name = Ir.Name
module NumberTy = Ir.NumberTy
module Statement = Ir.Statement
module Sum = Ir.Sum
module Ty = Ir.Ty

type t =
  { swarm : Config.Swarm.t;
    record_types : Ty.record list;
    exceptions : Exn.t list;
    effects : Eff.t list;
    variant_types : Ty.variant list;
    functions : Function.t list;
    toplevel_decls : (Binding.t * Expr.t) list;
    toplevel_statement : Statement.t
  }

let create ~swarm ~record_types ~exceptions ~effects ~variant_types ~functions
    ~toplevel_decls ~toplevel_statement =
  { swarm;
    record_types;
    exceptions;
    effects;
    variant_types;
    functions;
    toplevel_decls;
    toplevel_statement
  }

let is_floating_point_to_integral ~from ~to_ =
  NumberTy.is_floating_point from && not (NumberTy.is_floating_point to_)

(* CR-someday xclerc: Optimize the prelude for faster compilation. Some
   possibilities are precompiling the prelude into a .cmxa file and only linking
   it during fuzzing, possibly only emitting the subset of functions that are
   needed. *)
let unsafe_converter_name ~from ~to_ =
  "unsafe_" ^ NumberTy.converter_name ~from ~to_

let conversions number_types =
  let conversion from to_ =
    let from_name = NumberTy.to_string from in
    let to_name = NumberTy.to_string to_ in
    let primitive_name = Format.sprintf "%%%s_of_%s" to_name from_name in
    let function_name =
      if is_floating_point_to_integral ~from ~to_
      then unsafe_converter_name ~from ~to_
      else NumberTy.converter_name ~from ~to_
    in
    let conversion_type =
      Ast_helper.Typ.arrow Nolabel (NumberTy.to_code from)
        (NumberTy.to_code to_) [] []
    in
    Ast_helper.Str.primitive
      (Ast_helper.Val.mk (loc function_name) conversion_type
         ~prim:[primitive_name])
  in
  List.concat_map
    (fun from ->
      List.filter_map
        (fun to_ ->
          if NumberTy.equal from to_ then None else Some (conversion from to_))
        number_types)
    number_types

let integral_bound_name base =
  String.lowercase_ascii (NumberTy.Base.to_module base)

let integral_size (base : NumberTy.Base.t) =
  match base with
  | Int -> qualified_ident "Sys" "int_size"
  | Nativeint -> qualified_ident "Nativeint" "size"
  | Int64 -> int 64
  | Int32 -> int 32
  | Int16 -> int 16
  | Int8 -> int 8
  | Float | Float32 ->
    Misc.fatal_errorf "Program.integral_size: expected an integral type"

(* Float-to-integer primitives are unspecified for NaN and out-of-range inputs.
   These wrappers map NaN to zero and saturate infinities and overflow. *)
let integral_bounds =
  let value name expr =
    Ast_helper.Str.value Nonrecursive
      [Ast_helper.Vb.mk (Ast_helper.Pat.var (loc name)) expr]
  in
  let bounds base =
    let name = integral_bound_name base in
    let upper_name = name ^ "_upper_bound" in
    let lower_name = name ^ "_lower_bound" in
    let exponent = op "-" [integral_size base; int 1] in
    let upper =
      apply
        (qualified_ident "Float" "ldexp")
        [Ast_helper.Exp.constant (Ast_helper.Const.float "1.0"); exponent]
    in
    let lower = op "~-." [ident upper_name] in
    [value upper_name upper; value lower_name lower]
  in
  List.concat_map
    (fun base ->
      if NumberTy.Base.is_floating_point base then [] else bounds base)
    NumberTy.Base.all

let integral_value (to_ : NumberTy.t) value =
  let value = qualified_ident (NumberTy.Base.to_module to_.base) value in
  if to_.unboxed
  then
    apply
      (ident (NumberTy.converter_name ~from:(NumberTy.boxed to_.base) ~to_))
      [value]
  else value

let float_for_comparison from expr =
  let boxed_float = NumberTy.boxed Float in
  if NumberTy.equal from boxed_float
  then expr
  else apply (ident (NumberTy.converter_name ~from ~to_:boxed_float)) [expr]

let float_to_integral_conversions number_types =
  let wrapper (from : NumberTy.t) (to_ : NumberTy.t) =
    let x = ident "x" in
    let x_for_comparison = ident "x_for_comparison" in
    let bound_name = integral_bound_name to_.base in
    let compare_to_bound comparison suffix =
      op comparison
        [ apply
            (qualified_ident "Float" "compare")
            [x_for_comparison; ident (bound_name ^ suffix)];
          int 0 ]
    in
    let body =
      Ast_helper.Exp.ifthenelse
        (apply (qualified_ident "Float" "is_nan") [x_for_comparison])
        (integral_value to_ "zero")
        (Some
           (Ast_helper.Exp.ifthenelse
              (compare_to_bound ">=" "_upper_bound")
              (integral_value to_ "max_int")
              (Some
                 (Ast_helper.Exp.ifthenelse
                    (compare_to_bound "<" "_lower_bound")
                    (integral_value to_ "min_int")
                    (Some (apply (ident (unsafe_converter_name ~from ~to_)) [x]))))))
    in
    let body =
      Ast_helper.Exp.let_ Immutable Nonrecursive
        [ Ast_helper.Vb.mk
            (Ast_helper.Pat.var (loc "x_for_comparison"))
            (float_for_comparison from x) ]
        body
    in
    Ast_helper.Str.value Nonrecursive
      [ Ast_helper.Vb.mk
          (Ast_helper.Pat.var (loc (NumberTy.converter_name ~from ~to_)))
          (function_ [value_param (Ast_helper.Pat.var (loc "x"))] body) ]
  in
  List.concat_map
    (fun from ->
      List.filter_map
        (fun to_ ->
          if is_floating_point_to_integral ~from ~to_
          then Some (wrapper from to_)
          else None)
        number_types)
    number_types

(* We check floats for equality by testing if their bits are equal. This is
   correct unless they are NaN, which is why before comparing, we run
   [canonicalize_nan] to cast NaNs to a common representation. *)
let canon_nan_name = "canonicalize_nan"

let canonicalize_nan =
  let x = ident "x" in
  let body =
    Ast_helper.Exp.ifthenelse
      (apply (qualified_ident "Float" "is_nan") [x])
      (qualified_ident "Float" "nan")
      (Some x)
  in
  Ast_helper.Str.value Nonrecursive
    [ Ast_helper.Vb.mk
        (Ast_helper.Pat.var (loc canon_nan_name))
        (function_ [value_param (Ast_helper.Pat.var (loc "x"))] body) ]

(* Produce an expression, which prints the value of the numeric expression [e]
   of type [nty] *)
let print_number nty e =
  let fmt, arg =
    if NumberTy.is_floating_point nty
    then
      ( "%h ",
        apply (ident canon_nan_name)
          [Expr.convert_num ~from:nty ~to_:(NumberTy.boxed Float) e] )
    else "%Ld ", Expr.convert_num ~from:nty ~to_:(NumberTy.boxed Int64) e
  in
  apply
    (qualified_ident "Printf" "printf")
    [Ast_helper.Exp.constant (Ast_helper.Const.string fmt); arg]

(* Keep in sync with [LIBRARIES] in oxfuzzer.py. *)
let libraries = ["stdlib_upstream_compatible"; "stdlib_stable"]

let array_primitives =
  let open Parsetree in
  let any =
    { pjka_loc = Location.none; pjka_desc = Pjk_abbreviation (lid "any") }
  in
  let separable =
    { pjka_loc = Location.none;
      pjka_desc = Pjk_mod (any, [loc (Pmode "separable")])
    }
  in
  let a = Ast_helper.Typ.var "a" None in
  let array = Ast_helper.Typ.constr (lid "array") [a] in
  (* An array that can be local. The primitives return global elements, as
     programs only read elements that can be global from local arrays. *)
  let array_arg =
    Ast_helper.Typ.constr
      ~attrs:[Ast_helper.Attr.mk (loc "local_opt") (PStr [])]
      (lid "array") [a]
  in
  let int = Ast_helper.Typ.constr (lid "int") [] in
  let unit = Ast_helper.Typ.constr (lid "unit") [] in
  let external_ name primitive args result =
    let typ =
      List.fold_right
        (fun arg result -> Ast_helper.Typ.arrow Nolabel arg result [] [])
        args result
    in
    Ast_helper.Str.primitive
      (Ast_helper.Val.mk
         ~attrs:[Ast_helper.Attr.mk (loc "layout_poly") (PStr [])]
         ~prim:[primitive] (loc name)
         (Ast_helper.Typ.poly [loc "a", Some separable] typ))
  in
  [ external_ "array_make" "%makearray_dynamic" [int; a] array;
    external_ "array_get" "%array_safe_get" [array_arg; int] a;
    external_ "array_set" "%array_safe_set" [array_arg; int; a] unit;
    external_ "array_length" "%array_length" [array_arg] int;
    external_ "array_blit" "%arrayblit" [array; int; array; int; int] unit ]

let record_declarations records =
  let declaration (record : Ty.record) =
    let fields =
      List.map
        (fun (field : Ty.field) ->
          let mut =
            if field.is_mutable && not record.unboxed
            then Mutable
            else Immutable
          in
          Ast_helper.Type.field ~mut
            (loc (Ty.field_name record field))
            (Ty.to_code field.ty))
        record.fields
    in
    let kind =
      if record.unboxed
      then Parsetree.Ptype_record_unboxed_product fields
      else Parsetree.Ptype_record fields
    in
    Ast_helper.Str.type_ Recursive
      [Ast_helper.Type.mk ~kind (loc (Ty.record_name record))]
  in
  List.map declaration records

let constructor_declaration variant (constructor : Ty.constructor) =
  let args =
    List.map
      (fun ty -> Ast_helper.Type.constructor_arg (Ty.to_code ty))
      constructor.args
  in
  Ast_helper.Type.constructor ~args:(Parsetree.Pcstr_tuple args)
    (loc (Ty.constructor_name variant constructor))

let variant_declarations variants =
  let declaration (variant : Ty.variant) =
    let constructors =
      List.map (constructor_declaration variant) variant.constructors
    in
    Ast_helper.Str.type_ Nonrecursive
      [ Ast_helper.Type.mk ~kind:(Parsetree.Ptype_variant constructors)
          (loc (Ty.variant_name variant)) ]
  in
  List.map declaration variants

let rec print_value path ty expr =
  match ty with
  | Ty.Number nty -> print_number nty expr
  | Ty.Array (element_ty, dimensions) ->
    let rec print_elements depth dimensions array =
      match dimensions with
      | [] -> print_value path element_ty array
      | _ :: rest ->
        let index = path ^ "_index_" ^ string_of_int depth in
        Ast_helper.Exp.for_
          (Ast_helper.Pat.var (loc index))
          (int 0)
          (op "-" [apply (ident "array_length") [array]; int 1])
          Upto
          (print_elements (depth + 1) rest
             (apply (ident "array_get") [array; ident index]))
    in
    print_elements 0 dimensions expr
  | Ty.Unboxed_tuple components ->
    let components =
      List.mapi
        (fun index ty -> Format.sprintf "%s_component_%d" path index, ty)
        components
    in
    let pattern =
      Ast_helper.Pat.unboxed_tuple
        (List.map
           (fun (name, _) -> None, Ast_helper.Pat.var (loc name))
           components)
        Closed
    in
    let body =
      List.fold_right
        (fun (name, ty) body ->
          Ast_helper.Exp.sequence (print_value name ty (ident name)) body)
        components unit_
    in
    Ast_helper.Exp.let_ Immutable Nonrecursive
      [Ast_helper.Vb.mk pattern expr]
      body
  | Ty.Record record ->
    List.fold_right
      (fun (field : Ty.field) acc ->
        let project =
          if record.unboxed
          then Ast_helper.Exp.unboxed_field
          else Ast_helper.Exp.field
        in
        let value = project expr (lid (Ty.field_name record field)) in
        let path = path ^ "_field_" ^ string_of_int field.index in
        Ast_helper.Exp.sequence (print_value path field.ty value) acc)
      record.fields unit_
  | Ty.Variant variant -> print_sum path (Sum.Variant variant) expr
  | Ty.Or_null payload -> print_sum path (Sum.Or_null payload) expr
  | Ty.Bool ->
    apply
      (qualified_ident "Printf" "printf")
      [Ast_helper.Exp.constant (Ast_helper.Const.string "%b "); expr]
  | Ty.String ->
    apply
      (qualified_ident "Printf" "printf")
      [Ast_helper.Exp.constant (Ast_helper.Const.string "%S "); expr]
  | Ty.Arrow _ | Ty.Unit_u -> unit_

and print_sum path sum expr =
  let cases =
    List.map
      (fun (constructor : Ty.constructor) ->
        let args =
          List.mapi
            (fun index ty ->
              let name =
                Format.sprintf "%s_case_%d_arg_%d" path
                  constructor.constructor_index index
              in
              Name.of_string name, ty)
            constructor.args
        in
        let body =
          List.fold_right
            (fun (name, ty) body ->
              let name = Name.to_string name in
              Ast_helper.Exp.sequence (print_value name ty (ident name)) body)
            args unit_
        in
        let tag =
          apply
            (qualified_ident "Printf" "printf")
            [ Ast_helper.Exp.constant
                (Ast_helper.Const.string
                   (Sum.constructor_name sum constructor ^ " ")) ]
        in
        Ast_helper.Exp.case
          (Sum.constructor_pattern sum constructor (List.map fst args))
          (Ast_helper.Exp.sequence tag body))
      (Sum.constructors sum)
  in
  Ast_helper.Exp.match_ expr cases

let print_bindings bindings =
  List.fold_right
    (fun (binding : Binding.t) body ->
      let name = Name.to_string binding.name in
      Ast_helper.Exp.sequence
        (print_value (name ^ "_print") binding.ty (ident name))
        body)
    bindings unit_

let observe_body decls statement =
  let observe expr ~initialized ~pattern ~on_return =
    let line = "assertion_line" in
    let column = "assertion_column" in
    let payload =
      Ast_helper.Pat.tuple
        [ (* Ignore the filename: each compiler configuration uses a different
             source directory. *)
          None, Ast_helper.Pat.any ();
          None, Ast_helper.Pat.var (loc line);
          None, Ast_helper.Pat.var (loc column) ]
        Closed
    in
    let exception_pattern =
      Ast_helper.Pat.exception_
        (Ast_helper.Pat.construct (lid "Assert_failure") (Some ([], payload)))
    in
    let on_assertion =
      Ast_helper.Exp.sequence
        (apply
           (qualified_ident "Printf" "printf")
           [ Ast_helper.Exp.constant
               (Ast_helper.Const.string "assertion %d:%d\n");
             ident line;
             ident column ])
        (print_bindings initialized)
    in
    (* Use [match ... with exception] rather than [try ... with] to protect only
       [expr], not the continuation or observations. This also avoids boxing
       unboxed initializer results. *)
    Ast_helper.Exp.match_ expr
      [ Ast_helper.Exp.case pattern on_return;
        Ast_helper.Exp.case exception_pattern on_assertion ]
  in
  let rec bind initialized = function
    | [] ->
      let on_return =
        Ast_helper.Exp.sequence
          (apply
             (qualified_ident "Printf" "printf")
             [Ast_helper.Exp.constant (Ast_helper.Const.string "returned\n")])
          (print_bindings initialized)
      in
      observe
        (Statement.to_code statement)
        ~initialized
        ~pattern:(Ast_helper.Pat.construct (lid "()") None)
        ~on_return
    | ((binding : Binding.t), expr) :: rest ->
      let name = Name.to_string binding.name in
      let body = bind (binding :: initialized) rest in
      let on_return =
        if binding.is_mutable
        then Statement.let_binding binding (ident name) body
        else body
      in
      (* CR-soon xclerc for xclerc: as noted in `ir.ml`, we should consider
         omitting the constraint (e.g. under a swarm flag). *)
      observe
        (Ast_helper.Exp.constraint_ (Expr.to_code expr)
           (Some (Ty.to_code binding.ty))
           [])
        ~initialized
        ~pattern:(Ast_helper.Pat.var (loc name))
        ~on_return
  in
  bind [] decls

let to_code
    { swarm;
      record_types;
      exceptions;
      effects;
      variant_types;
      functions;
      toplevel_decls = decls;
      toplevel_statement = statement
    } =
  let opens =
    List.map
      (fun lib ->
        Ast_helper.Str.open_
          (Ast_helper.Opn.mk
             (Ast_helper.Mod.ident (lid (String.capitalize_ascii lib)))))
      libraries
  in
  let body =
    match swarm.assertions with
    | Disabled | Unreachable_only ->
      let body =
        Ast_helper.Exp.sequence
          (Statement.to_code statement)
          (print_bindings (List.rev_map fst decls))
      in
      List.fold_right
        (fun (binding, expr) acc ->
          Statement.let_binding binding (Expr.to_code expr) acc)
        decls body
    | May_raise -> observe_body decls statement
  in
  let main =
    Ast_helper.Str.value Nonrecursive
      [ Ast_helper.Vb.mk
          (Ast_helper.Pat.var (loc "main"))
          (function_
             [value_param (Ast_helper.Pat.construct (lid "()") None)]
             body) ]
  in
  let run =
    Ast_helper.Str.eval (Ast_helper.Exp.apply (ident "main") [Nolabel, unit_])
  in
  let number_types = Config.Swarm.number_types swarm in
  let array_primitives = if swarm.arrays then array_primitives else [] in
  let poly_ops =
    if swarm.polymorphic_comparisons then Ir.Poly_op.opaque_definitions else []
  in
  let float_helpers =
    if swarm.floats
    then
      integral_bounds @ [canonicalize_nan]
      @ float_to_integral_conversions number_types
    else []
  in
  let structure =
    opens
    @ record_declarations record_types
    @ List.filter_map Exn.to_code exceptions
    (* [Effect.perform] is unsafe on Js_of_ocaml, and any use of it gives a
       warning since the compiler doesn't know in advance whether we're
       compiling to JS. We don't fuzz JSOO, so we suppress that warning here. *)
    (* CR yusumez for selee: revisit this when we add JS/WASM support *)
    @ (if List.is_empty effects
       then []
       else
         Ast_helper.Str.attribute
           (Ast_helper.Attr.mk (loc "alert")
              (PStr
                 [ Ast_helper.Str.eval
                     (Ast_helper.Exp.constant
                        (Ast_helper.Const.string "-unsafe_effects")) ]))
         :: List.concat_map Eff.to_code effects)
    @ variant_declarations variant_types
    @ array_primitives @ poly_ops @ conversions number_types @ float_helpers
    @ List.map Function.to_code functions
    @ [main; run]
  in
  Format.sprintf "(* Swarm configuration:\n%s\n*)\n%s\n"
    (Config.Swarm.to_string swarm)
    (Pprintast.string_of_structure structure)
