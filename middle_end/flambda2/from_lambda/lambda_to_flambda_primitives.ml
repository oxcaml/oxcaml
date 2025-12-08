(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*                       Pierre Chambart, OCamlPro                        *)
(*           Mark Shinwell and Leo White, Jane Street Europe              *)
(*                                                                        *)
(*   Copyright 2013--2019 OCamlPro SAS                                    *)
(*   Copyright 2014--2019 Jane Street Group LLC                           *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

module H = Lambda_to_flambda_primitives_helpers
module K = Flambda_kind
module I = K.Standard_int
module I_or_f = K.Standard_int_or_float
module L = Lambda
module P = Flambda_primitive

let needs_64_bit_target prim dbg =
  if not (Target_system.is_64_bit ())
  then
    Misc.fatal_errorf
      "Primitive %a is not yet supported on 32-bit targets (this is not \
       necessarily an inherent incompatibility, but the code in Flambda 2 \
       needs checking and potentially adapting)"
      Printlambda.primitive prim dbg

let convert_integer_comparison (comp : Scalar.Integer_comparison.t) :
    P.signed_or_unsigned P.comparison =
  match comp with
  | Ceq -> Eq
  | Cne -> Neq
  | Clt -> Lt Signed
  | Cgt -> Gt Signed
  | Cle -> Le Signed
  | Cge -> Ge Signed
  | Cult -> Lt Unsigned
  | Cugt -> Gt Unsigned
  | Cule -> Le Unsigned
  | Cuge -> Ge Unsigned

let convert_float_comparison (comp : Scalar.Float_comparison.t) :
    unit P.comparison =
  match comp with
  | CFeq -> Eq
  | CFneq -> Neq
  | CFlt -> Lt ()
  | CFgt -> Gt ()
  | CFle -> Le ()
  | CFge -> Ge ()
  | CFnlt | CFngt | CFnle | CFnge ->
    Misc.fatal_error
      "Negated floating-point comparisons should have been removed by \
       [Lambda_to_flambda]"

let boxable_number_of_boxed_integer (bint : L.boxed_integer) :
    K.Boxable_number.t =
  match bint with
  | Boxed_nativeint -> Naked_nativeint
  | Boxed_int32 -> Naked_int32
  | Boxed_int64 -> Naked_int64

let standard_int_of_unboxed_integer :
    L.unboxed_or_untagged_integer -> K.Standard_int.t = function
  | Untagged_int8 -> Naked_int8
  | Untagged_int16 -> Naked_int16
  | Unboxed_int32 -> Naked_int32
  | Unboxed_nativeint -> Naked_nativeint
  | Untagged_int -> Naked_immediate
  | Unboxed_int64 -> Naked_int64

let standard_int_or_float_of_unboxed_integer
    (ubint : L.unboxed_or_untagged_integer) : K.Standard_int_or_float.t =
  match ubint with
  | Untagged_int -> Naked_immediate
  | Unboxed_nativeint -> Naked_nativeint
  | Untagged_int8 -> Naked_int8
  | Untagged_int16 -> Naked_int16
  | Unboxed_int32 -> Naked_int32
  | Unboxed_int64 -> Naked_int64

let standard_int_or_float_of_peek_or_poke (layout : L.peek_or_poke) :
    K.Standard_int_or_float.t =
  match layout with
  | Ppp_tagged_immediate -> Tagged_immediate
  | Ppp_untagged_immediate -> Naked_immediate
  | Ppp_unboxed_float32 -> Naked_float32
  | Ppp_unboxed_float -> Naked_float
  | Ppp_untagged_int8 -> Naked_int8
  | Ppp_untagged_int16 -> Naked_int16
  | Ppp_unboxed_int32 -> Naked_int32
  | Ppp_unboxed_int64 -> Naked_int64
  | Ppp_unboxed_nativeint -> Naked_nativeint

let vec_accessor_width ~aligned = function
  | L.Boxed_vec128 -> P.One_twenty_eight { aligned }
  | L.Boxed_vec256 -> P.Two_fifty_six { aligned }
  | L.Boxed_vec512 -> P.Five_twelve { aligned }

let vec_kind = function
  | L.Boxed_vec128 -> Vector_types.Kind.Vec128
  | L.Boxed_vec256 -> Vector_types.Kind.Vec256
  | L.Boxed_vec512 -> Vector_types.Kind.Vec512

let convert_block_access_field_kind i_or_p : P.Block_access_field_kind.t =
  match i_or_p with L.Immediate -> Immediate | L.Pointer -> Any_value

<<<<<<< OxCaml
let convert_init_or_assign (i_or_a : L.initialization_or_assignment) :
    P.Init_or_assign.t =
  match i_or_a with
  | Assignment mode -> Assignment (Alloc_mode.For_assignments.from_lambda mode)
  | Heap_initialization -> Initialization
  | Root_initialization ->
    Misc.fatal_error "[Root_initialization] should not appear in Flambda input"
||||||| Upstream OCaml
let rec close t env (lam : Lambda.lambda) : Flambda.t =
  match lam with
  | Lvar id ->
     begin match Env.find_var_exn env id with
     | var -> Var var
     | exception Not_found ->
        Misc.fatal_errorf "Closure_conversion.close: unbound identifier %a"
          Ident.print id
     end
  | Lmutvar id ->
    begin match Env.find_mutable_var_exn env id with
    | mut_var ->
       name_expr (Read_mutable mut_var) ~name:Names.read_mutable
    | exception Not_found ->
       Misc.fatal_errorf
         "Closure_conversion.close: unbound mutable identifier %a"
         Ident.print id
    end
  | Lconst cst ->
    let cst, name = close_const t cst in
    name_expr cst ~name
  | Llet ((Strict | Alias | StrictOpt), _value_kind, id, defining_expr, body) ->
    (* TODO: keep value_kind in flambda *)
    let var = Variable.create_with_same_name_as_ident id in
    let defining_expr =
      close_let_bound_expression t var env defining_expr
    in
    let body = close t (Env.add_var env id var) body in
    Flambda.create_let var defining_expr body
  | Lmutlet (block_kind, id, defining_expr, body) ->
    let mut_var = Mutable_variable.create_with_same_name_as_ident id in
    let var = Variable.create_with_same_name_as_ident id in
    let defining_expr =
      close_let_bound_expression t var env defining_expr
    in
    let body = close t (Env.add_mutable_var env id mut_var) body in
    Flambda.create_let var defining_expr
      (Let_mutable
         { var = mut_var;
           initial_value = var;
           body;
           contents_kind = block_kind })
  | Lfunction { kind; params; body; attr; loc; } ->
    let name = Names.anon_fn_with_loc loc in
    let closure_bound_var = Variable.create name in
    (* CR-soon mshinwell: some of this is now very similar to the let rec case
       below *)
    let set_of_closures_var = Variable.create Names.set_of_closures in
    let set_of_closures =
      let decl =
        Function_decl.create ~let_rec_ident:None ~closure_bound_var ~kind
          ~params:(List.map fst params) ~body ~attr ~loc
      in
      close_functions t env (Function_decls.create [decl])
    in
    let project_closure : Flambda.project_closure =
      { set_of_closures = set_of_closures_var;
        closure_id = Closure_id.wrap closure_bound_var;
      }
    in
    Flambda.create_let set_of_closures_var set_of_closures
      (name_expr (Project_closure (project_closure)) ~name)
  | Lapply { ap_func; ap_args; ap_loc;
             ap_tailcall = _; ap_inlined; ap_specialised; } ->
    Lift_code.lifting_helper (close_list t env ap_args)
      ~evaluation_order:`Right_to_left
      ~name:Names.apply_arg
      ~create_body:(fun args ->
        let func = close t env ap_func in
        let func_var = Variable.create Names.apply_funct in
        Flambda.create_let func_var (Expr func)
          (Apply ({
              func = func_var;
              args;
              kind = Indirect;
              dbg = Debuginfo.from_location ap_loc;
              inline = ap_inlined;
              specialise = ap_specialised;
            })))
  | Lletrec (defs, body) ->
    let env =
      List.fold_right (fun { Lambda.id } env ->
          Env.add_var env id (Variable.create_with_same_name_as_ident id))
        defs env
    in
    let function_declarations =
      (* Name functions *)
      List.map (function
          | Lambda.{ id = let_rec_ident;
              def = { kind; params; body; attr; loc }} ->
            let closure_bound_var =
              Variable.create_with_same_name_as_ident let_rec_ident
            in
            Function_decl.create ~let_rec_ident:(Some let_rec_ident)
              ~closure_bound_var ~kind ~params:(List.map fst params) ~body
              ~attr ~loc)
        defs
    in
    let set_of_closures_var = Variable.create (Names.set_of_closures) in
    let set_of_closures =
      close_functions t env (Function_decls.create function_declarations)
    in
    let body =
      List.fold_left (fun body decl ->
          let let_rec_ident = Function_decl.let_rec_ident decl in
          let closure_bound_var = Function_decl.closure_bound_var decl in
          let let_bound_var = Env.find_var env let_rec_ident in
          (* Inside the body of the [let], each function is referred to by
             a [Project_closure] expression, which projects from the set of
             closures. *)
          (Flambda.create_let let_bound_var
             (Project_closure {
                 set_of_closures = set_of_closures_var;
                 closure_id = Closure_id.wrap closure_bound_var;
               })
             body))
        (close t env body) function_declarations
    in
    Flambda.create_let set_of_closures_var set_of_closures body
  | Lsend (kind, meth, obj, args, loc) ->
    let meth_var = Variable.create Names.meth in
    let obj_var = Variable.create Names.obj in
    let dbg = Debuginfo.from_location loc in
    Flambda.create_let meth_var (Expr (close t env meth))
      (Flambda.create_let obj_var (Expr (close t env obj))
        (Lift_code.lifting_helper (close_list t env args)
          ~evaluation_order:`Right_to_left
          ~name:Names.send_arg
          ~create_body:(fun args ->
              Send { kind; meth = meth_var; obj = obj_var; args; dbg; })))
  | Lprim ((Pdivint Safe | Pmodint Safe
           | Pdivbint { is_safe = Safe } | Pmodbint { is_safe = Safe }) as prim,
           [arg1; arg2], loc)
      when not !Clflags.unsafe ->
    let arg2 = close t env arg2 in
    let arg1 = close t env arg1 in
    let numerator = Variable.create Names.numerator in
    let denominator = Variable.create Names.denominator in
    let zero = Variable.create Names.zero in
    let is_zero = Variable.create Names.is_zero in
    let exn = Variable.create Names.division_by_zero in
    let exn_symbol =
      t.symbol_for_global' Predef.ident_division_by_zero
    in
    let dbg = Debuginfo.from_location loc in
    let zero_const : Flambda.named =
      match prim with
      | Pdivint _ | Pmodint _ ->
        Const (Int 0)
      | Pdivbint { size = Pint32 } | Pmodbint { size = Pint32 } ->
        Allocated_const (Int32 0l)
      | Pdivbint { size = Pint64 } | Pmodbint { size = Pint64 } ->
        Allocated_const (Int64 0L)
      | Pdivbint { size = Pnativeint } | Pmodbint { size = Pnativeint } ->
        Allocated_const (Nativeint 0n)
      | _ -> assert false
    in
    let prim : Clambda_primitives.primitive =
      match prim with
      | Pdivint _ -> Pdivint Unsafe
      | Pmodint _ -> Pmodint Unsafe
      | Pdivbint { size } -> Pdivbint { size; is_safe = Unsafe }
      | Pmodbint { size } -> Pmodbint { size; is_safe = Unsafe }
      | _ -> assert false
    in
    let comparison : Clambda_primitives.primitive =
      match prim with
      | Pdivint _ | Pmodint _ -> Pintcomp Ceq
      | Pdivbint { size } | Pmodbint { size } -> Pbintcomp (size,Ceq)
      | _ -> assert false
    in
    t.imported_symbols <- Symbol.Set.add exn_symbol t.imported_symbols;
    Flambda.create_let zero zero_const
      (Flambda.create_let exn (Symbol exn_symbol)
        (Flambda.create_let denominator (Expr arg2)
          (Flambda.create_let numerator (Expr arg1)
            (Flambda.create_let is_zero
              (Prim (comparison, [zero; denominator], dbg))
                (If_then_else (is_zero,
                  name_expr (Prim (Praise Raise_regular, [exn], dbg))
                    ~name:Names.dummy,
                  (* CR-someday pchambart: find the right event.
                     mshinwell: I briefly looked at this, and couldn't
                     figure it out.
                     lwhite: I don't think any of the existing events
                     are suitable. I had to add a new one for a similar
                     case in the array data types work.
                     mshinwell: deferred CR *)
                  name_expr ~name:Names.result
                    (Prim (prim, [numerator; denominator], dbg))))))))
  | Lprim ((Pdivint Safe | Pmodint Safe
           | Pdivbint { is_safe = Safe } | Pmodbint { is_safe = Safe }), _, _)
      when not !Clflags.unsafe ->
    Misc.fatal_error "Pdivint / Pmodint must have exactly two arguments"
  | Lprim (Psequor, [arg1; arg2], _) ->
    let arg1 = close t env arg1 in
    let arg2 = close t env arg2 in
    let const_true = Variable.create Names.const_true in
    let cond = Variable.create Names.cond_sequor in
    Flambda.create_let const_true (Const (Int 1))
      (Flambda.create_let cond (Expr arg1)
        (If_then_else (cond, Var const_true, arg2)))
  | Lprim (Psequand, [arg1; arg2], _) ->
    let arg1 = close t env arg1 in
    let arg2 = close t env arg2 in
    let const_false = Variable.create Names.const_false in
    let cond = Variable.create Names.const_sequand in
    Flambda.create_let const_false (Const (Int 0))
      (Flambda.create_let cond (Expr arg1)
        (If_then_else (cond, arg2, Var const_false)))
  | Lprim ((Psequand | Psequor), _, _) ->
    Misc.fatal_error "Psequand / Psequor must have exactly two arguments"
  | Lprim ((Pbytes_to_string | Pbytes_of_string), [arg], _) ->
    close t env arg
  | Lprim (Pignore, [arg], _) ->
    let var = Variable.create Names.ignore in
    let defining_expr =
      close_let_bound_expression t var env arg
    in
    Flambda.create_let var defining_expr
      (name_expr (Const (Int 0)) ~name:Names.unit)
  | Lprim (Praise kind, [arg], loc) ->
    let arg_var = Variable.create Names.raise_arg in
    let dbg = Debuginfo.from_location loc in
    Flambda.create_let arg_var (Expr (close t env arg))
      (name_expr
        (Prim (Praise kind, [arg_var], dbg))
        ~name:Names.raise)
  | Lprim (Pctconst c, [arg], _loc) ->
      let module Backend = (val t.backend) in
      let const =
        begin match c with
        | Big_endian -> lambda_const_bool Backend.big_endian
        | Word_size -> lambda_const_int (8*Backend.size_int)
        | Int_size -> lambda_const_int (8*Backend.size_int - 1)
        | Max_wosize ->
            lambda_const_int ((1 lsl ((8*Backend.size_int) - 10)) - 1)
        | Ostype_unix ->
            lambda_const_bool (String.equal Config.target_os_type "Unix")
        | Ostype_win32 ->
            lambda_const_bool (String.equal Config.target_os_type "Win32")
        | Ostype_cygwin ->
            lambda_const_bool (String.equal Config.target_os_type "Cygwin")
        | Backend_type ->
            Lambda.const_int 0 (* tag 0 is the same as Native *)
        end
      in
      close t env
        (Lambda.Llet(Strict, Pgenval, Ident.create_local "dummy",
                     arg, Lconst const))
  | Lprim (Pfield _, [Lprim (Pgetglobal id, [],_)], _)
      when Ident.same id t.current_unit_id ->
    Misc.fatal_errorf "[Pfield (Pgetglobal ...)] for the current compilation \
        unit is forbidden upon entry to the middle end"
  | Lprim (Psetfield (_, _, _), [Lprim (Pgetglobal _, [], _); _], _) ->
    Misc.fatal_errorf "[Psetfield (Pgetglobal ...)] is \
        forbidden upon entry to the middle end"
  | Lprim (Pgetglobal id, [], _) when Ident.is_predef id ->
    let symbol = t.symbol_for_global' id in
    t.imported_symbols <- Symbol.Set.add symbol t.imported_symbols;
    name_expr (Symbol symbol) ~name:Names.predef_exn
  | Lprim (Pgetglobal id, [], _) ->
    assert (not (Ident.same id t.current_unit_id));
    let symbol = t.symbol_for_global' id in
    t.imported_symbols <- Symbol.Set.add symbol t.imported_symbols;
    name_expr (Symbol symbol) ~name:Names.pgetglobal
  | Lprim (lambda_p, args, loc) ->
    (* One of the important consequences of the ANF-like representation
       here is that we obtain names corresponding to the components of
       blocks being made (with [Pmakeblock]).  This information can be used
       by the simplification pass to increase the likelihood of eliminating
       the allocation, since some field accesses can be tracked back to known
       field values. *)
    let dbg = Debuginfo.from_location loc in
    let p = Convert_primitives.convert lambda_p in
    Lift_code.lifting_helper (close_list t env args)
      ~evaluation_order:`Right_to_left
      ~name:(Names.of_primitive_arg lambda_p)
      ~create_body:(fun args ->
        name_expr (Prim (p, args, dbg))
          ~name:(Names.of_primitive lambda_p))
  | Lswitch (arg, sw, _loc) ->
    let scrutinee = Variable.create Names.switch in
    let aux (i, lam) = i, close t env lam in
    let nums sw_num cases default =
      let module I = Numbers.Int in
      match default with
      | Some _ ->
          I.zero_to_n (sw_num - 1)
      | None ->
          List.fold_left (fun set (i, _) -> I.Set.add i set) I.Set.empty cases
    in
    Flambda.create_let scrutinee (Expr (close t env arg))
      (Switch (scrutinee,
        { numconsts = nums sw.sw_numconsts sw.sw_consts sw.sw_failaction;
          consts = List.map aux sw.sw_consts;
          numblocks = nums sw.sw_numblocks sw.sw_blocks sw.sw_failaction;
          blocks = List.map aux sw.sw_blocks;
          failaction = Option.map (close t env) sw.sw_failaction;
        }))
  | Lstringswitch (arg, sw, def, _) ->
    let scrutinee = Variable.create Names.string_switch in
    Flambda.create_let scrutinee (Expr (close t env arg))
      (String_switch (scrutinee,
        List.map (fun (s, e) -> s, close t env e) sw,
        Option.map (close t env) def))
  | Lstaticraise (i, args) ->
    Lift_code.lifting_helper (close_list t env args)
      ~evaluation_order:`Right_to_left
      ~name:Names.staticraise_arg
      ~create_body:(fun args ->
        let static_exn = Env.find_static_exception env i in
        Static_raise (static_exn, args))
  | Lstaticcatch (body, (i, ids), handler) ->
    let st_exn = Static_exception.create () in
    let env = Env.add_static_exception env i st_exn in
    let vars =
      List.map (fun (id, kind) ->
          Variable.create_with_same_name_as_ident id, kind)
        ids
    in
    let env_handler =
      Env.add_vars env (List.map fst ids) (List.map fst vars)
    in
    Static_catch (st_exn, vars, close t env body,
      close t env_handler handler)
  | Ltrywith (body, id, handler) ->
    let var = Variable.create_with_same_name_as_ident id in
    Try_with (close t env body, var, close t (Env.add_var env id var) handler)
  | Lifthenelse (cond, ifso, ifnot) ->
    let cond = close t env cond in
    let cond_var = Variable.create Names.cond in
    Flambda.create_let cond_var (Expr cond)
      (If_then_else (cond_var, close t env ifso, close t env ifnot))
  | Lsequence (lam1, lam2) ->
    let var = Variable.create Names.sequence in
    let lam1 = Flambda.Expr (close t env lam1) in
    let lam2 = close t env lam2 in
    Flambda.create_let var lam1 lam2
  | Lwhile (cond, body) -> While (close t env cond, close t env body)
  | Lfor (id, lo, hi, direction, body) ->
    let bound_var = Variable.create_with_same_name_as_ident id in
    let from_value = Variable.create Names.for_from in
    let to_value = Variable.create Names.for_to in
    let body = close t (Env.add_var env id bound_var) body in
    Flambda.create_let from_value (Expr (close t env lo))
      (Flambda.create_let to_value (Expr (close t env hi))
        (For { bound_var; from_value; to_value; direction; body; }))
  | Lassign (id, new_value) ->
    let being_assigned =
      match Env.find_mutable_var_exn env id with
      | being_assigned -> being_assigned
      | exception Not_found ->
        Misc.fatal_errorf "Closure_conversion.close: unbound mutable \
            variable %s in assignment"
          (Ident.unique_name id)
    in
    let new_value_var = Variable.create Names.new_value in
    Flambda.create_let new_value_var (Expr (close t env new_value))
      (Assign { being_assigned; new_value = new_value_var; })
  | Levent (lam, _) -> close t env lam
  | Lifused _ ->
    (* [Lifused] is used to mark that this expression should be alive only if
       an identifier is.  Every use should have been removed by
       [Simplif.simplify_lets], either by replacing by the inner expression,
       or by completely removing it (replacing by unit). *)
    Misc.fatal_error "[Lifused] should have been removed by \
        [Simplif.simplify_lets]"
=======
let rec close t env (lam : Lambda.lambda) : Flambda.t =
  match lam with
  | Lvar id ->
     begin match Env.find_var_exn env id with
     | var -> Var var
     | exception Not_found ->
        Misc.fatal_errorf "Closure_conversion.close: unbound identifier %a"
          Ident.print id
     end
  | Lmutvar id ->
    begin match Env.find_mutable_var_exn env id with
    | mut_var ->
       name_expr (Read_mutable mut_var) ~name:Names.read_mutable
    | exception Not_found ->
       Misc.fatal_errorf
         "Closure_conversion.close: unbound mutable identifier %a"
         Ident.print id
    end
  | Lconst cst ->
    let cst, name = close_const t cst in
    name_expr cst ~name
  | Llet ((Strict | Alias | StrictOpt), _value_kind, id, defining_expr, body) ->
    (* TODO: keep value_kind in flambda *)
    let var = Variable.create_with_same_name_as_ident id in
    let defining_expr =
      close_let_bound_expression t var env defining_expr
    in
    let body = close t (Env.add_var env id var) body in
    Flambda.create_let var defining_expr body
  | Lmutlet (block_kind, id, defining_expr, body) ->
    let mut_var = Mutable_variable.create_with_same_name_as_ident id in
    let var = Variable.create_with_same_name_as_ident id in
    let defining_expr =
      close_let_bound_expression t var env defining_expr
    in
    let body = close t (Env.add_mutable_var env id mut_var) body in
    Flambda.create_let var defining_expr
      (Let_mutable
         { var = mut_var;
           initial_value = var;
           body;
           contents_kind = block_kind })
  | Lfunction { kind; params; body; attr; loc; } ->
    let name = Names.anon_fn_with_loc loc in
    let closure_bound_var = Variable.create name in
    (* CR-soon mshinwell: some of this is now very similar to the let rec case
       below *)
    let set_of_closures_var = Variable.create Names.set_of_closures in
    let set_of_closures =
      let decl =
        Function_decl.create ~let_rec_ident:None ~closure_bound_var ~kind
          ~params:(List.map fst params) ~body ~attr ~loc
      in
      close_functions t env (Function_decls.create [decl])
    in
    let project_closure : Flambda.project_closure =
      { set_of_closures = set_of_closures_var;
        closure_id = Closure_id.wrap closure_bound_var;
      }
    in
    Flambda.create_let set_of_closures_var set_of_closures
      (name_expr (Project_closure (project_closure)) ~name)
  | Lapply { ap_func; ap_args; ap_loc;
             ap_tailcall = _; ap_inlined; ap_specialised; } ->
    Lift_code.lifting_helper (close_list t env ap_args)
      ~evaluation_order:`Right_to_left
      ~name:Names.apply_arg
      ~create_body:(fun args ->
        let func = close t env ap_func in
        let func_var = Variable.create Names.apply_funct in
        Flambda.create_let func_var (Expr func)
          (Apply ({
              func = func_var;
              args;
              kind = Indirect;
              dbg = Debuginfo.from_location ap_loc;
              inline = ap_inlined;
              specialise = ap_specialised;
            })))
  | Lletrec (defs, body) ->
    let env =
      List.fold_right (fun { Lambda.id } env ->
          Env.add_var env id (Variable.create_with_same_name_as_ident id))
        defs env
    in
    let function_declarations =
      (* Name functions *)
      List.map (function
          | Lambda.{ id = let_rec_ident;
              def = { kind; params; body; attr; loc }} ->
            let closure_bound_var =
              Variable.create_with_same_name_as_ident let_rec_ident
            in
            Function_decl.create ~let_rec_ident:(Some let_rec_ident)
              ~closure_bound_var ~kind ~params:(List.map fst params) ~body
              ~attr ~loc)
        defs
    in
    let set_of_closures_var = Variable.create (Names.set_of_closures) in
    let set_of_closures =
      close_functions t env (Function_decls.create function_declarations)
    in
    let body =
      List.fold_left (fun body decl ->
          let let_rec_ident = Function_decl.let_rec_ident decl in
          let closure_bound_var = Function_decl.closure_bound_var decl in
          let let_bound_var = Env.find_var env let_rec_ident in
          (* Inside the body of the [let], each function is referred to by
             a [Project_closure] expression, which projects from the set of
             closures. *)
          (Flambda.create_let let_bound_var
             (Project_closure {
                 set_of_closures = set_of_closures_var;
                 closure_id = Closure_id.wrap closure_bound_var;
               })
             body))
        (close t env body) function_declarations
    in
    Flambda.create_let set_of_closures_var set_of_closures body
  | Lsend (kind, meth, obj, args, loc) ->
    let meth_var = Variable.create Names.meth in
    let obj_var = Variable.create Names.obj in
    let dbg = Debuginfo.from_location loc in
    Flambda.create_let meth_var (Expr (close t env meth))
      (Flambda.create_let obj_var (Expr (close t env obj))
        (Lift_code.lifting_helper (close_list t env args)
          ~evaluation_order:`Right_to_left
          ~name:Names.send_arg
          ~create_body:(fun args ->
              Send { kind; meth = meth_var; obj = obj_var; args; dbg; })))
  | Lprim ((Pdivint Safe | Pmodint Safe
           | Pdivbint { is_safe = Safe } | Pmodbint { is_safe = Safe }) as prim,
           [arg1; arg2], loc)
      when not !Clflags.unsafe ->
    let arg2 = close t env arg2 in
    let arg1 = close t env arg1 in
    let numerator = Variable.create Names.numerator in
    let denominator = Variable.create Names.denominator in
    let zero = Variable.create Names.zero in
    let is_zero = Variable.create Names.is_zero in
    let exn = Variable.create Names.division_by_zero in
    let exn_symbol =
      t.symbol_for_global' Predef.ident_division_by_zero
    in
    let dbg = Debuginfo.from_location loc in
    let zero_const : Flambda.named =
      match prim with
      | Pdivint _ | Pmodint _ ->
        Const (Int 0)
      | Pdivbint { size = Pint32 } | Pmodbint { size = Pint32 } ->
        Allocated_const (Int32 0l)
      | Pdivbint { size = Pint64 } | Pmodbint { size = Pint64 } ->
        Allocated_const (Int64 0L)
      | Pdivbint { size = Pnativeint } | Pmodbint { size = Pnativeint } ->
        Allocated_const (Nativeint 0n)
      | _ -> assert false
    in
    let prim : Clambda_primitives.primitive =
      match prim with
      | Pdivint _ -> Pdivint Unsafe
      | Pmodint _ -> Pmodint Unsafe
      | Pdivbint { size } -> Pdivbint { size; is_safe = Unsafe }
      | Pmodbint { size } -> Pmodbint { size; is_safe = Unsafe }
      | _ -> assert false
    in
    let comparison : Clambda_primitives.primitive =
      match prim with
      | Pdivint _ | Pmodint _ -> Pintcomp Ceq
      | Pdivbint { size } | Pmodbint { size } -> Pbintcomp (size,Ceq)
      | _ -> assert false
    in
    t.imported_symbols <- Symbol.Set.add exn_symbol t.imported_symbols;
    Flambda.create_let zero zero_const
      (Flambda.create_let exn (Symbol exn_symbol)
        (Flambda.create_let denominator (Expr arg2)
          (Flambda.create_let numerator (Expr arg1)
            (Flambda.create_let is_zero
              (Prim (comparison, [zero; denominator], dbg))
                (If_then_else (is_zero,
                  name_expr (Prim (Praise Raise_regular, [exn], dbg))
                    ~name:Names.dummy,
                  (* CR-someday pchambart: find the right event.
                     mshinwell: I briefly looked at this, and couldn't
                     figure it out.
                     lwhite: I don't think any of the existing events
                     are suitable. I had to add a new one for a similar
                     case in the array data types work.
                     mshinwell: deferred CR *)
                  name_expr ~name:Names.result
                    (Prim (prim, [numerator; denominator], dbg))))))))
  | Lprim ((Pdivint Safe | Pmodint Safe
           | Pdivbint { is_safe = Safe } | Pmodbint { is_safe = Safe }), _, _)
      when not !Clflags.unsafe ->
    Misc.fatal_error "Pdivint / Pmodint must have exactly two arguments"
  | Lprim (Psequor, [arg1; arg2], _) ->
    let arg1 = close t env arg1 in
    let arg2 = close t env arg2 in
    let const_true = Variable.create Names.const_true in
    let cond = Variable.create Names.cond_sequor in
    Flambda.create_let const_true (Const (Int 1))
      (Flambda.create_let cond (Expr arg1)
        (If_then_else (cond, Var const_true, arg2)))
  | Lprim (Psequand, [arg1; arg2], _) ->
    let arg1 = close t env arg1 in
    let arg2 = close t env arg2 in
    let const_false = Variable.create Names.const_false in
    let cond = Variable.create Names.const_sequand in
    Flambda.create_let const_false (Const (Int 0))
      (Flambda.create_let cond (Expr arg1)
        (If_then_else (cond, arg2, Var const_false)))
  | Lprim ((Psequand | Psequor), _, _) ->
    Misc.fatal_error "Psequand / Psequor must have exactly two arguments"
  | Lprim ((Pbytes_to_string | Pbytes_of_string), [arg], _) ->
    close t env arg
  | Lprim (Pignore, [arg], _) ->
    let var = Variable.create Names.ignore in
    let defining_expr =
      close_let_bound_expression t var env arg
    in
    Flambda.create_let var defining_expr
      (name_expr (Const (Int 0)) ~name:Names.unit)
  | Lprim (Praise kind, [arg], loc) ->
    let arg_var = Variable.create Names.raise_arg in
    let dbg = Debuginfo.from_location loc in
    Flambda.create_let arg_var (Expr (close t env arg))
      (name_expr
        (Prim (Praise kind, [arg_var], dbg))
        ~name:Names.raise)
  | Lprim (Pctconst c, [arg], _loc) ->
      let module Backend = (val t.backend) in
      let cst f v =
        let const = f v in
        close t env (Lambda.Llet(Strict, Pgenval, Ident.create_local "dummy",
                     arg, Lconst const))
      in
      begin match c with
      | Big_endian -> cst lambda_const_bool Backend.big_endian
      | Word_size -> cst lambda_const_int (8*Backend.size_int)
      | Int_size -> cst lambda_const_int (8*Backend.size_int - 1)
      | Max_wosize ->
          cst lambda_const_int ((1 lsl ((8*Backend.size_int) - 10)) - 1)
      | Ostype_unix ->
          cst lambda_const_bool (String.equal Config.target_os_type "Unix")
      | Ostype_win32 ->
          cst lambda_const_bool (String.equal Config.target_os_type "Win32")
      | Ostype_cygwin ->
          cst lambda_const_bool (String.equal Config.target_os_type "Cygwin")
      | Backend_type -> cst Lambda.const_int 0 (* tag 0 is the same as Native *)
      | Standard_library_default ->
          Compilenv.need_stdlib_location ();
          let symbol = t.symbol_for_global' Compilenv.stdlib_symbol_name in
          t.imported_symbols <- Symbol.Set.add symbol t.imported_symbols;
          name_expr (Symbol symbol) ~name:Names.pgetglobal
      end
  | Lprim (Pfield _, [Lprim (Pgetglobal id, [],_)], _)
      when Ident.same id t.current_unit_id ->
    Misc.fatal_errorf "[Pfield (Pgetglobal ...)] for the current compilation \
        unit is forbidden upon entry to the middle end"
  | Lprim (Psetfield (_, _, _), [Lprim (Pgetglobal _, [], _); _], _) ->
    Misc.fatal_errorf "[Psetfield (Pgetglobal ...)] is \
        forbidden upon entry to the middle end"
  | Lprim (Pgetglobal id, [], _) when Ident.is_predef id ->
    let symbol = t.symbol_for_global' id in
    t.imported_symbols <- Symbol.Set.add symbol t.imported_symbols;
    name_expr (Symbol symbol) ~name:Names.predef_exn
  | Lprim (Pgetglobal id, [], _) ->
    assert (not (Ident.same id t.current_unit_id));
    let symbol = t.symbol_for_global' id in
    t.imported_symbols <- Symbol.Set.add symbol t.imported_symbols;
    name_expr (Symbol symbol) ~name:Names.pgetglobal
  | Lprim (lambda_p, args, loc) ->
    (* One of the important consequences of the ANF-like representation
       here is that we obtain names corresponding to the components of
       blocks being made (with [Pmakeblock]).  This information can be used
       by the simplification pass to increase the likelihood of eliminating
       the allocation, since some field accesses can be tracked back to known
       field values. *)
    let dbg = Debuginfo.from_location loc in
    let p = Convert_primitives.convert lambda_p in
    Lift_code.lifting_helper (close_list t env args)
      ~evaluation_order:`Right_to_left
      ~name:(Names.of_primitive_arg lambda_p)
      ~create_body:(fun args ->
        name_expr (Prim (p, args, dbg))
          ~name:(Names.of_primitive lambda_p))
  | Lswitch (arg, sw, _loc) ->
    let scrutinee = Variable.create Names.switch in
    let aux (i, lam) = i, close t env lam in
    let nums sw_num cases default =
      let module I = Numbers.Int in
      match default with
      | Some _ ->
          I.zero_to_n (sw_num - 1)
      | None ->
          List.fold_left (fun set (i, _) -> I.Set.add i set) I.Set.empty cases
    in
    Flambda.create_let scrutinee (Expr (close t env arg))
      (Switch (scrutinee,
        { numconsts = nums sw.sw_numconsts sw.sw_consts sw.sw_failaction;
          consts = List.map aux sw.sw_consts;
          numblocks = nums sw.sw_numblocks sw.sw_blocks sw.sw_failaction;
          blocks = List.map aux sw.sw_blocks;
          failaction = Option.map (close t env) sw.sw_failaction;
        }))
  | Lstringswitch (arg, sw, def, _) ->
    let scrutinee = Variable.create Names.string_switch in
    Flambda.create_let scrutinee (Expr (close t env arg))
      (String_switch (scrutinee,
        List.map (fun (s, e) -> s, close t env e) sw,
        Option.map (close t env) def))
  | Lstaticraise (i, args) ->
    Lift_code.lifting_helper (close_list t env args)
      ~evaluation_order:`Right_to_left
      ~name:Names.staticraise_arg
      ~create_body:(fun args ->
        let static_exn = Env.find_static_exception env i in
        Static_raise (static_exn, args))
  | Lstaticcatch (body, (i, ids), handler) ->
    let st_exn = Static_exception.create () in
    let env = Env.add_static_exception env i st_exn in
    let vars =
      List.map (fun (id, kind) ->
          Variable.create_with_same_name_as_ident id, kind)
        ids
    in
    let env_handler =
      Env.add_vars env (List.map fst ids) (List.map fst vars)
    in
    Static_catch (st_exn, vars, close t env body,
      close t env_handler handler)
  | Ltrywith (body, id, handler) ->
    let var = Variable.create_with_same_name_as_ident id in
    Try_with (close t env body, var, close t (Env.add_var env id var) handler)
  | Lifthenelse (cond, ifso, ifnot) ->
    let cond = close t env cond in
    let cond_var = Variable.create Names.cond in
    Flambda.create_let cond_var (Expr cond)
      (If_then_else (cond_var, close t env ifso, close t env ifnot))
  | Lsequence (lam1, lam2) ->
    let var = Variable.create Names.sequence in
    let lam1 = Flambda.Expr (close t env lam1) in
    let lam2 = close t env lam2 in
    Flambda.create_let var lam1 lam2
  | Lwhile (cond, body) -> While (close t env cond, close t env body)
  | Lfor (id, lo, hi, direction, body) ->
    let bound_var = Variable.create_with_same_name_as_ident id in
    let from_value = Variable.create Names.for_from in
    let to_value = Variable.create Names.for_to in
    let body = close t (Env.add_var env id bound_var) body in
    Flambda.create_let from_value (Expr (close t env lo))
      (Flambda.create_let to_value (Expr (close t env hi))
        (For { bound_var; from_value; to_value; direction; body; }))
  | Lassign (id, new_value) ->
    let being_assigned =
      match Env.find_mutable_var_exn env id with
      | being_assigned -> being_assigned
      | exception Not_found ->
        Misc.fatal_errorf "Closure_conversion.close: unbound mutable \
            variable %s in assignment"
          (Ident.unique_name id)
    in
    let new_value_var = Variable.create Names.new_value in
    Flambda.create_let new_value_var (Expr (close t env new_value))
      (Assign { being_assigned; new_value = new_value_var; })
  | Levent (lam, _) -> close t env lam
  | Lifused _ ->
    (* [Lifused] is used to mark that this expression should be alive only if
       an identifier is.  Every use should have been removed by
       [Simplif.simplify_lets], either by replacing by the inner expression,
       or by completely removing it (replacing by unit). *)
    Misc.fatal_error "[Lifused] should have been removed by \
        [Simplif.simplify_lets]"
>>>>>>> ocaml/ocaml#14244

let convert_block_shape ~machine_width (shape : L.block_shape) ~num_fields =
  match shape with
  | All_value -> List.init num_fields (fun _field -> K.With_subkind.any_value)
  | Shape shape ->
    (* This function is only called for uniform block shapes. We flatten
       products of values into individual value fields. *)
    let rec collect_value_fields acc (elem : unit L.mixed_block_element) =
      match elem with
      | Value vk ->
        K.With_subkind.from_lambda_value_kind ~machine_width vk :: acc
      | Void -> acc
      | Product elts -> Array.fold_left collect_value_fields acc elts
      | Float_boxed ()
      | Float64 | Float32 | Bits8 | Bits16 | Bits32 | Bits64 | Vec128 | Vec256
      | Vec512 | Mask | Word | Untagged_immediate | Splice_variable _ ->
        Misc.fatal_error "convert_block_shape: non-uniform shape"
    in
    let fields = Array.fold_left collect_value_fields [] shape |> List.rev in
    let fields_length = List.length fields in
    if num_fields <> fields_length
    then
      Misc.fatal_errorf
        "Flambda_arity.convert_block_shape: num_fields is %d yet the shape has \
         %d fields"
        num_fields fields_length;
    fields

let check_float_array_optimisation_enabled dbg name =
  if not (Flambda_features.flat_float_array ())
  then
    Misc.fatal_errorf
      "%a: [%s] is not expected when the float array optimisation is disabled"
      Debuginfo.print_compact dbg name ()

type converted_array_kind =
  | Array_kind of P.Array_kind.t
  | Float_array_opt_dynamic

let convert_array_kind dbg (kind : L.array_kind) : converted_array_kind =
  match kind with
  | Pgenarray ->
    check_float_array_optimisation_enabled dbg "Pgenarray";
    Float_array_opt_dynamic
  | Paddrarray -> Array_kind Values
  | Pgcignorableaddrarray -> Array_kind Gc_ignorable_values
  | Pintarray -> Array_kind Immediates
  | Pfloatarray | Punboxedfloatarray Unboxed_float64 -> Array_kind Naked_floats
  | Punboxedfloatarray Unboxed_float32 -> Array_kind Naked_float32s
  | Punboxedoruntaggedintarray Untagged_int -> Array_kind Naked_ints
  | Punboxedoruntaggedintarray Untagged_int8 -> Array_kind Naked_int8s
  | Punboxedoruntaggedintarray Untagged_int16 -> Array_kind Naked_int16s
  | Punboxedoruntaggedintarray Unboxed_int32 -> Array_kind Naked_int32s
  | Punboxedoruntaggedintarray Unboxed_int64 -> Array_kind Naked_int64s
  | Punboxedoruntaggedintarray Unboxed_nativeint -> Array_kind Naked_nativeints
  | Punboxedvectorarray Unboxed_vec128 -> Array_kind Naked_vec128s
  | Punboxedvectorarray Unboxed_vec256 -> Array_kind Naked_vec256s
  | Punboxedvectorarray Unboxed_vec512 -> Array_kind Naked_vec512s
  | Punboxedmaskarray -> Array_kind Naked_masks
  | Pgcscannableproductarray kinds ->
    let rec convert_kind (kind : L.scannable_product_element_kind) :
        P.Array_kind.t =
      match kind with
      | Pint_scannable -> Gc_ignorable_values
      | Paddr_scannable -> Values
      | Pproduct_scannable kinds ->
        Unboxed_product (List.map convert_kind kinds)
    in
    Array_kind (Unboxed_product (List.map convert_kind kinds))
  | Pgcignorableproductarray kinds ->
    let rec convert_kind (kind : L.ignorable_product_element_kind) :
        P.Array_kind.t =
      match kind with
      | Pint_ignorable -> Gc_ignorable_values
      | Punboxedfloat_ignorable Unboxed_float32 -> Naked_float32s
      | Punboxedfloat_ignorable Unboxed_float64 -> Naked_floats
      | Punboxedvector_ignorable Unboxed_vec128 -> Naked_vec128s
      | Punboxedvector_ignorable (Unboxed_vec256 | Unboxed_vec512) ->
        Misc.fatal_error "Arrays of products of wide vectors is not implemented"
      | Punboxedoruntaggedint_ignorable Untagged_int -> Naked_ints
      | Punboxedoruntaggedint_ignorable Untagged_int8 -> Naked_int8s
      | Punboxedoruntaggedint_ignorable Untagged_int16 -> Naked_int16s
      | Punboxedoruntaggedint_ignorable Unboxed_int32 -> Naked_int32s
      | Punboxedoruntaggedint_ignorable Unboxed_int64 -> Naked_int64s
      | Punboxedoruntaggedint_ignorable Unboxed_nativeint -> Naked_nativeints
      | Pproduct_ignorable kinds ->
        Unboxed_product (List.map convert_kind kinds)
    in
    Array_kind (Unboxed_product (List.map convert_kind kinds))
  | Punspecializedarray ->
    Misc.fatal_error
      "Lambda_to_flambda_primitives.convert_array_kind: Punspecializedarray"

let convert_array_kind_for_length dbg kind : P.Array_kind_for_length.t =
  match convert_array_kind dbg kind with
  | Array_kind array_kind -> Array_kind array_kind
  | Float_array_opt_dynamic -> Float_array_opt_dynamic

module Array_ref_kind = struct
  (* CR mshinwell/ncourant: just use [P.Array_ref_kind.t] if that can be
     engineered, and the same for the set kind. *)
  type no_float_array_opt =
    | Immediates
    | Gc_ignorable_values
    | Values
    | Naked_floats
    | Naked_float32s
    | Naked_ints
    | Naked_int8s
    | Naked_int16s
    | Naked_int32s
    | Naked_int64s
    | Naked_nativeints
    | Naked_vec128s
    | Naked_vec256s
    | Naked_vec512s
    | Naked_masks
    | Unboxed_product of no_float_array_opt list

  type t =
    | No_float_array_opt of no_float_array_opt
    | Naked_floats_to_be_boxed of L.locality_mode
end

type converted_array_ref_kind =
  | Array_ref_kind of Array_ref_kind.t
  | Float_array_opt_dynamic_ref of L.locality_mode

let convert_array_ref_kind dbg (kind : L.array_ref_kind) :
    converted_array_ref_kind =
  match kind with
  | Pgenarray_ref mode ->
    check_float_array_optimisation_enabled dbg "Pgenarray_ref";
    Float_array_opt_dynamic_ref mode
  | Paddrarray_ref -> Array_ref_kind (No_float_array_opt Values)
  | Pgcignorableaddrarray_ref ->
    Array_ref_kind (No_float_array_opt Gc_ignorable_values)
  | Pintarray_ref -> Array_ref_kind (No_float_array_opt Immediates)
  | Pfloatarray_ref mode -> Array_ref_kind (Naked_floats_to_be_boxed mode)
  | Punboxedfloatarray_ref Unboxed_float64 ->
    Array_ref_kind (No_float_array_opt Naked_floats)
  | Punboxedfloatarray_ref Unboxed_float32 ->
    Array_ref_kind (No_float_array_opt Naked_float32s)
  | Punboxedoruntaggedintarray_ref Untagged_int ->
    Array_ref_kind (No_float_array_opt Naked_ints)
  | Punboxedoruntaggedintarray_ref Untagged_int8 ->
    Array_ref_kind (No_float_array_opt Naked_int8s)
  | Punboxedoruntaggedintarray_ref Untagged_int16 ->
    Array_ref_kind (No_float_array_opt Naked_int16s)
  | Punboxedoruntaggedintarray_ref Unboxed_int32 ->
    Array_ref_kind (No_float_array_opt Naked_int32s)
  | Punboxedoruntaggedintarray_ref Unboxed_int64 ->
    Array_ref_kind (No_float_array_opt Naked_int64s)
  | Punboxedoruntaggedintarray_ref Unboxed_nativeint ->
    Array_ref_kind (No_float_array_opt Naked_nativeints)
  | Punboxedvectorarray_ref Unboxed_vec128 ->
    Array_ref_kind (No_float_array_opt Naked_vec128s)
  | Punboxedvectorarray_ref Unboxed_vec256 ->
    Array_ref_kind (No_float_array_opt Naked_vec256s)
  | Punboxedvectorarray_ref Unboxed_vec512 ->
    Array_ref_kind (No_float_array_opt Naked_vec512s)
  | Punboxedmaskarray_ref -> Array_ref_kind (No_float_array_opt Naked_masks)
  | Pgcscannableproductarray_ref kinds ->
    let rec convert_kind (kind : L.scannable_product_element_kind) :
        Array_ref_kind.no_float_array_opt =
      match kind with
      | Pint_scannable -> Gc_ignorable_values
      | Paddr_scannable -> Values
      | Pproduct_scannable kinds ->
        Unboxed_product (List.map convert_kind kinds)
    in
    Array_ref_kind
      (No_float_array_opt (Unboxed_product (List.map convert_kind kinds)))
  | Pgcignorableproductarray_ref kinds ->
    let rec convert_kind (kind : L.ignorable_product_element_kind) :
        Array_ref_kind.no_float_array_opt =
      match kind with
      | Pint_ignorable -> Gc_ignorable_values
      | Punboxedfloat_ignorable Unboxed_float32 -> Naked_float32s
      | Punboxedfloat_ignorable Unboxed_float64 -> Naked_floats
      | Punboxedvector_ignorable Unboxed_vec128 -> Naked_vec128s
      | Punboxedvector_ignorable (Unboxed_vec256 | Unboxed_vec512) ->
        Misc.fatal_error "Arrays of products of wide vectors is not implemented"
      | Punboxedoruntaggedint_ignorable Untagged_int -> Naked_ints
      | Punboxedoruntaggedint_ignorable Untagged_int8 -> Naked_int8s
      | Punboxedoruntaggedint_ignorable Untagged_int16 -> Naked_int16s
      | Punboxedoruntaggedint_ignorable Unboxed_int32 -> Naked_int32s
      | Punboxedoruntaggedint_ignorable Unboxed_int64 -> Naked_int64s
      | Punboxedoruntaggedint_ignorable Unboxed_nativeint -> Naked_nativeints
      | Pproduct_ignorable kinds ->
        Unboxed_product (List.map convert_kind kinds)
    in
    Array_ref_kind
      (No_float_array_opt (Unboxed_product (List.map convert_kind kinds)))
  | Punspecializedarray_ref _ ->
    Misc.fatal_error
      "Lambda_to_flambda_primitives.convert_array_ref_kind: \
       Punspecializedarray_ref"

let rec convert_unboxed_product_array_ref_kind
    (kind : Array_ref_kind.no_float_array_opt) : P.Array_kind.t =
  match kind with
  | Immediates -> Immediates
  | Values -> Values
  | Gc_ignorable_values -> Gc_ignorable_values
  | Naked_floats -> Naked_floats
  | Naked_float32s -> Naked_float32s
  | Naked_ints -> Naked_ints
  | Naked_int8s -> Naked_int8s
  | Naked_int16s -> Naked_int16s
  | Naked_int32s -> Naked_int32s
  | Naked_int64s -> Naked_int64s
  | Naked_nativeints -> Naked_nativeints
  | Naked_vec128s -> Naked_vec128s
  | Naked_vec256s | Naked_vec512s | Naked_masks ->
    Misc.fatal_error
      "Arrays of products of wide vectors or masks are not implemented"
  | Unboxed_product kinds ->
    Unboxed_product (List.map convert_unboxed_product_array_ref_kind kinds)

let convert_array_ref_kind_to_array_kind (array_ref_kind : Array_ref_kind.t) :
    P.Array_kind.t =
  match array_ref_kind with
  | Naked_floats_to_be_boxed _ -> Naked_floats
  | No_float_array_opt nfo -> (
    match nfo with
    | Values -> Values
    | Gc_ignorable_values -> Gc_ignorable_values
    | Immediates -> Immediates
    | Naked_floats -> Naked_floats
    | Naked_float32s -> Naked_float32s
    | Naked_ints -> Naked_ints
    | Naked_int8s -> Naked_int8s
    | Naked_int16s -> Naked_int16s
    | Naked_int32s -> Naked_int32s
    | Naked_int64s -> Naked_int64s
    | Naked_nativeints -> Naked_nativeints
    | Naked_vec128s -> Naked_vec128s
    | Naked_vec256s -> Naked_vec256s
    | Naked_vec512s -> Naked_vec512s
    | Naked_masks -> Naked_masks
    | Unboxed_product kinds ->
      Unboxed_product (List.map convert_unboxed_product_array_ref_kind kinds))

let convert_array_ref_kind_for_length dbg array_ref_kind :
    P.Array_kind_for_length.t =
  match convert_array_ref_kind dbg array_ref_kind with
  | Float_array_opt_dynamic_ref _ -> Float_array_opt_dynamic
  | Array_ref_kind array_ref_kind -> (
    match array_ref_kind with
    | Naked_floats_to_be_boxed _ -> Array_kind Naked_floats
    | No_float_array_opt nfo -> (
      match nfo with
      | Values -> Array_kind Values
      | Gc_ignorable_values -> Array_kind Gc_ignorable_values
      | Immediates -> Array_kind Immediates
      | Naked_floats -> Array_kind Naked_floats
      | Naked_float32s -> Array_kind Naked_float32s
      | Naked_ints -> Array_kind Naked_ints
      | Naked_int8s -> Array_kind Naked_int8s
      | Naked_int16s -> Array_kind Naked_int16s
      | Naked_int32s -> Array_kind Naked_int32s
      | Naked_int64s -> Array_kind Naked_int64s
      | Naked_nativeints -> Array_kind Naked_nativeints
      | Naked_vec128s -> Array_kind Naked_vec128s
      | Naked_vec256s -> Array_kind Naked_vec256s
      | Naked_vec512s -> Array_kind Naked_vec512s
      | Naked_masks -> Array_kind Naked_masks
      | Unboxed_product kinds ->
        Array_kind
          (Unboxed_product
             (List.map convert_unboxed_product_array_ref_kind kinds))))

module Array_set_kind = struct
  type no_float_array_opt =
    | Values of P.Init_or_assign.t
    | Gc_ignorable_values
    | Naked_floats
    | Naked_float32s
    | Naked_ints
    | Naked_int8s
    | Naked_int16s
    | Naked_int32s
    | Naked_int64s
    | Naked_nativeints
    | Naked_vec128s
    | Naked_vec256s
    | Naked_vec512s
    | Naked_masks
    | Unboxed_product of no_float_array_opt list

  type t =
    | No_float_array_opt of no_float_array_opt
    | Naked_floats_to_be_unboxed
end

type converted_array_set_kind =
  | Array_set_kind of Array_set_kind.t
  | Float_array_opt_dynamic_set of Alloc_mode.For_assignments.t

let convert_array_set_kind dbg (kind : L.array_set_kind) :
    converted_array_set_kind =
  match kind with
  | Pgenarray_set mode ->
    check_float_array_optimisation_enabled dbg "Pgenarray_set";
    Float_array_opt_dynamic_set (Alloc_mode.For_assignments.from_lambda mode)
  | Paddrarray_set mode ->
    Array_set_kind
      (No_float_array_opt
         (Values (Assignment (Alloc_mode.For_assignments.from_lambda mode))))
  | Pgcignorableaddrarray_set ->
    Array_set_kind (No_float_array_opt Gc_ignorable_values)
  | Pintarray_set -> Array_set_kind (No_float_array_opt Gc_ignorable_values)
  | Pfloatarray_set -> Array_set_kind Naked_floats_to_be_unboxed
  | Punboxedfloatarray_set Unboxed_float64 ->
    Array_set_kind (No_float_array_opt Naked_floats)
  | Punboxedfloatarray_set Unboxed_float32 ->
    Array_set_kind (No_float_array_opt Naked_float32s)
  | Punboxedoruntaggedintarray_set Untagged_int ->
    Array_set_kind (No_float_array_opt Naked_ints)
  | Punboxedoruntaggedintarray_set Untagged_int8 ->
    Array_set_kind (No_float_array_opt Naked_int8s)
  | Punboxedoruntaggedintarray_set Untagged_int16 ->
    Array_set_kind (No_float_array_opt Naked_int16s)
  | Punboxedoruntaggedintarray_set Unboxed_int32 ->
    Array_set_kind (No_float_array_opt Naked_int32s)
  | Punboxedoruntaggedintarray_set Unboxed_int64 ->
    Array_set_kind (No_float_array_opt Naked_int64s)
  | Punboxedoruntaggedintarray_set Unboxed_nativeint ->
    Array_set_kind (No_float_array_opt Naked_nativeints)
  | Punboxedvectorarray_set Unboxed_vec128 ->
    Array_set_kind (No_float_array_opt Naked_vec128s)
  | Punboxedvectorarray_set Unboxed_vec256 ->
    Array_set_kind (No_float_array_opt Naked_vec256s)
  | Punboxedvectorarray_set Unboxed_vec512 ->
    Array_set_kind (No_float_array_opt Naked_vec512s)
  | Punboxedmaskarray_set -> Array_set_kind (No_float_array_opt Naked_masks)
  | Pgcscannableproductarray_set (mode, kinds) ->
    let rec convert_kind (kind : L.scannable_product_element_kind) :
        Array_set_kind.no_float_array_opt =
      match kind with
      | Pint_scannable -> Gc_ignorable_values
      | Paddr_scannable ->
        Values (Assignment (Alloc_mode.For_assignments.from_lambda mode))
      | Pproduct_scannable kinds ->
        Unboxed_product (List.map convert_kind kinds)
    in
    Array_set_kind
      (No_float_array_opt (Unboxed_product (List.map convert_kind kinds)))
  | Pgcignorableproductarray_set kinds ->
    let rec convert_kind (kind : L.ignorable_product_element_kind) :
        Array_set_kind.no_float_array_opt =
      match kind with
      | Pint_ignorable -> Gc_ignorable_values
      | Punboxedfloat_ignorable Unboxed_float32 -> Naked_float32s
      | Punboxedfloat_ignorable Unboxed_float64 -> Naked_floats
      | Punboxedvector_ignorable Unboxed_vec128 -> Naked_vec128s
      | Punboxedvector_ignorable (Unboxed_vec256 | Unboxed_vec512) ->
        Misc.fatal_error "Arrays of products of wide vectors is not implemented"
      | Punboxedoruntaggedint_ignorable Untagged_int -> Naked_ints
      | Punboxedoruntaggedint_ignorable Untagged_int8 -> Naked_int8s
      | Punboxedoruntaggedint_ignorable Untagged_int16 -> Naked_int16s
      | Punboxedoruntaggedint_ignorable Unboxed_int32 -> Naked_int32s
      | Punboxedoruntaggedint_ignorable Unboxed_int64 -> Naked_int64s
      | Punboxedoruntaggedint_ignorable Unboxed_nativeint -> Naked_nativeints
      | Pproduct_ignorable kinds ->
        Unboxed_product (List.map convert_kind kinds)
    in
    Array_set_kind
      (No_float_array_opt (Unboxed_product (List.map convert_kind kinds)))
  | Punspecializedarray_set _ ->
    Misc.fatal_error
      "Lambda_to_flambda_primitives.convert_array_set_kind: \
       Punspecializedarray_set"

let rec convert_unboxed_product_array_set_kind
    (kind : Array_set_kind.no_float_array_opt) : P.Array_kind.t =
  match kind with
  | Gc_ignorable_values -> Gc_ignorable_values
  | Values _init_or_assign -> Values
  | Naked_floats -> Naked_floats
  | Naked_float32s -> Naked_float32s
  | Naked_ints -> Naked_ints
  | Naked_int8s -> Naked_int8s
  | Naked_int16s -> Naked_int16s
  | Naked_int32s -> Naked_int32s
  | Naked_int64s -> Naked_int64s
  | Naked_nativeints -> Naked_nativeints
  | Naked_vec128s -> Naked_vec128s
  | Naked_vec256s | Naked_vec512s | Naked_masks ->
    Misc.fatal_error
      "Arrays of products of wide vectors or masks are not implemented"
  | Unboxed_product kinds ->
    Unboxed_product (List.map convert_unboxed_product_array_set_kind kinds)

let convert_array_set_kind_to_array_kind (array_set_kind : Array_set_kind.t) :
    P.Array_kind.t =
  match array_set_kind with
  | Naked_floats_to_be_unboxed -> Naked_floats
  | No_float_array_opt nfo -> (
    match nfo with
    | Gc_ignorable_values -> Gc_ignorable_values
    | Values _ -> Values
    | Naked_floats -> Naked_floats
    | Naked_float32s -> Naked_float32s
    | Naked_ints -> Naked_ints
    | Naked_int8s -> Naked_int8s
    | Naked_int16s -> Naked_int16s
    | Naked_int32s -> Naked_int32s
    | Naked_int64s -> Naked_int64s
    | Naked_nativeints -> Naked_nativeints
    | Naked_vec128s -> Naked_vec128s
    | Naked_vec256s -> Naked_vec256s
    | Naked_vec512s -> Naked_vec512s
    | Naked_masks -> Naked_masks
    | Unboxed_product kinds ->
      Unboxed_product (List.map convert_unboxed_product_array_set_kind kinds))

let convert_array_set_kind_for_length dbg array_set_kind :
    P.Array_kind_for_length.t =
  match convert_array_set_kind dbg array_set_kind with
  | Float_array_opt_dynamic_set _ -> Float_array_opt_dynamic
  | Array_set_kind Naked_floats_to_be_unboxed -> Array_kind Naked_floats
  | Array_set_kind (No_float_array_opt nfo) -> (
    match nfo with
    | Gc_ignorable_values -> Array_kind Gc_ignorable_values
    | Values _ -> Array_kind Values
    | Naked_floats -> Array_kind Naked_floats
    | Naked_float32s -> Array_kind Naked_float32s
    | Naked_ints -> Array_kind Naked_ints
    | Naked_int8s -> Array_kind Naked_int8s
    | Naked_int16s -> Array_kind Naked_int16s
    | Naked_int32s -> Array_kind Naked_int32s
    | Naked_int64s -> Array_kind Naked_int64s
    | Naked_nativeints -> Array_kind Naked_nativeints
    | Naked_vec128s -> Array_kind Naked_vec128s
    | Naked_vec256s -> Array_kind Naked_vec256s
    | Naked_vec512s -> Array_kind Naked_vec512s
    | Naked_masks -> Array_kind Naked_masks
    | Unboxed_product kinds ->
      Array_kind
        (Unboxed_product (List.map convert_unboxed_product_array_set_kind kinds))
    )

type converted_duplicate_array_kind =
  | Duplicate_array_kind of P.Duplicate_array_kind.t
  | Float_array_opt_dynamic

let convert_array_kind_to_duplicate_array_kind dbg (kind : L.array_kind) :
    converted_duplicate_array_kind =
  match kind with
  | Pgenarray ->
    check_float_array_optimisation_enabled dbg "Pgenarray";
    Float_array_opt_dynamic
  | Paddrarray -> Duplicate_array_kind Values
  | Pgcignorableaddrarray -> Duplicate_array_kind Values
  | Pintarray -> Duplicate_array_kind Immediates
  | Pfloatarray | Punboxedfloatarray Unboxed_float64 ->
    Duplicate_array_kind (Naked_floats { length = None })
  | Punboxedfloatarray Unboxed_float32 ->
    Duplicate_array_kind (Naked_float32s { length = None })
  | Punboxedoruntaggedintarray Untagged_int ->
    Duplicate_array_kind (Naked_ints { length = None })
  | Punboxedoruntaggedintarray Untagged_int8 ->
    Duplicate_array_kind (Naked_int8s { length = None })
  | Punboxedoruntaggedintarray Untagged_int16 ->
    Duplicate_array_kind (Naked_int16s { length = None })
  | Punboxedoruntaggedintarray Unboxed_int32 ->
    Duplicate_array_kind (Naked_int32s { length = None })
  | Punboxedoruntaggedintarray Unboxed_int64 ->
    Duplicate_array_kind (Naked_int64s { length = None })
  | Punboxedoruntaggedintarray Unboxed_nativeint ->
    Duplicate_array_kind (Naked_nativeints { length = None })
  | Punboxedvectorarray Unboxed_vec128 ->
    Duplicate_array_kind (Naked_vec128s { length = None })
  | Punboxedvectorarray Unboxed_vec256 ->
    Duplicate_array_kind (Naked_vec256s { length = None })
  | Punboxedvectorarray Unboxed_vec512 ->
    Duplicate_array_kind (Naked_vec512s { length = None })
  | Punboxedmaskarray -> Duplicate_array_kind (Naked_masks { length = None })
  | Pgcscannableproductarray _ | Pgcignorableproductarray _ ->
    Misc.fatal_error
      "Lambda_to_flambda_primitives.convert_array_kind_to_duplicate_array_kind: \
       unimplemented"
  | Punspecializedarray ->
    Misc.fatal_error
      "Lambda_to_flambda_primitives.convert_array_kind_to_duplicate_array_kind: \
       Punspecializedarray"

let convert_field_read_semantics (sem : L.field_read_semantics) : Mutability.t =
  match sem with Reads_agree -> Immutable | Reads_vary -> Mutable

let bigarray_dim_bound b dimension =
  H.Prim (Unary (Bigarray_length { dimension }, b))

let tag_int (arg : H.expr_primitive) : H.expr_primitive =
  Unary (Tag_immediate, Prim arg)

let tag_int8 (arg : H.expr_primitive) : H.expr_primitive =
  Unary (Num_conv { src = Naked_int8; dst = Tagged_immediate }, Prim arg)

let tag_int16 (arg : H.expr_primitive) : H.expr_primitive =
  Unary (Num_conv { src = Naked_int16; dst = Tagged_immediate }, Prim arg)

let untag_int (arg : H.simple_or_prim) : H.simple_or_prim =
  Prim (Unary (Untag_immediate, arg))

let untag_int8 (arg : H.simple_or_prim) : H.simple_or_prim =
  Prim (Unary (Num_conv { src = Tagged_immediate; dst = Naked_int8 }, arg))

let untag_int16 (arg : H.simple_or_prim) : H.simple_or_prim =
  Prim (Unary (Num_conv { src = Tagged_immediate; dst = Naked_int16 }, arg))

let unbox_float32 (arg : H.simple_or_prim) : H.simple_or_prim =
  Prim (Unary (Unbox_number K.Boxable_number.Naked_float32, arg))

let box_float32 (mode : L.locality_mode) (arg : H.expr_primitive)
    ~current_alloc_region ~current_region : H.expr_primitive =
  Unary
    ( Box_number
        ( K.Boxable_number.Naked_float32,
          Alloc_mode.For_allocations.from_lambda mode ~current_alloc_region
            ~current_region ),
      Prim arg )

let box_float (mode : L.locality_mode) (arg : H.expr_primitive)
    ~current_alloc_region ~current_region : H.expr_primitive =
  Unary
    ( Box_number
        ( K.Boxable_number.Naked_float,
          Alloc_mode.For_allocations.from_lambda mode ~current_alloc_region
            ~current_region ),
      Prim arg )

let unbox_float (arg : H.simple_or_prim) : H.simple_or_prim =
  Prim (Unary (Unbox_number K.Boxable_number.Naked_float, arg))

let box_bint bi mode (arg : H.expr_primitive) ~current_alloc_region
    ~current_region : H.expr_primitive =
  Unary
    ( Box_number
        ( boxable_number_of_boxed_integer bi,
          Alloc_mode.For_allocations.from_lambda mode ~current_alloc_region
            ~current_region ),
      Prim arg )

let unbox_bint bi (arg : H.simple_or_prim) : H.simple_or_prim =
  Prim (Unary (Unbox_number (boxable_number_of_boxed_integer bi), arg))

let box_vec128 mode (arg : H.expr_primitive) ~current_alloc_region
    ~current_region : H.expr_primitive =
  Unary
    ( Box_number
        ( Naked_vec128,
          Alloc_mode.For_allocations.from_lambda mode ~current_alloc_region
            ~current_region ),
      Prim arg )

let unbox_vec128 (arg : H.simple_or_prim) : H.simple_or_prim =
  Prim (Unary (Unbox_number Naked_vec128, arg))

let box_vec256 mode (arg : H.expr_primitive) ~current_alloc_region
    ~current_region : H.expr_primitive =
  Unary
    ( Box_number
        ( Naked_vec256,
          Alloc_mode.For_allocations.from_lambda mode ~current_alloc_region
            ~current_region ),
      Prim arg )

let unbox_vec256 (arg : H.simple_or_prim) : H.simple_or_prim =
  Prim (Unary (Unbox_number Naked_vec256, arg))

let box_vec512 mode (arg : H.expr_primitive) ~current_alloc_region
    ~current_region : H.expr_primitive =
  Unary
    ( Box_number
        ( Naked_vec512,
          Alloc_mode.For_allocations.from_lambda mode ~current_alloc_region
            ~current_region ),
      Prim arg )

let unbox_vec512 (arg : H.simple_or_prim) : H.simple_or_prim =
  Prim (Unary (Unbox_number Naked_vec512, arg))

let box_mask mode (arg : H.expr_primitive) ~current_alloc_region ~current_region
    : H.expr_primitive =
  Unary
    ( Box_number
        ( Naked_mask,
          Alloc_mode.For_allocations.from_lambda mode ~current_alloc_region
            ~current_region ),
      Prim arg )

let unbox_mask (arg : H.simple_or_prim) : H.simple_or_prim =
  Prim (Unary (Unbox_number Naked_mask, arg))

let convert_lambda_index_to_standard_int_or_float
    (index_kind : L.array_index_kind) : I_or_f.t =
  match index_kind with
  | Ptagged_int_index -> Tagged_immediate
  | Punboxed_or_untagged_integer_index width ->
    standard_int_or_float_of_unboxed_integer width

let convert_index_to_tagged_int ~index ~(index_kind : Lambda.array_index_kind) =
  match index_kind with
  | Ptagged_int_index -> index
  | Punboxed_or_untagged_integer_index ubint ->
    H.Prim
      (Unary
         ( Num_conv
             { src = standard_int_or_float_of_unboxed_integer ubint;
               dst = Tagged_immediate
             },
           index ))

let convert_index_to_naked_nativeint ~index
    ~(index_kind : Lambda.array_index_kind) =
  let src = convert_lambda_index_to_standard_int_or_float index_kind in
  H.Prim (Unary (Num_conv { src; dst = Naked_nativeint }, index))

let convert_index_to_naked_int64 ~index ~(index_kind : Lambda.array_index_kind)
    =
  let src = convert_lambda_index_to_standard_int_or_float index_kind in
  H.Prim (Unary (Num_conv { src; dst = Naked_int64 }, index))

let check_non_negative_imm imm prim_name =
  if not (Target_ocaml_int.is_non_negative imm)
  then
    Misc.fatal_errorf "%s with negative index %a" prim_name
      Target_ocaml_int.print imm

(* Smart constructor for checked accesses *)
let checked_access ~dbg ~primitive ~conditions : H.expr_primitive =
  Checked
    { primitive;
      validity_conditions = conditions;
      failure = Index_out_of_bounds;
      dbg
    }

let checked_alignment ~dbg ~primitive ~conditions : H.expr_primitive =
  Checked
    { primitive;
      validity_conditions = conditions;
      failure = Address_was_misaligned;
      dbg
    }

let check_bound ~(index_kind : Lambda.array_index_kind) ~(bound_kind : I.t)
    ~index ~bound : H.expr_primitive =
  let index_kind =
    match index_kind with
    | Ptagged_int_index -> I.Tagged_immediate
    | Punboxed_or_untagged_integer_index width ->
      standard_int_of_unboxed_integer width
  in
  let comp_kind : I.t =
    match index_kind, bound_kind with
    | Tagged_immediate, Tagged_immediate -> Tagged_immediate
    | Naked_int64, _ | _, Naked_int64 -> Naked_int64
    | ( ( Naked_nativeint | Tagged_immediate | Naked_immediate | Naked_int32
        | Naked_int16 | Naked_int8 ),
        ( Naked_nativeint | Tagged_immediate | Naked_immediate | Naked_int32
        | Naked_int16 | Naked_int8 ) ) ->
      Naked_nativeint
  in
  let conv x ~src =
    if I.equal src comp_kind
    then x
    else
      let src = I_or_f.of_standard_int src in
      let dst = I_or_f.of_standard_int comp_kind in
      H.Prim (Unary (Num_conv { src; dst }, x))
  in
  let index = conv index ~src:index_kind in
  let bound = conv bound ~src:bound_kind in
  Binary (Int_comp (comp_kind, Yielding_bool (Lt Unsigned)), index, bound)

(* This computes the maximum of a given value [x] with zero, in an optimized
   way. It takes as named argument the size (in bytes) of an integer register on
   the target architecture.

   It is equivalent to the `max_or_zero` function in `cmm_helpers.ml` *)
let max_with_zero ~machine_width x =
  let size_int = Target_system.Machine_width.size_in_bytes machine_width in
  let register_bitsize_minus_one =
    H.Simple
      (Simple.const
         (Reg_width_const.naked_immediate
            (Target_ocaml_int.of_int machine_width ((size_int * 8) - 1))))
  in
  let sign =
    H.Prim
      (Binary (Int_shift (Naked_nativeint, Asr), x, register_bitsize_minus_one))
  in
  let minus_one =
    H.Simple
      (Simple.const
         (Reg_width_const.naked_nativeint
            (Targetint_32_64.of_int machine_width (-1))))
  in
  let sign_negation =
    H.Prim (Binary (Int_arith (Naked_nativeint, Xor), sign, minus_one))
  in
  let ret =
    H.Prim (Binary (Int_arith (Naked_nativeint, And), sign_negation, x))
  in
  ret

(* actual (strict) upper bound for an index in a string-like read/write *)
let actual_max_length_for_string_like_access_as_nativeint ~machine_width
    ~access_len length =
  (* offset to subtract from the length depending on the size of the
     read/write *)
  let length_offset_of_size size =
    Targetint_32_64.of_int machine_width (size - 1)
  in
  (* We need to convert the length into a naked_nativeint because the optimised
     version of the max_with_zero function needs to be on machine-width integers
     to work (or at least on an integer number of bytes to work). *)
  let length =
    H.Prim
      (Unary (Num_conv { src = Naked_immediate; dst = Naked_nativeint }, length))
  in
  match access_len with
  | 1 -> length (* micro-optimization *)
  | _ ->
    let offset = length_offset_of_size access_len in
    let reduced_length =
      H.Prim
        (Binary
           ( Int_arith (Naked_nativeint, Sub),
             length,
             Simple (Simple.const (Reg_width_const.naked_nativeint offset)) ))
    in
    max_with_zero ~machine_width reduced_length

(* String-like validity conditions *)

let string_like_access_validity_condition ~machine_width ~access_len ~length
    ~index_kind index : H.expr_primitive =
  check_bound ~index_kind ~bound_kind:Naked_nativeint ~index
    ~bound:
      (actual_max_length_for_string_like_access_as_nativeint ~machine_width
         ~access_len length)

let string_or_bytes_access_validity_condition ~machine_width str kind
    ~access_len ~index_kind index : H.expr_primitive =
  string_like_access_validity_condition ~index_kind index ~machine_width
    ~access_len
    ~length:(Prim (Unary (String_length kind, str)))

let bigstring_access_validity_condition ~machine_width big_str access_len
    ~index_kind index : H.expr_primitive =
  string_like_access_validity_condition ~index_kind index ~machine_width
    ~access_len
    ~length:(bigarray_dim_bound big_str 1)

let bigstring_alignment_validity_condition ~machine_width bstr alignment
    tagged_index : H.expr_primitive =
  Binary
    ( Int_comp (I.Naked_immediate, Yielding_bool Eq),
      Prim
        (Binary (Bigarray_get_alignment alignment, bstr, untag_int tagged_index)),
      Simple (Simple.untagged_const_zero machine_width) )

let checked_string_or_bytes_access ~dbg ~machine_width ~access_len ~align
    ~primitive kind string ~index_kind index =
  assert (align = 0);
  checked_access ~dbg ~primitive
    ~conditions:
      [ string_or_bytes_access_validity_condition ~machine_width string kind
          ~access_len ~index_kind index ]

let checked_bigstring_access ~dbg ~machine_width ~access_len ~align ~primitive
    arg1 ~index_kind arg2 =
  let primitive =
    match align > 0 with
    | true ->
      checked_alignment ~dbg ~primitive
        ~conditions:
          [ bigstring_alignment_validity_condition ~machine_width arg1 align
              (convert_index_to_tagged_int ~index:arg2 ~index_kind) ]
    | false -> primitive
  in
  checked_access ~dbg ~primitive
    ~conditions:
      [ bigstring_access_validity_condition ~machine_width arg1 access_len
          ~index_kind arg2 ]

(* String-like loads *)
let string_like_load ~dbg ~checks
    ~(access_size : Flambda_primitive.string_accessor_width) ~machine_width
    (kind : P.string_like_value) mode ~boxed_or_tagged string ~index_kind index
    ~current_alloc_region ~current_region =
  let unsafe_load =
    let index = convert_index_to_naked_nativeint ~index ~index_kind in
    let wrap =
      match access_size, mode with
      | (Eight | Sixteen), None ->
        assert boxed_or_tagged;
        tag_int
      | Eight_signed, None -> if boxed_or_tagged then tag_int8 else Fun.id
      | Sixteen_signed, None -> if boxed_or_tagged then tag_int16 else Fun.id
      | Thirty_two, Some mode ->
        if boxed_or_tagged
        then box_bint Boxed_int32 mode ~current_alloc_region ~current_region
        else Fun.id
      | Single, Some mode ->
        if boxed_or_tagged
        then box_float32 mode ~current_alloc_region ~current_region
        else Fun.id
      | Sixty_four, Some mode ->
        if boxed_or_tagged
        then box_bint Boxed_int64 mode ~current_alloc_region ~current_region
        else Fun.id
      | One_twenty_eight _, Some mode ->
        if boxed_or_tagged
        then box_vec128 mode ~current_alloc_region ~current_region
        else Fun.id
      | Two_fifty_six _, Some mode ->
        if boxed_or_tagged
        then box_vec256 mode ~current_alloc_region ~current_region
        else Fun.id
      | Five_twelve _, Some mode ->
        if boxed_or_tagged
        then box_vec512 mode ~current_alloc_region ~current_region
        else Fun.id
      | Mask, Some mode ->
        if boxed_or_tagged
        then box_mask mode ~current_alloc_region ~current_region
        else Fun.id
      | (Eight | Eight_signed | Sixteen | Sixteen_signed), Some _
      | ( ( Thirty_two | Single | Sixty_four | One_twenty_eight _
          | Two_fifty_six _ | Five_twelve _ | Mask ),
          None ) ->
        Misc.fatal_error "Inconsistent alloc_mode for string or bytes load"
    in
    wrap (Binary (String_or_bigstring_load (kind, access_size), string, index))
  in
  match checks with
  | None -> unsafe_load
  | Some (~len, ~align) ->
    let check_access =
      match kind with
      | String -> checked_string_or_bytes_access String
      | Bytes -> checked_string_or_bytes_access Bytes
      | Bigstring -> checked_bigstring_access
    in
    check_access ~dbg ~machine_width ~access_len:len ~align
      ~primitive:unsafe_load string ~index_kind index

let get_header obj mode ~current_alloc_region ~current_region =
  let wrap hd =
    box_bint Boxed_nativeint mode hd ~current_alloc_region ~current_region
  in
  wrap (Unary (Get_header, obj))

(* Bytes-like set *)
let bytes_like_set ~dbg ~checks
    ~(access_size : Flambda_primitive.string_accessor_width) ~machine_width
    (kind : P.bytes_like_value) ~boxed_or_tagged bytes ~index_kind index
    new_value =
  let unsafe_set =
    let index = convert_index_to_naked_nativeint ~index ~index_kind in
    let wrap =
      match access_size with
      | Eight | Eight_signed -> if boxed_or_tagged then untag_int8 else Fun.id
      | Sixteen | Sixteen_signed ->
        if boxed_or_tagged then untag_int16 else Fun.id
      | Thirty_two -> if boxed_or_tagged then unbox_bint Boxed_int32 else Fun.id
      | Single -> if boxed_or_tagged then unbox_float32 else Fun.id
      | Sixty_four -> if boxed_or_tagged then unbox_bint Boxed_int64 else Fun.id
      | One_twenty_eight _ -> if boxed_or_tagged then unbox_vec128 else Fun.id
      | Two_fifty_six _ -> if boxed_or_tagged then unbox_vec256 else Fun.id
      | Five_twelve _ -> if boxed_or_tagged then unbox_vec512 else Fun.id
      | Mask -> if boxed_or_tagged then unbox_mask else Fun.id
    in
    H.Ternary
      (Bytes_or_bigstring_set (kind, access_size), bytes, index, wrap new_value)
  in
  match checks with
  | None -> unsafe_set
  | Some (~len, ~align) ->
    let check_access =
      match kind with
      | Bytes -> checked_string_or_bytes_access Bytes
      | Bigstring -> checked_bigstring_access
    in
    check_access ~dbg ~machine_width ~access_len:len ~align
      ~primitive:unsafe_set bytes ~index_kind index

(* Array bounds checks *)

(* The following function constructs bounds checks based on two things:

   1. The array length kind, which specifies the representation of the array,
   including any unboxed product types. This kind is used to establish the
   starting field index in the runtime value where the access(es) is/are going
   to occur, in addition to how many fields are going to be accessed at a
   minimum. "How many fields" is always one except in the case where unboxed
   products are involved: in such cases, more than one field may be accessed.
   "At a minimum" only applies for vector reinterpret operations as described
   next; in all other cases this number is exact.

   2. The [num_consecutive_elements_being_accessed]. "Elements" here refers to
   the non-unarized elements as the user sees via the array get/set primitives.
   This value is always 1 except in the case where the array operation is in
   fact really a reinterpret operation with a vector input or output (for
   example an array of naked floats being read as a 128-bit vector of such
   floats). In these latter cases the value of
   [num_consecutive_elements_being_accessed] may be greater than 1. This value
   may not be greater than 1 if unboxed products are involved, at present. *)

(* CR mshinwell: When considering vectors and unboxed products, we should think
   again about whether the abstractions/concepts here can be improved. *)
let multiple_word_array_access_validity_condition array ~machine_width
    array_length_kind (index_kind : L.array_index_kind)
    ~num_consecutive_elements_being_accessed ~index =
  let width_in_scalars_per_access =
    P.Array_kind_for_length.width_in_scalars array_length_kind
  in
  assert (width_in_scalars_per_access >= 1);
  let length_tagged = H.Prim (Unary (Array_length array_length_kind, array)) in
  if num_consecutive_elements_being_accessed < 1
  then
    Misc.fatal_errorf
      "Invalid num_consecutive_elements_being_accessed value: %d"
      num_consecutive_elements_being_accessed
  else if
    width_in_scalars_per_access > 1
    && num_consecutive_elements_being_accessed > 1
  then
    Misc.fatal_error
      "Unboxed product arrays cannot involve vector accesses at present"
  else if
    width_in_scalars_per_access = 1
    && num_consecutive_elements_being_accessed = 1
  then
    (* Ensure good code generation in the common case. *)
    check_bound ~index_kind ~bound_kind:Tagged_immediate ~index
      ~bound:length_tagged
  else
    let length_untagged = untag_int length_tagged in
    let reduced_length_untagged =
      if num_consecutive_elements_being_accessed = 1
      then length_untagged
      else
        (* This is used for vector accesses, where no unarization is
           involved. *)
        H.Prim
          (Binary
             ( Int_arith (Naked_immediate, Sub),
               length_untagged,
               Simple
                 (Simple.untagged_const_int
                    (Target_ocaml_int.of_int machine_width
                       (num_consecutive_elements_being_accessed - 1))) ))
    in
    (* We need to convert the length into a naked_nativeint because the
       optimised version of the max_with_zero function needs to be on
       machine-width integers to work (or at least on an integer number of bytes
       to work). *)
    let reduced_length_nativeint =
      H.Prim
        (Unary
           ( Num_conv { src = Naked_immediate; dst = Naked_nativeint },
             reduced_length_untagged ))
    in
    let nativeint_bound =
      max_with_zero ~machine_width reduced_length_nativeint
    in
    let nativeint_bound : H.simple_or_prim =
      if width_in_scalars_per_access = 1
      then nativeint_bound
      else
        (* This is used for unboxed product accesses. [index] is in non-unarized
           terms and we don't touch it, to avoid risks of overflow. Instead we
           compute the non-unarized bound, then compare against that. *)
        Prim
          (Binary
             ( Int_arith (Naked_nativeint, Div Signed),
               nativeint_bound,
               Simple
                 (Simple.const
                    (Reg_width_const.naked_nativeint
                       (Targetint_32_64.of_int machine_width
                          width_in_scalars_per_access))) ))
    in
    check_bound ~index_kind ~bound_kind:Naked_nativeint ~index
      ~bound:nativeint_bound

(* Array vector load/store *)
(* CR mshinwell: it seems like these could be folded into the normal array
   load/store functions below *)

let array_vector_access_validity_condition array ~machine_width
    ~(vec_kind : Vector_types.Kind.t) (array_kind : P.Array_kind.t) ~index_kind
    index =
  let size_of_element =
    match array_kind with
    | Naked_vec128s -> 16
    | Naked_vec256s -> 32
    | Naked_vec512s -> 64
    | Naked_floats | Immediates | Naked_ints | Naked_int64s | Naked_nativeints
    | Naked_masks ->
      8
    | Naked_int32s | Naked_float32s -> 4
    | Naked_int16s -> 2
    | Naked_int8s -> 1
    | Gc_ignorable_values | Values ->
      Misc.fatal_error
        "Attempted to load/store a SIMD vector from/to a value array."
    | Unboxed_product _ ->
      (* CR mshinwell: support unboxed products involving vectors? *)
      Misc.fatal_error
        "Attempted to load/store a SIMD vector from/to an unboxed product \
         array, which is not yet supported."
  in
  let size_of_access =
    match vec_kind with Vec128 -> 16 | Vec256 -> 32 | Vec512 -> 64
  in
  let num_consecutive_elements_being_accessed =
    (size_of_access + (size_of_element - 1)) / size_of_element
  in
  multiple_word_array_access_validity_condition array ~machine_width
    (Array_kind array_kind) index_kind ~num_consecutive_elements_being_accessed
    ~index

let check_array_vector_access ~dbg ~machine_width ~array array_kind ~index_kind
    ~index ~vec_kind primitive : H.expr_primitive =
  checked_access ~primitive
    ~conditions:
      [ array_vector_access_validity_condition ~machine_width ~vec_kind array
          array_kind ~index_kind index ]
    ~dbg

let array_like_load_vec ~dbg ~machine_width ~unsafe ~mode ~boxed
    ~current_alloc_region ~current_region ~(vec_kind : Vector_types.Kind.t)
    array_kind array ~index_kind index =
  let load_kind, box =
    match vec_kind with
    | Vec128 -> P.Array_load_kind.Naked_vec128s, box_vec128
    | Vec256 -> P.Array_load_kind.Naked_vec256s, box_vec256
    | Vec512 -> P.Array_load_kind.Naked_vec512s, box_vec512
  in
  let primitive =
    let index = convert_index_to_tagged_int ~index ~index_kind in
    H.Binary (Array_load (array_kind, load_kind, Mutable), array, index)
  in
  let primitive =
    if boxed
    then box mode ~current_alloc_region ~current_region primitive
    else primitive
  in
  if unsafe
  then primitive
  else
    check_array_vector_access ~dbg ~machine_width ~array array_kind ~index_kind
      ~index ~vec_kind primitive

let array_like_set_vec ~dbg ~machine_width ~unsafe ~boxed
    ~(vec_kind : Vector_types.Kind.t) array_kind array ~index_kind index
    new_value =
  let set_kind, unbox =
    match vec_kind with
    | Vec128 -> P.Array_set_kind.Naked_vec128s, unbox_vec128
    | Vec256 -> P.Array_set_kind.Naked_vec256s, unbox_vec256
    | Vec512 -> P.Array_set_kind.Naked_vec512s, unbox_vec512
  in
  let new_value = if boxed then unbox new_value else new_value in
  let primitive =
    let index = convert_index_to_tagged_int ~index ~index_kind in
    H.Ternary (Array_set (array_kind, set_kind), array, index, new_value)
  in
  if unsafe
  then primitive
  else
    check_array_vector_access ~dbg ~machine_width ~array array_kind ~index_kind
      ~index ~vec_kind primitive

(* Bigarray accesses *)
let bigarray_box_or_tag_raw_value_to_read kind alloc_mode =
  let error what =
    Misc.fatal_errorf "Don't know how to box %s after reading it in a bigarray"
      what
  in
  match P.Bigarray_kind.element_kind kind with
  | Value -> Fun.id
  | Naked_number Naked_immediate -> fun arg -> H.Unary (Tag_immediate, Prim arg)
  | Naked_number Naked_float32 ->
    fun arg -> H.Unary (Box_number (Naked_float32, alloc_mode), Prim arg)
  | Naked_number Naked_float ->
    fun arg -> H.Unary (Box_number (Naked_float, alloc_mode), Prim arg)
  | Naked_number Naked_int8 ->
    fun arg ->
      H.Unary (Num_conv { src = Naked_int8; dst = Tagged_immediate }, Prim arg)
  | Naked_number Naked_int16 ->
    fun arg ->
      H.Unary (Num_conv { src = Naked_int16; dst = Tagged_immediate }, Prim arg)
  | Naked_number Naked_int32 ->
    fun arg -> H.Unary (Box_number (Naked_int32, alloc_mode), Prim arg)
  | Naked_number Naked_int64 ->
    fun arg -> H.Unary (Box_number (Naked_int64, alloc_mode), Prim arg)
  | Naked_number Naked_nativeint ->
    fun arg -> H.Unary (Box_number (Naked_nativeint, alloc_mode), Prim arg)
  | Naked_number Naked_vec128 ->
    fun arg -> H.Unary (Box_number (Naked_vec128, alloc_mode), Prim arg)
  | Naked_number Naked_vec256 ->
    fun arg -> H.Unary (Box_number (Naked_vec256, alloc_mode), Prim arg)
  | Naked_number Naked_vec512 ->
    fun arg -> H.Unary (Box_number (Naked_vec512, alloc_mode), Prim arg)
  | Naked_number Naked_mask -> error "a mask"
  | Region -> error "a region expression"
  | Rec_info -> error "recursion info"

let bigarray_unbox_or_untag_value_to_store kind =
  let error what =
    Misc.fatal_errorf "Don't know how to unbox %s to store it in a bigarray"
      what
  in
  match P.Bigarray_kind.element_kind kind with
  | Value -> Fun.id
  | Naked_number Naked_immediate ->
    fun arg -> H.Prim (Unary (Untag_immediate, arg))
  | Naked_number Naked_float32 ->
    fun arg -> H.Prim (Unary (Unbox_number Naked_float32, arg))
  | Naked_number Naked_float ->
    fun arg -> H.Prim (Unary (Unbox_number Naked_float, arg))
  | Naked_number Naked_int8 ->
    fun arg ->
      H.Prim
        (Unary (Num_conv { src = Tagged_immediate; dst = Naked_int8 }, arg))
  | Naked_number Naked_int16 ->
    fun arg ->
      H.Prim
        (Unary (Num_conv { src = Tagged_immediate; dst = Naked_int16 }, arg))
  | Naked_number Naked_int32 ->
    fun arg -> H.Prim (Unary (Unbox_number Naked_int32, arg))
  | Naked_number Naked_int64 ->
    fun arg -> H.Prim (Unary (Unbox_number Naked_int64, arg))
  | Naked_number Naked_nativeint ->
    fun arg -> H.Prim (Unary (Unbox_number Naked_nativeint, arg))
  | Naked_number Naked_vec128 ->
    fun arg -> H.Prim (Unary (Unbox_number Naked_vec128, arg))
  | Naked_number Naked_vec256 ->
    fun arg -> H.Prim (Unary (Unbox_number Naked_vec256, arg))
  | Naked_number Naked_vec512 ->
    fun arg -> H.Prim (Unary (Unbox_number Naked_vec512, arg))
  | Naked_number Naked_mask -> error "a mask"
  | Region -> error "a region expression"
  | Rec_info -> error "recursion info"

(* CR Gbury: this function in effect duplicates the bigarray_length access: one
   is done in the validity check, and one in the final offset computation,
   whereas cmmgen let-binds this access. It might matter for the performance,
   although the processor cache might make it not matter at all. *)
let bigarray_indexing ~machine_width layout b args =
  let num_dim = List.length args in
  let rec aux dim delta_dim = function
    | [] -> assert false
    | [index] ->
      let bound = bigarray_dim_bound b dim in
      let check =
        check_bound ~index_kind:Ptagged_int_index ~bound_kind:Naked_immediate
          ~index ~bound
      in
      [check], index
    | index :: r ->
      let checks, rem = aux (dim + delta_dim) delta_dim r in
      let bound = bigarray_dim_bound b dim in
      let check =
        check_bound ~index_kind:Ptagged_int_index ~bound_kind:Naked_immediate
          ~index ~bound
      in
      (* CR gbury: because we tag bound, and the tagged multiplication untags
         it, we might be left with a needless zero-extend here. *)
      let tmp =
        H.Prim
          (Binary
             ( Int_arith (I.Tagged_immediate, Mul),
               rem,
               Prim (Unary (Tag_immediate, bound)) ))
      in
      let offset =
        H.Prim (Binary (Int_arith (I.Tagged_immediate, Add), tmp, index))
      in
      check :: checks, offset
  in
  match (layout : P.Bigarray_layout.t) with
  | C -> aux num_dim (-1) (List.rev args)
  | Fortran ->
    aux 1 1
      (List.map
         (fun idx ->
           H.Prim
             (Binary
                ( Int_arith (I.Tagged_immediate, Sub),
                  idx,
                  H.Simple
                    (Simple.const_int (Target_ocaml_int.one machine_width)) )))
         args)

let bigarray_access ~machine_width ~dbg ~unsafe ~access layout b indexes =
  let num_dim = List.length indexes in
  let checks, offset = bigarray_indexing ~machine_width layout b indexes in
  let primitive = access num_dim offset in
  if unsafe
  then primitive
  else checked_access ~dbg ~conditions:checks ~primitive

let bigarray_load ~machine_width ~dbg ~unsafe kind layout b indexes =
  let access num_dim offset =
    H.Binary (Bigarray_load (num_dim, kind, layout), b, offset)
  in
  bigarray_access ~machine_width ~dbg ~unsafe ~access layout b indexes

let bigarray_set ~machine_width ~dbg ~unsafe kind layout b indexes value =
  let access num_dim offset =
    H.Ternary (Bigarray_set (num_dim, kind, layout), b, offset, value)
  in
  bigarray_access ~machine_width ~dbg ~unsafe ~access layout b indexes

(* Array accesses *)
let array_access_validity_condition array array_kind index
    ~(index_kind : L.array_index_kind) ~machine_width =
  [ multiple_word_array_access_validity_condition array ~machine_width
      array_kind index_kind ~num_consecutive_elements_being_accessed:1 ~index ]

let check_array_access ~dbg ~array array_kind ~index ~index_kind ~machine_width
    primitive : H.expr_primitive =
  checked_access ~primitive
    ~conditions:
      (array_access_validity_condition array array_kind index ~index_kind
         ~machine_width)
    ~dbg

let compute_array_indexes ~machine_width ~index ~num_elts =
  if num_elts <= 0 then Misc.fatal_errorf "Illegal num_elts value: %d" num_elts;
  List.init num_elts (fun offset ->
      assert (offset >= 0);
      if offset = 0
      then index
      else
        H.Prim
          (Binary
             ( Int_arith (Tagged_immediate, Add),
               index,
               Simple
                 (Simple.const_int
                    (Target_ocaml_int.of_int machine_width offset)) )))

let rec array_load_unsafe ~machine_width ~array ~index
    ~(mut : Lambda.mutable_flag) array_kind (array_ref_kind : Array_ref_kind.t)
    ~current_alloc_region ~current_region : H.expr_primitive list =
  (* CR mshinwell/ncourant: can we avoid taking [array_kind] here? *)
  let mut' : Mutability.t =
    match mut with
    | Immutable | Immutable_unique -> Immutable
    | Mutable -> Mutable
  in
  match array_ref_kind with
  | Naked_floats_to_be_boxed mode ->
    [ box_float mode
        (Binary (Array_load (array_kind, Naked_floats, mut'), array, index))
        ~current_alloc_region ~current_region ]
  | No_float_array_opt (Unboxed_product array_ref_kinds) ->
    let rec unarize_kind (array_ref_kind : Array_ref_kind.no_float_array_opt) :
        Array_ref_kind.t list =
      match array_ref_kind with
      | Immediates -> [Array_ref_kind.No_float_array_opt Immediates]
      | Values -> [Array_ref_kind.No_float_array_opt Values]
      | Gc_ignorable_values ->
        [Array_ref_kind.No_float_array_opt Gc_ignorable_values]
      | Naked_floats -> [Array_ref_kind.No_float_array_opt Naked_floats]
      | Naked_float32s -> [Array_ref_kind.No_float_array_opt Naked_float32s]
      | Naked_ints -> [Array_ref_kind.No_float_array_opt Naked_ints]
      | Naked_int8s -> [Array_ref_kind.No_float_array_opt Naked_int8s]
      | Naked_int16s -> [Array_ref_kind.No_float_array_opt Naked_int16s]
      | Naked_int32s -> [Array_ref_kind.No_float_array_opt Naked_int32s]
      | Naked_int64s -> [Array_ref_kind.No_float_array_opt Naked_int64s]
      | Naked_nativeints -> [Array_ref_kind.No_float_array_opt Naked_nativeints]
      | Naked_vec128s -> [Array_ref_kind.No_float_array_opt Naked_vec128s]
      | Naked_vec256s -> [Array_ref_kind.No_float_array_opt Naked_vec256s]
      | Naked_vec512s -> [Array_ref_kind.No_float_array_opt Naked_vec512s]
      | Naked_masks -> [Array_ref_kind.No_float_array_opt Naked_masks]
      | Unboxed_product kinds -> List.concat_map unarize_kind kinds
    in
    let unarized = List.concat_map unarize_kind array_ref_kinds in
    let index : H.expr_primitive =
      let multiplier =
        List.length unarized
        |> Target_ocaml_int.of_int machine_width
        |> Simple.const_int
      in
      Binary (Int_arith (Tagged_immediate, Mul), index, Simple multiplier)
    in
    let indexes =
      (* Reminder: all of the unarized components are machine word width. *)
      compute_array_indexes ~machine_width ~index:(Prim index)
        ~num_elts:(List.length unarized)
    in
    List.concat_map
      (fun (index, array_ref_kind) ->
        array_load_unsafe ~machine_width ~array ~index ~mut array_kind
          array_ref_kind ~current_alloc_region ~current_region)
      (List.combine indexes unarized)
  | No_float_array_opt
      (( Immediates | Gc_ignorable_values | Values | Naked_floats
       | Naked_float32s | Naked_ints | Naked_int8s | Naked_int16s | Naked_int32s
       | Naked_int64s | Naked_nativeints | Naked_vec128s | Naked_vec256s
       | Naked_vec512s | Naked_masks ) as nfo) ->
    let array_load_kind : P.Array_load_kind.t =
      match nfo with
      | Immediates -> Immediates
      | Values -> Values
      | Gc_ignorable_values -> Gc_ignorable_values
      | Naked_floats -> Naked_floats
      | Naked_float32s -> Naked_float32s
      | Naked_ints -> Naked_ints
      | Naked_int8s -> Naked_int8s
      | Naked_int16s -> Naked_int16s
      | Naked_int32s -> Naked_int32s
      | Naked_int64s -> Naked_int64s
      | Naked_nativeints -> Naked_nativeints
      | Naked_vec128s -> Naked_vec128s
      | Naked_vec256s -> Naked_vec256s
      | Naked_vec512s -> Naked_vec512s
      | Naked_masks -> Naked_masks
      | Unboxed_product _ -> assert false
    in
    [Binary (Array_load (array_kind, array_load_kind, mut'), array, index)]

let array_load_unsafe ~machine_width ~array ~index ~mut array_kind
    array_load_kind ~current_alloc_region ~current_region =
  array_load_unsafe ~machine_width ~array ~index ~mut array_kind array_load_kind
    ~current_alloc_region ~current_region
  |> H.maybe_create_unboxed_product

let rec array_set_unsafe ~machine_width dbg ~array ~index array_kind
    (array_set_kind : Array_set_kind.t) ~new_values : H.expr_primitive list =
  let[@local] normal_case array_set_kind new_values =
    match new_values with
    | [new_value] ->
      [ H.Ternary
          (Array_set (array_kind, array_set_kind), array, index, new_value) ]
    | [] | _ :: _ ->
      Misc.fatal_errorf "Wrong arity for array_set_unsafe in normal_case:@ %a"
        Debuginfo.print_compact dbg
  in
  match array_set_kind with
  | Naked_floats_to_be_unboxed ->
    normal_case Naked_floats (List.map unbox_float new_values)
  | No_float_array_opt (Unboxed_product array_set_kinds) ->
    let rec unarize_kind (array_set_kind : Array_set_kind.no_float_array_opt) :
        Array_set_kind.t list =
      match array_set_kind with
      | Values init_or_assign ->
        [Array_set_kind.No_float_array_opt (Values init_or_assign)]
      | Gc_ignorable_values ->
        [Array_set_kind.No_float_array_opt Gc_ignorable_values]
      | Naked_floats -> [Array_set_kind.No_float_array_opt Naked_floats]
      | Naked_float32s -> [Array_set_kind.No_float_array_opt Naked_float32s]
      | Naked_ints -> [Array_set_kind.No_float_array_opt Naked_ints]
      | Naked_int8s -> [Array_set_kind.No_float_array_opt Naked_int8s]
      | Naked_int16s -> [Array_set_kind.No_float_array_opt Naked_int16s]
      | Naked_int32s -> [Array_set_kind.No_float_array_opt Naked_int32s]
      | Naked_int64s -> [Array_set_kind.No_float_array_opt Naked_int64s]
      | Naked_nativeints -> [Array_set_kind.No_float_array_opt Naked_nativeints]
      | Naked_vec128s -> [Array_set_kind.No_float_array_opt Naked_vec128s]
      | Naked_vec256s -> [Array_set_kind.No_float_array_opt Naked_vec256s]
      | Naked_vec512s -> [Array_set_kind.No_float_array_opt Naked_vec512s]
      | Naked_masks -> [Array_set_kind.No_float_array_opt Naked_masks]
      | Unboxed_product kinds -> List.concat_map unarize_kind kinds
    in
    let unarized = List.concat_map unarize_kind array_set_kinds in
    let index : H.expr_primitive =
      let multiplier =
        List.length unarized
        |> Target_ocaml_int.of_int machine_width
        |> Simple.const_int
      in
      Binary (Int_arith (Tagged_immediate, Mul), index, Simple multiplier)
    in
    let indexes =
      (* Reminder: all of the unarized components are machine word width. *)
      compute_array_indexes ~machine_width ~index:(Prim index)
        ~num_elts:(List.length unarized)
    in
    if List.compare_lengths indexes new_values <> 0
    then
      Misc.fatal_errorf "Wrong arity for unboxed product array_set_unsafe:@ %a"
        Debuginfo.print_compact dbg;
    (* CR mshinwell: should these be set in reverse order, to match the
       evaluation order? *)
    [ H.Sequence
        (List.concat_map
           (fun (index, (array_set_kind, new_value)) ->
             array_set_unsafe ~machine_width dbg ~array ~index array_kind
               array_set_kind ~new_values:[new_value])
           (List.combine indexes (List.combine unarized new_values))) ]
  | No_float_array_opt
      (( Gc_ignorable_values | Values _ | Naked_floats | Naked_float32s
       | Naked_ints | Naked_int8s | Naked_int16s | Naked_int32s | Naked_int64s
       | Naked_nativeints | Naked_vec128s | Naked_vec256s | Naked_vec512s
       | Naked_masks ) as nfo) -> (
    match nfo with
    | Values init_or_assign -> normal_case (Values init_or_assign) new_values
    | Gc_ignorable_values -> normal_case Gc_ignorable_values new_values
    | Naked_floats -> normal_case Naked_floats new_values
    | Naked_float32s -> normal_case Naked_float32s new_values
    | Naked_ints -> normal_case Naked_ints new_values
    | Naked_int8s -> normal_case Naked_int8s new_values
    | Naked_int16s -> normal_case Naked_int16s new_values
    | Naked_int32s -> normal_case Naked_int32s new_values
    | Naked_int64s -> normal_case Naked_int64s new_values
    | Naked_nativeints -> normal_case Naked_nativeints new_values
    | Naked_vec128s -> normal_case Naked_vec128s new_values
    | Naked_vec256s -> normal_case Naked_vec256s new_values
    | Naked_vec512s -> normal_case Naked_vec512s new_values
    | Naked_masks -> normal_case Naked_masks new_values
    | Unboxed_product _ -> assert false)

let array_set_unsafe ~machine_width dbg ~array ~index array_kind array_set_kind
    ~new_values =
  array_set_unsafe ~machine_width dbg ~array ~index array_kind array_set_kind
    ~new_values
  |> H.maybe_create_unboxed_product

let[@inline always] match_on_array_ref_kind dbg ~array array_ref_kind f :
    H.expr_primitive =
  match convert_array_ref_kind dbg array_ref_kind with
  | Array_ref_kind array_ref_kind ->
    let array_kind = convert_array_ref_kind_to_array_kind array_ref_kind in
    f array_kind array_ref_kind
  | Float_array_opt_dynamic_ref mode ->
    (* CR keryan: we should push the ITE as low as possible to avoid duplicating
       too much *)
    If_then_else
      ( Unary (Is_flat_float_array, array),
        f P.Array_kind.Naked_floats
          (Array_ref_kind.Naked_floats_to_be_boxed mode),
        f P.Array_kind.Values
          (Array_ref_kind.No_float_array_opt Values : Array_ref_kind.t),
        (* There are never any unboxed products in this case, so we always have
           a singleton. *)
        [K.With_subkind.any_value] )

let[@inline always] match_on_array_set_kind dbg ~array array_set_kind f :
    H.expr_primitive =
  match convert_array_set_kind dbg array_set_kind with
  | Array_set_kind array_set_kind ->
    let array_kind = convert_array_set_kind_to_array_kind array_set_kind in
    f array_kind array_set_kind
  | Float_array_opt_dynamic_set mode ->
    (* CR keryan: we should push the ITE as low as possible to avoid duplicating
       too much *)
    If_then_else
      ( Unary (Is_flat_float_array, array),
        f P.Array_kind.Naked_floats Array_set_kind.Naked_floats_to_be_unboxed,
        f P.Array_kind.Values
          (Array_set_kind.No_float_array_opt (Values (Assignment mode))
            : Array_set_kind.t),
        (* There are never any unboxed products in this case, so we always have
           a singleton. *)
        [K.With_subkind.tagged_immediate] )

let const ~machine_width width i =
  Simple.const_int_of_kind ~machine_width (I.to_kind width) i

let check_zero_division ~machine_width width arg1 arg2
    (operator : P.binary_int_arith_op) dbg : H.expr_primitive =
  (* CR gbury: try and avoid the unboxing duplication of arg2. (the simplifier
     might cse the duplication away, but it won't be the case for classic
     mode). *)
  Checked
    { primitive = Binary (Int_arith (width, operator), arg1, arg2);
      validity_conditions =
        [ Binary
            ( Int_comp (width, Yielding_bool Neq),
              arg2,
              Simple (const ~machine_width width 0) ) ];
      failure = Division_by_zero;
      dbg
    }

let opaque ~machine_width layout arg ~middle_end_only : H.expr_primitive list =
  let kinds =
    Flambda_arity.unarize
      (Flambda_arity.from_lambda_list [layout] ~machine_width)
  in
  if List.compare_lengths kinds arg <> 0
  then
    Misc.fatal_error
      "Popaque/Pobj_magic layout does not have the same length as unarized \
       argument";
  List.map2
    (fun arg_component kind : H.expr_primitive ->
      let kind = K.With_subkind.kind kind in
      Unary (Opaque_identity { middle_end_only; kind }, arg_component))
    arg kinds

let rec static_cast0 ~(src : L.any_locality_mode Scalar.t)
    ~(dst : L.locality_mode Scalar.t) (arg : H.simple_or_prim)
    ~current_alloc_region ~current_region : H.simple_or_prim =
  match src, dst with
  | Value src, dst ->
    (* First, untag/unbox the value if necessary, then do the conversion. *)
    let arg : H.expr_primitive =
      match (src : L.any_locality_mode Scalar.Width.t) with
      | Integral (Taggable width) -> (
        (* CR-someday jvanburen: Untagging int8/16 is not the sleekest. we
           should be able to untag without a Num_conv primitive, maybe by making
           subkinds of Tagged_immediate *)
        let arg : H.expr_primitive = Unary (Untag_immediate, arg) in
        let src = I_or_f.Naked_immediate in
        match width with
        | Int8 -> Unary (Num_conv { src; dst = Naked_int8 }, Prim arg)
        | Int16 -> Unary (Num_conv { src; dst = Naked_int16 }, Prim arg)
        | Int -> arg)
      | Integral (Boxable (Int32 Any_locality_mode)) ->
        Unary (Unbox_number Naked_int32, arg)
      | Integral (Boxable (Int64 Any_locality_mode)) ->
        Unary (Unbox_number Naked_int64, arg)
      | Integral (Boxable (Nativeint Any_locality_mode)) ->
        Unary (Unbox_number Naked_nativeint, arg)
      | Floating (Float32 Any_locality_mode) ->
        Unary (Unbox_number Naked_float32, arg)
      | Floating (Float64 Any_locality_mode) ->
        Unary (Unbox_number Naked_float, arg)
    in
    static_cast (H.Prim arg) ~src:(Scalar.naked src) ~dst ~current_alloc_region
      ~current_region
  | src, Value dst -> (
    (* The inverse of the previous case: first do the conversion, then tag/box
       the result. *)
    let arg =
      let dst = Scalar.naked (Scalar.Width.ignore_locality dst) in
      static_cast arg ~src ~dst ~current_alloc_region ~current_region
    in
    let box_number width mode : H.simple_or_prim =
      let mode =
        Alloc_mode.For_allocations.from_lambda mode ~current_alloc_region
          ~current_region
      in
      Prim (Unary (Box_number (width, mode), arg))
    in
    match dst with
    | Integral (Taggable width) ->
      let arg : H.simple_or_prim =
        let dst = I_or_f.Naked_immediate in
        match width with
        | Int8 -> Prim (Unary (Num_conv { src = Naked_int8; dst }, arg))
        | Int16 -> Prim (Unary (Num_conv { src = Naked_int16; dst }, arg))
        | Int -> arg
      in
      Prim (Unary (Tag_immediate, arg))
    | Integral (Boxable (Int32 mode)) -> box_number Naked_int32 mode
    | Integral (Boxable (Int64 mode)) -> box_number Naked_int64 mode
    | Integral (Boxable (Nativeint mode)) -> box_number Naked_nativeint mode
    | Floating (Float32 mode) -> box_number Naked_float32 mode
    | Floating (Float64 mode) -> box_number Naked_float mode)
  | Naked src, Naked dst ->
    let standard_int_or_float_of_scalar_width :
        L.any_locality_mode Scalar.Width.t -> I_or_f.t = function
      | Integral (Taggable Int8) -> Naked_int8
      | Integral (Taggable Int16) -> Naked_int16
      | Integral (Taggable Int) -> Naked_immediate
      | Integral (Boxable (Int32 Any_locality_mode)) -> Naked_int32
      | Integral (Boxable (Int64 Any_locality_mode)) -> Naked_int64
      | Integral (Boxable (Nativeint Any_locality_mode)) -> Naked_nativeint
      | Floating (Float32 Any_locality_mode) -> Naked_float32
      | Floating (Float64 Any_locality_mode) -> Naked_float
    in
    let src = standard_int_or_float_of_scalar_width src in
    let dst = standard_int_or_float_of_scalar_width dst in
    Prim (Unary (Num_conv { src; dst }, arg))

and static_cast ~(src : L.any_locality_mode Scalar.t)
    ~(dst : L.locality_mode Scalar.t) (arg : H.simple_or_prim)
    ~current_alloc_region ~current_region =
  if Scalar.equal (fun _ _ -> true) src dst
  then arg
  else static_cast0 ~src ~dst arg ~current_alloc_region ~current_region

let to_expr : H.simple_or_prim -> H.expr_primitive = function
  | Prim prim -> prim
  | Simple simple -> Simple simple

let integral_width scalar =
  let of_width : _ Scalar.Integral.Width.t -> I.t = function
    | Taggable Int8 -> Naked_int8
    | Taggable Int16 -> Naked_int16
    | Taggable Int -> Naked_immediate
    | Boxable (Int32 _) -> Naked_int32
    | Boxable (Int64 _) -> Naked_int64
    | Boxable (Nativeint _) -> Naked_nativeint
  in
  match (scalar : _ Scalar.Integral.t) with
  | Value (Taggable Int) ->
    (* Although the compiler would still work without it, we special-case tagged
       integers since since flambda has operators that operate directly on
       them. *)
    I.Tagged_immediate
  | Value (Taggable (Int8 | Int16) as width) | Naked (Taggable _ as width) ->
    of_width width
  | Value (Boxable _ as width) | Naked (Boxable _ as width) -> of_width width

let floating_width : _ Scalar.Floating.t -> P.float_bitwidth = function
  | Value (Float64 _) | Naked (Float64 Any_locality_mode) -> Float64
  | Value (Float32 _) | Naked (Float32 Any_locality_mode) -> Float32

let integral_scalar : I.t -> _ Scalar.t = function
  | Tagged_immediate -> Value (Integral (Taggable Int))
  | Naked_immediate -> Naked (Integral (Taggable Int))
  | Naked_int8 -> Naked (Integral (Taggable Int8))
  | Naked_int16 -> Naked (Integral (Taggable Int16))
  | Naked_int32 -> Naked (Integral (Boxable (Int32 Any_locality_mode)))
  | Naked_int64 -> Naked (Integral (Boxable (Int64 Any_locality_mode)))
  | Naked_nativeint -> Naked (Integral (Boxable (Nativeint Any_locality_mode)))

let floating_scalar : P.float_bitwidth -> _ Scalar.t = function
  | Float64 -> Naked (Floating (Float64 Any_locality_mode))
  | Float32 -> Naked (Floating (Float32 Any_locality_mode))

(* Compilation of block indices *)

module MPB = Mixed_product_bytes
module BC = Mixed_product_bytes.Byte_count

let extract_block_index_offset ~machine_width idx =
  (* Extract the lower MPB.block_index_offset_bits by shifting left to clear the
     gap bits, then logical right shifting back to zero-extend. This is
     equivalent to masking with ((1 << offset_bits) - 1) but avoids creating a
     large constant. *)
  let gap_bits = 64 - MPB.block_index_offset_bits in
  let shift_amount = H.simple_untagged_int ~machine_width gap_bits in
  let shifted_left =
    H.Binary (Int_shift (Naked_int64, Lsl), idx, shift_amount)
  in
  H.Binary (Int_shift (Naked_int64, Lsr), H.Prim shifted_left, shift_amount)

(* Given an index that points to data of some layout, produce the list of
   offsets needed to access each element *)
let block_index_access_offsets_and_kinds ~machine_width layout idx =
  assert (Target_system.is_64_bit ());
  let mbe = L.mixed_block_element_of_layout layout in
  let cts = MPB.count mbe in
  let kinds =
    Flambda_arity.unarize
      (Flambda_arity.from_lambda_list [layout] ~machine_width)
  in
  if MPB.has_value_and_flat cts
  then
    let offset = extract_block_index_offset ~machine_width idx in
    let gap =
      let shift =
        H.simple_untagged_int ~machine_width MPB.block_index_offset_bits
      in
      H.Binary (Int_shift (Naked_int64, Lsr), idx, shift)
    in
    let f (to_left : MPB.t) (mbe : unit L.mixed_block_element) =
      let add x y = H.Binary (Int_arith (Naked_int64, Add), Prim x, y) in
      let offset_from_offset : H.simple_or_prim =
        match mbe with
        | Void | Product _ ->
          (* Products not produced by [L.mixed_block_element_leaves] *)
          Misc.fatal_errorf "Unexpected void/product in block index access: %a"
            Printlambda.layout layout
        (* Values are (values to left) beyond the offset *)
        | Value _ ->
          H.simple_i64 (Int64.of_int (BC.on_64_bit_arch to_left.value))
        (* Flats are gap + (all values) + (flats to left) beyond the offset *)
        | Float_boxed _ | Float64 | Float32 | Bits8 | Bits16 | Bits32 | Bits64
        | Word | Vec128 | Vec256 | Vec512 | Mask | Untagged_immediate ->
          Prim
            (add gap
               (H.simple_i64
                  (Int64.of_int
                     (BC.on_64_bit_arch cts.value
                     + BC.on_64_bit_arch to_left.flat))))
        | Splice_variable ident ->
          Lambda.fatal_error_unevaluated_splice_var ident
      in
      let prim = add offset offset_from_offset in
      MPB.add to_left (MPB.count mbe), prim
    in
    let offsets =
      snd (List.fold_left_map f MPB.zero (L.mixed_block_element_leaves mbe))
    in
    offsets, kinds
  else
    let f (to_left : MPB.t) (mbe : unit L.mixed_block_element) =
      let summand =
        H.simple_i64
          (Int64.of_int
             (BC.on_64_bit_arch to_left.value + BC.on_64_bit_arch to_left.flat))
      in
      let prim = H.Binary (Int_arith (Naked_int64, Add), idx, summand) in
      MPB.add to_left (MPB.count mbe), prim
    in
    let offsets =
      snd (List.fold_left_map f MPB.zero (L.mixed_block_element_leaves mbe))
    in
    offsets, kinds

let check_single_element offsets kinds =
  let offset, full_kind =
    match offsets, kinds with
    | [offset], [kind] -> offset, kind
    | _ ->
      Misc.fatal_error
        "check_single_element: expected single element for atomic op"
  in
  if not (K.is_value (K.With_subkind.kind full_kind))
  then Misc.fatal_error "check_single_element: expected value for atomic op";
  offset, full_kind

let idx_atomic_offset_and_field_kind ~machine_width primitive dbg layout ~idx =
  needs_64_bit_target primitive dbg;
  let offsets, kinds =
    block_index_access_offsets_and_kinds ~machine_width layout idx
  in
  let offset, full_kind = check_single_element offsets kinds in
  let field_kind = P.Block_access_field_kind.from_kind full_kind in
  H.Prim offset, field_kind

let null_base : H.simple_or_prim =
  H.Simple (Simple.const Reg_width_const.const_null)

let convert_pget_indirect ~machine_width ~dbg primitive layout
    (mut : Asttypes.mutable_flag) ~ptr ~idx : H.expr_primitive list =
  needs_64_bit_target primitive dbg;
  let offsets, kinds =
    block_index_access_offsets_and_kinds ~machine_width layout idx
  in
  let reads =
    List.map2
      (fun kind offset -> H.Binary (Read_offset (kind, mut), ptr, Prim offset))
      kinds offsets
  in
  [H.maybe_create_unboxed_product reads]

let convert_pset_indirect ~machine_width ~dbg primitive write_offset_kind layout
    mode ~ptr ~idx ~new_values : H.expr_primitive list =
  needs_64_bit_target primitive dbg;
  let mode = Alloc_mode.For_assignments.from_lambda mode in
  let offsets, kinds =
    block_index_access_offsets_and_kinds ~machine_width layout idx
  in
  let writes =
    Misc.Stdlib.List.map3
      (fun kind offset new_value ->
        H.Ternary
          ( Write_offset (write_offset_kind, kind, mode),
            ptr,
            Prim offset,
            new_value ))
      kinds offsets new_values
  in
  [H.Sequence writes]

let string_or_bytes_checks (size : Flambda_primitive.string_accessor_width)
    unsafe =
  if unsafe
  then None
  else
    Some
      ( ~len:(Flambda_primitive.byte_width_of_string_accessor_width size),
        ~align:0 )

let mixed_field_index_and_kind ~machine_width ~prim_name index shape =
  let shape =
    Mixed_block_shape.of_mixed_block_elements shape
      ~print_locality:(fun ppf () -> Format.fprintf ppf "()")
  in
  let field_index = Mixed_block_shape.lookup_singleton_field shape index in
  let field_kind =
    match (Mixed_block_shape.flattened_reordered_shape shape).(field_index) with
    | Value vk -> H.block_access_field_kind_of_value_kind vk
    | Float_boxed _ | Float64 | Float32 | Bits8 | Bits16 | Bits32 | Bits64
    | Vec128 | Vec256 | Vec512 | Mask | Word | Untagged_immediate ->
      Misc.fatal_errorf "%s: expected mixed block element to be a value"
        prim_name
  in
  let imm = Target_ocaml_int.of_int machine_width field_index in
  check_non_negative_imm imm prim_name;
  imm, field_kind

(* CR box: the current state of the world is a little sad. We either box small
   numbers as tagged immediates and break representation invariants for
   singleton unboxed records, or box them as tag-0 blocks and break numeric
   layout invariants / optimizations. We uniformly pick the latter, in the
   absence of addressability to tell us which decision to make.

   Once we can box things as tagged immediates, the return type of this function
   must change. *)
let block_shape_for_boxing ~prim_name (layout : L.layout) : L.mixed_block_shape
    =
  match layout with
  | Pvoid -> [||]
  | Punboxed_product layouts ->
    Array.of_list (List.map L.mixed_block_element_of_layout layouts)
  (* We can't use [Box_number], since it is immutable and can be optimized as
     such, but [Punboxed_vector] here really could correspond to a singleton
     unboxed record whose boxed version is mutable. This can unsoundly expose
     the immutable optimizations. *)
  | Pvalue _ | Punboxed_float _ | Punboxed_or_untagged_integer _
  | Punboxed_vector _ | Punboxed_mask ->
    [| L.mixed_block_element_of_layout layout |]
  | Ptop ->
    Misc.fatal_errorf "block_shape_for_boxing: %s: Ptop layout" prim_name
  | Pbottom ->
    Misc.fatal_errorf "block_shape_for_boxing: %s: Pbottom layout" prim_name
  | Psplicevar ident -> Lambda.fatal_error_unevaluated_splice_var ident

let convert_block_creation ~machine_width ~prim_name tag (shape : L.block_shape)
    mutability mode (args : H.simple_or_prim list) : H.expr_primitive list =
  match L.mixed_block_of_block_shape shape with
  | None ->
    let shape =
      convert_block_shape ~machine_width shape ~num_fields:(List.length args)
    in
    [Variadic (Make_block (Values (tag, shape), mutability, mode), args)]
  | Some shape ->
    (* Mixed block *)
    let shape =
      Mixed_block_shape.of_mixed_block_elements
        ~print_locality:(fun ppf () -> Format.fprintf ppf "()")
        shape
    in
    let flattened_reordered_shape =
      Mixed_block_shape.flattened_reordered_shape shape
    in
    if List.length args <> Array.length flattened_reordered_shape
    then
      Misc.fatal_errorf
        "%s (mixed): number of arguments (%d) is not consistent with shape \
         length (%d)"
        prim_name (List.length args)
        (Array.length flattened_reordered_shape);
    let args =
      let new_indexes_to_old_indexes =
        Mixed_block_shape.new_indexes_to_old_indexes shape
      in
      let args = Array.of_list args in
      Array.init (Array.length args) (fun new_index ->
          args.(new_indexes_to_old_indexes.(new_index)))
      |> Array.to_list
    in
    let args =
      List.mapi
        (fun new_index arg ->
          match flattened_reordered_shape.(new_index) with
          | Value _ | Float64 | Float32 | Bits8 | Bits16 | Bits32 | Bits64
          | Vec128 | Vec256 | Vec512 | Mask | Word | Untagged_immediate ->
            arg
          | Float_boxed _ -> unbox_float arg)
        args
    in
    let kind_shape =
      match K.Scannable_block_shape.from_mixed_block_shape shape with
      | Mixed_record kind_shape -> kind_shape
      | Value_only ->
        Misc.fatal_errorf
          "%s: mixed_block_of_block_shape returned Some but \
           from_mixed_block_shape returned Value_only"
          prim_name
    in
    [Variadic (Make_block (Mixed (tag, kind_shape), mutability, mode), args)]

let convert_block_unboxing ~machine_width tag (shape : L.mixed_block_shape) mut
    (arg : H.simple_or_prim) : H.expr_primitive list =
  let num_elements = Array.length shape in
  let shape =
    Mixed_block_shape.of_mixed_block_elements
      ~print_locality:(fun ppf () -> Format.fprintf ppf "()")
      shape
  in
  let flattened_reordered_shape =
    Mixed_block_shape.flattened_reordered_shape shape
  in
  let kind_shape = K.Scannable_block_shape.from_mixed_block_shape shape in
  let tag = Or_unknown.Known tag in
  let size =
    Or_unknown.Known
      (Target_ocaml_int.of_int machine_width
         (Array.length flattened_reordered_shape))
  in
  let all_indices =
    List.init num_elements (fun i ->
        Mixed_block_shape.lookup_path_producing_new_indexes shape [i])
    |> List.concat
  in
  List.map
    (fun index : H.expr_primitive ->
      let field = Target_ocaml_int.of_int machine_width index in
      let kind =
        H.block_access_kind_of_mixed_field_element ~kind_shape ~tag ~size
          flattened_reordered_shape.(index)
      in
      Unary (Block_load { kind; mut; field }, arg))
    all_indices

(* Primitive conversion *)
let convert_lprim ~(machine_width : Target_system.Machine_width.t) ~big_endian
    (prim : L.primitive) (args : Simple.t list list) (dbg : Debuginfo.t)
    ~current_alloc_region ~current_region ~current_ghost_region :
    H.expr_primitive list =
  let orig_args = args in
  let args =
    List.map (List.map (fun arg : H.simple_or_prim -> Simple arg)) args
  in
  let size_int = Target_system.Machine_width.size_in_bytes machine_width in
  match prim, args with
  | Pphys_equal eq, [[arg1]; [arg2]] ->
    let eq : P.equality_comparison = match eq with Eq -> Eq | Noteq -> Neq in
    [tag_int (Binary (Phys_equal eq, arg1, arg2))]
  | Pmakeblock (tag, mutability, shape, mode), _ ->
    let args = List.flatten args in
    let mode =
      Alloc_mode.For_allocations.from_lambda mode ~current_alloc_region
        ~current_region
    in
    let tag = Tag.Scannable.create_exn tag in
    (* Mutable zero-size blocks cannot be heap-allocated, so we treat them as
       immutable. This is fine because their mutability is meaningless after
       typechecking. *)
    let mutability =
      if List.is_empty args
      then Mutability.Immutable
      else Mutability.from_lambda mutability
    in
    convert_block_creation ~machine_width ~prim_name:"Pmakeblock" tag shape
      mutability mode args
  | Pmakelazyblock lazy_tag, [[arg]] ->
    [Unary (Make_lazy { lazy_tag; alloc_region = current_alloc_region }, arg)]
  | Pmake_unboxed_product layouts, _ ->
    (* CR mshinwell: this should check the unarized lengths of [layouts] and
       [args] (like [Parray_element_size_in_bytes] below) *)
    if List.compare_lengths layouts args <> 0
    then
      Misc.fatal_errorf "Pmake_unboxed_product: expected %d arguments, got %d"
        (List.length layouts) (List.length args);
    List.map (fun arg : H.expr_primitive -> Simple arg) (List.flatten orig_args)
  | Punboxed_product_field (n, layouts), [_] ->
    let layouts_array = Array.of_list layouts in
    if n < 0 || n >= Array.length layouts_array
    then Misc.fatal_errorf "Invalid field index %d for Punboxed_product_field" n;
    let field_arity_component =
      (* N.B. The arity of the field being projected may in itself be an unboxed
         product. *)
      layouts_array.(n)
      |> Flambda_arity.Component_for_creation.from_lambda ~machine_width
    in
    let field_arity = Flambda_arity.create [field_arity_component] in
    let num_fields_prior_to_projected_fields =
      Misc.Stdlib.List.split_at n layouts
      |> fst
      |> List.map
           (Flambda_arity.Component_for_creation.from_lambda ~machine_width)
      |> Flambda_arity.create |> Flambda_arity.cardinal_unarized
    in
    let num_projected_fields = Flambda_arity.cardinal_unarized field_arity in
    let projected_args =
      List.hd orig_args |> Array.of_list
      |> (fun a ->
      Array.sub a num_fields_prior_to_projected_fields num_projected_fields)
      |> Array.to_list
    in
    List.map (fun arg : H.expr_primitive -> Simple arg) projected_args
  | Parray_element_size_in_bytes array_kind, [_witness] ->
    (* Also see comment in [L.array_element_size_in_bytes] about target word
       size *)
    needs_64_bit_target prim dbg;
    (* This is implemented as a unary primitive, but from our point of view it's
       actually nullary. *)
    let num_bytes = L.array_element_size_in_bytes array_kind in
    [Simple (Simple.const_int (Target_ocaml_int.of_int machine_width num_bytes))]
  | Pmake_idx_field pos, [] ->
    needs_64_bit_target prim dbg;
    let idx_raw_value = Int64.mul (Int64.of_int pos) 8L in
    [H.simple_i64_expr idx_raw_value]
  | Pmake_idx_mixed_field (shape, pos, path), [] ->
    needs_64_bit_target prim dbg;
    let module W = Mixed_product_bytes.Wrt_path in
    let { W.offset_bytes; gap_bytes } =
      match W.offset_and_gap (W.count_shape shape pos path) with
      | Some { offset_bytes; gap_bytes } -> { W.offset_bytes; gap_bytes }
      | None ->
        Misc.fatal_errorf "Illegal gap:@ %a@ %a" Printlambda.primitive prim
          Debuginfo.print_compact dbg
    in
    let idx_raw_value =
      Int64.add
        (Int64.shift_left
           (Int64.of_int (BC.on_64_bit_arch gap_bytes))
           MPB.block_index_offset_bits)
        (Int64.of_int (BC.on_64_bit_arch offset_bytes))
    in
    [H.simple_i64_expr idx_raw_value]
  | Pmake_idx_array (ak, ik, mbe, path), [[index]] ->
    needs_64_bit_target prim dbg;
    let module W = Mixed_product_bytes.Wrt_path in
    let index_in_bytes =
      H.Prim
        (Binary
           ( Int_arith (Naked_int64, Mul),
             convert_index_to_naked_int64 ~index_kind:ik ~index,
             H.simple_i64 (Int64.of_int (L.array_element_size_in_bytes ak)) ))
    in
    let offset_after_index =
      match W.offset_and_gap (W.count mbe path) with
      | Some { offset_bytes; gap_bytes } ->
        if Mixed_product_bytes.Byte_count.is_zero gap_bytes
        then offset_bytes
        else
          Misc.fatal_errorf
            "Non-zero gap should be prevented by [will_be_reordered] check in \
             translcore:@ %a@ %a"
            Printlambda.primitive prim Debuginfo.print_compact dbg
      | None ->
        Misc.fatal_errorf "Illegal gap:@ %a@ %a" Printlambda.primitive prim
          Debuginfo.print_compact dbg
    in
    [ Binary
        ( Int_arith (Naked_int64, Add),
          index_in_bytes,
          H.simple_i64 (Int64.of_int (BC.on_64_bit_arch offset_after_index)) )
    ]
  | Pidx_deepen (mbe, field_path), [[idx]] -> (
    needs_64_bit_target prim dbg;
    let module W = Mixed_product_bytes.Wrt_path in
    (* See [jane/doc/extensions/_03-unboxed-types/03-block-indices.md]. *)
    let cts = W.count mbe field_path in
    let open struct
      type deepening_type =
        | Mixed_product_to_mixed_product
        | Mixed_product_to_all_values
        | Mixed_product_to_all_flats
        | Mixed_product_to_empty
        | All_values_or_flats
    end in
    let deepening_type =
      let outer_has_value_and_flat =
        W.all cts |> Mixed_product_bytes.has_value_and_flat
      in
      if outer_has_value_and_flat
      then
        match
          Mixed_product_bytes.Byte_count.(
            is_zero cts.here.value, is_zero cts.here.flat)
        with
        | false, false -> Mixed_product_to_mixed_product
        | false, true -> Mixed_product_to_all_values
        | true, false -> Mixed_product_to_all_flats
        | true, true -> Mixed_product_to_empty
      else All_values_or_flats
    in
    match deepening_type with
    | All_values_or_flats ->
      (* The initial index isn't mixed, so all 64 of its bits are an offset *)
      (* increase this offset by left value + left flats *)
      let to_add =
        Int64.of_int
          (BC.on_64_bit_arch cts.left.value + BC.on_64_bit_arch cts.left.flat)
      in
      [Binary (Int_arith (Naked_int64, Add), idx, H.simple_i64 to_add)]
    | Mixed_product_to_mixed_product ->
      (* E.g. move index to a #(i64#, #(string, i32#), string) to the inner
         product *)
      (* offset += left value; gap += right value + left flat *)
      let to_add =
        Int64.add
          (Int64.shift_left
             (Int64.of_int
                (BC.on_64_bit_arch cts.right.value
                + BC.on_64_bit_arch cts.left.flat))
             MPB.block_index_offset_bits)
          (Int64.of_int (BC.on_64_bit_arch cts.left.value))
      in
      [Binary (Int_arith (Naked_int64, Add), idx, H.simple_i64 to_add)]
    | Mixed_product_to_all_values ->
      (* gap = 0; offset += left value *)
      let gap_removed = extract_block_index_offset ~machine_width idx in
      [ Binary
          ( Int_arith (Naked_int64, Add),
            H.Prim gap_removed,
            H.simple_i64 (Int64.of_int (BC.on_64_bit_arch cts.left.value)) ) ]
    | Mixed_product_to_all_flats ->
      (* offset += gap + left value + right value + left flat; gap = 0 *)
      let offset = extract_block_index_offset ~machine_width idx in
      let shifter =
        H.simple_untagged_int MPB.block_index_offset_bits ~machine_width
      in
      let gap = H.Binary (Int_shift (Naked_int64, Lsr), idx, shifter) in
      let to_add =
        Int64.of_int
          (BC.on_64_bit_arch cts.left.value
          + BC.on_64_bit_arch cts.right.value
          + BC.on_64_bit_arch cts.left.flat)
      in
      [ Binary
          ( Int_arith (Naked_int64, Add),
            H.Prim
              (Binary (Int_arith (Naked_int64, Add), H.Prim offset, H.Prim gap)),
            H.simple_i64 to_add ) ]
    | Mixed_product_to_empty ->
      (* Accesses to an index to a product of voids will not actually access *)
      [H.simple_i64_expr 0L])
  | Pmakefloatblock (mutability, mode), _ ->
    let args = List.flatten args in
    let mode =
      Alloc_mode.For_allocations.from_lambda mode ~current_alloc_region
        ~current_region
    in
    let mutability = Mutability.from_lambda mutability in
    [ Variadic
        (Make_block (Naked_floats, mutability, mode), List.map unbox_float args)
    ]
  | Pmakeufloatblock (mutability, mode), _ ->
    let args = List.flatten args in
    let mode =
      Alloc_mode.For_allocations.from_lambda mode ~current_alloc_region
        ~current_region
    in
    let mutability = Mutability.from_lambda mutability in
    [Variadic (Make_block (Naked_floats, mutability, mode), args)]
  | Pmakearray (lambda_array_kind, mutability, mode), _ -> (
    let args = List.flatten args in
    let mode =
      Alloc_mode.For_allocations.from_lambda mode ~current_alloc_region
        ~current_region
    in
    let array_kind = convert_array_kind dbg lambda_array_kind in
    let mutability = Mutability.from_lambda mutability in
    match array_kind with
    | Array_kind array_kind ->
      let args =
        match lambda_array_kind with
        | Pgenarray | Paddrarray | Pgcignorableaddrarray | Pintarray
        | Punboxedfloatarray (Unboxed_float64 | Unboxed_float32)
        | Punboxedoruntaggedintarray
            ( Untagged_int | Untagged_int8 | Untagged_int16 | Unboxed_int32
            | Unboxed_int64 | Unboxed_nativeint )
        | Punboxedvectorarray (Unboxed_vec128 | Unboxed_vec256 | Unboxed_vec512)
        | Punboxedmaskarray | Pgcscannableproductarray _
        | Pgcignorableproductarray _ ->
          args
        | Pfloatarray -> List.map unbox_float args
        | Punspecializedarray ->
          Misc.fatal_error
            "Lambda_to_flambda_primitives: Pmakearray Punspecializedarray"
      in
      [Variadic (Make_array (array_kind, mutability, mode), args)]
    | Float_array_opt_dynamic -> (
      (* If this is an empty array we can just give it array kind [Values].
         (Even empty flat float arrays have tag zero.) *)
      match args with
      | [] ->
        [ Variadic
            ( Make_array
                ( Values,
                  Immutable,
                  Alloc_mode.For_allocations.heap
                    ~alloc_region:current_alloc_region ),
              [] ) ]
      | elt :: _ ->
        (* Test the first element to see if it's a boxed float: if it is, this
           array must be created as a flat float array. *)
        [ If_then_else
            ( Unary (Is_boxed_float, elt),
              Variadic
                ( Make_array (Naked_floats, mutability, mode),
                  List.map unbox_float args ),
              Variadic (Make_array (Values, mutability, mode), args),
              [K.With_subkind.any_value] ) ]))
  | Pmakearray_dynamic _, _
  | Parrayblit _, _
  | Pjoin_vec256, _
  | Psplit_vec256, _ ->
    Misc.fatal_error
      "Lambda_to_flambda_primitives.convert_lprim: Pmakearray_dynamic, \
       Parrayblit, Pjoin_vec256, or Psplit_vec256 should have been expanded in \
       [Lambda_to_lambda_transforms]"
  | Popaque layout, [arg] ->
    opaque ~machine_width layout arg ~middle_end_only:false
  | Pobj_magic layout, [arg] ->
    opaque ~machine_width layout arg ~middle_end_only:true
  | Pduprecord (repr, num_fields), [[arg]] ->
    let kind : P.Duplicate_block_kind.t =
      match repr with
      | Record_boxed ->
        Values
          { tag = Tag.Scannable.zero;
            length = Target_ocaml_int.of_int machine_width num_fields
          }
      | Record_float | Record_ufloat ->
        Naked_floats
          { length = Target_ocaml_int.of_int machine_width num_fields }
      | Record_inlined
          (Ordinary { runtime_tag; _ }, Constructor_mixed shape, Variant_boxed)
        when Mixed_product_bytes.shape_is_all_value shape ->
        let length = MPB.count (Product shape) |> MPB.value_prefix_len in
        Values
          { tag = Tag.Scannable.create_exn runtime_tag;
            length = Target_ocaml_int.of_int machine_width length
          }
      | Record_mixed shape when Mixed_product_bytes.shape_is_all_value shape ->
        let length = MPB.count (Product shape) |> MPB.value_prefix_len in
        Values
          { tag = Tag.Scannable.zero;
            length = Target_ocaml_int.of_int machine_width length
          }
      | Record_inlined (_, Constructor_mixed _, _) | Record_mixed _ -> Mixed
      | Record_inlined
          (Ordinary { runtime_tag; _ }, Constructor_uniform_value, Variant_boxed)
        ->
        Values
          { tag = Tag.Scannable.create_exn runtime_tag;
            length = Target_ocaml_int.of_int machine_width num_fields
          }
      | Record_inlined (Extension _, shape, Variant_extensible) -> (
        match shape with
        | Constructor_uniform_value ->
          Values
            { tag = Tag.Scannable.zero;
              (* The "+1" is because there is an extra field containing the
                 hashed constructor. *)
              length = Target_ocaml_int.of_int machine_width (num_fields + 1)
            }
        | Constructor_mixed _ ->
          (* CR layouts v5.9: support this *)
          Misc.fatal_error "Mixed blocks extensible variants are not supported"
        | Constructor_immediate_all_void ->
          Misc.fatal_error "convert_lprim: Pduprecord: immediate representation"
        )
      | Record_inlined (Extension _, _, _)
      | Record_inlined
          ( Ordinary _,
            _,
            (Variant_unboxed | Variant_extensible | Variant_with_null) )
      | Record_unboxed
      | Record_inlined (Null, _, _) ->
        Misc.fatal_errorf "Cannot handle record kind for Pduprecord: %a"
          Printlambda.primitive prim
      | Record_inlined (_, Constructor_immediate_all_void, _) ->
        Misc.fatal_error "convert_lprim: Pduprecord: immediate representation"
    in
    [Unary (Duplicate_block { kind; alloc_region = current_alloc_region }, arg)]
  | Pnot, [[arg]] -> [Unary (Boolean_not Tagged_bool, arg)]
  | Pscalar (Unary unary), [[arg]] -> (
    match unary with
    | Static_cast { src; dst } ->
      [to_expr (static_cast arg ~src ~dst ~current_alloc_region ~current_region)]
    | Integral (outer, op) ->
      let width = integral_width (Scalar.Integral.ignore_locality outer) in
      let outer = Scalar.integral outer in
      let arg =
        static_cast arg ~current_alloc_region ~current_region
          ~src:(Scalar.ignore_locality outer)
          ~dst:(integral_scalar width)
      in
      let maybe_wrap =
        static_cast ~src:(integral_scalar width) ~dst:outer
          ~current_alloc_region ~current_region
      in
      let result : H.expr_primitive =
        match op with
        | Bswap -> Unary (Int_arith (width, Swap_byte_endianness), arg)
        | Neg ->
          Binary
            (Int_arith (width, Sub), Simple (const ~machine_width width 0), arg)
        | Succ ->
          Binary
            (Int_arith (width, Add), arg, Simple (const ~machine_width width 1))
        | Pred ->
          Binary
            (Int_arith (width, Sub), arg, Simple (const ~machine_width width 1))
        | Not -> Unary (Int_arith (width, Not), arg)
      in
      [to_expr (maybe_wrap (Prim result))]
    | Floating (outer, op) ->
      let width = floating_width outer in
      let outer = Scalar.floating outer in
      let arg =
        static_cast arg
          ~src:(Scalar.ignore_locality outer)
          ~dst:(floating_scalar width) ~current_alloc_region ~current_region
      in
      let maybe_wrap =
        static_cast ~src:(floating_scalar width) ~dst:outer
          ~current_alloc_region ~current_region
      in
      let result : H.expr_primitive =
        match op with
        | Neg -> Unary (Float_arith (width, Neg), arg)
        | Abs -> Unary (Float_arith (width, Abs), arg)
      in
      [to_expr (maybe_wrap (Prim result))])
  | Pscalar (Binary binary), [[arg1]; [arg2]] -> (
    match binary with
    | Integral (outer, op) ->
      let width = integral_width (Scalar.Integral.ignore_locality outer) in
      let outer = Scalar.integral outer in
      let maybe_unwrap arg =
        static_cast arg ~current_alloc_region ~current_region
          ~src:(Scalar.ignore_locality outer)
          ~dst:(integral_scalar width)
      in
      let arg1 = maybe_unwrap arg1 in
      let arg2 = maybe_unwrap arg2 in
      let maybe_wrap =
        static_cast ~src:(integral_scalar width) ~dst:outer
          ~current_alloc_region ~current_region
      in
      let result : H.expr_primitive =
        match op with
        | Add -> Binary (Int_arith (width, Add), arg1, arg2)
        | Sub -> Binary (Int_arith (width, Sub), arg1, arg2)
        | Mul -> Binary (Int_arith (width, Mul), arg1, arg2)
        | And -> Binary (Int_arith (width, And), arg1, arg2)
        | Or -> Binary (Int_arith (width, Or), arg1, arg2)
        | Xor -> Binary (Int_arith (width, Xor), arg1, arg2)
        | Div (Unsafe, signedness) ->
          Binary (Int_arith (width, Div signedness), arg1, arg2)
        | Mod (Unsafe, signedness) ->
          Binary (Int_arith (width, Mod signedness), arg1, arg2)
        | Div (Safe, signedness) ->
          check_zero_division ~machine_width width arg1 arg2 (Div signedness)
            dbg
        | Mod (Safe, signedness) ->
          check_zero_division ~machine_width width arg1 arg2 (Mod signedness)
            dbg
      in
      [to_expr (maybe_wrap (Prim result))]
    | Shift (outer, op, rhs) ->
      let width = integral_width (Scalar.Integral.ignore_locality outer) in
      let outer = Scalar.integral outer in
      let arg1 =
        static_cast arg1
          ~src:(Scalar.ignore_locality outer)
          ~dst:(integral_scalar width) ~current_alloc_region ~current_region
      in
      let arg2 =
        let int_scalar : _ Scalar.Integral.t = Value (Taggable Int) in
        let naked_int_scalar : _ Scalar.Integral.t = Naked (Taggable Int) in
        let src = match rhs with Int -> Scalar.integral int_scalar in
        static_cast arg2 ~src
          ~dst:(Scalar.integral naked_int_scalar)
          ~current_alloc_region ~current_region
      in
      let maybe_wrap =
        static_cast ~src:(integral_scalar width) ~dst:outer
          ~current_alloc_region ~current_region
      in
      let result : H.expr_primitive =
        match op with
        | Lsl -> Binary (Int_shift (width, Lsl), arg1, arg2)
        | Lsr -> Binary (Int_shift (width, Lsr), arg1, arg2)
        | Asr -> Binary (Int_shift (width, Asr), arg1, arg2)
      in
      [to_expr (maybe_wrap (Prim result))]
    | Floating (outer, op) ->
      let width = floating_width outer in
      let outer = Scalar.floating outer in
      let maybe_unwrap =
        static_cast ~current_alloc_region ~current_region
          ~src:(Scalar.ignore_locality outer)
          ~dst:(floating_scalar width)
      in
      let maybe_wrap =
        static_cast ~src:(floating_scalar width) ~dst:outer
          ~current_alloc_region ~current_region
      in
      let arg1 = maybe_unwrap arg1 in
      let arg2 = maybe_unwrap arg2 in
      let result : H.expr_primitive =
        match op with
        | Add -> Binary (Float_arith (width, Add), arg1, arg2)
        | Sub -> Binary (Float_arith (width, Sub), arg1, arg2)
        | Mul -> Binary (Float_arith (width, Mul), arg1, arg2)
        | Div -> Binary (Float_arith (width, Div), arg1, arg2)
      in
      [to_expr (maybe_wrap (Prim result))]
    | Icmp (size, cmp) ->
      let width = integral_width size in
      let maybe_unwrap arg =
        static_cast arg ~current_alloc_region ~current_region
          ~src:(Scalar.integral size) ~dst:(integral_scalar width)
      in
      let arg1 = maybe_unwrap arg1 in
      let arg2 = maybe_unwrap arg2 in
      let prim : P.binary_primitive =
        Int_comp (width, Yielding_bool (convert_integer_comparison cmp))
      in
      [tag_int (Binary (prim, arg1, arg2))]
    | Fcmp (size, cmp) ->
      let width = floating_width size in
      let maybe_unwrap arg =
        static_cast arg ~current_alloc_region ~current_region
          ~src:(Scalar.floating size) ~dst:(floating_scalar width)
      in
      let arg1 = maybe_unwrap arg1 in
      let arg2 = maybe_unwrap arg2 in
      let prim : P.binary_primitive =
        Float_comp (width, Yielding_bool (convert_float_comparison cmp))
      in
      [tag_int (Binary (prim, arg1, arg2))]
    | Three_way_compare_int (signedness, size) ->
      let signedness : P.signed_or_unsigned =
        match signedness with Signed -> Signed | Unsigned -> Unsigned
      in
      let width = integral_width size in
      let maybe_unwrap arg =
        static_cast arg ~current_alloc_region ~current_region
          ~src:(Scalar.integral size) ~dst:(integral_scalar width)
      in
      let arg1 = maybe_unwrap arg1 in
      let arg2 = maybe_unwrap arg2 in
      [ tag_int
          (Binary
             ( Int_comp (width, Yielding_int_like_compare_functions signedness),
               arg1,
               arg2 )) ]
    | Three_way_compare_float size ->
      let width = floating_width size in
      let maybe_unwrap arg =
        static_cast arg ~current_alloc_region ~current_region
          ~src:(Scalar.floating size) ~dst:(floating_scalar width)
      in
      let arg1 = maybe_unwrap arg1 in
      let arg2 = maybe_unwrap arg2 in
      [ tag_int
          (Binary
             ( Float_comp (width, Yielding_int_like_compare_functions ()),
               arg1,
               arg2 )) ])
  | Punbox_vector Boxed_vec128, [[arg]] ->
    [Unary (Unbox_number Naked_vec128, arg)]
  | Punbox_vector Boxed_vec256, [[arg]] ->
    [Unary (Unbox_number Naked_vec256, arg)]
  | Punbox_vector Boxed_vec512, [[arg]] ->
    [Unary (Unbox_number Naked_vec512, arg)]
  | Pbox_vector (Boxed_vec128, mode), [[arg]] ->
    [ Unary
        ( Box_number
            ( Naked_vec128,
              Alloc_mode.For_allocations.from_lambda mode ~current_alloc_region
                ~current_region ),
          arg ) ]
  | Pbox_vector (Boxed_vec256, mode), [[arg]] ->
    [ Unary
        ( Box_number
            ( Naked_vec256,
              Alloc_mode.For_allocations.from_lambda mode ~current_alloc_region
                ~current_region ),
          arg ) ]
  | Pbox_vector (Boxed_vec512, mode), [[arg]] ->
    [ Unary
        ( Box_number
            ( Naked_vec512,
              Alloc_mode.For_allocations.from_lambda mode ~current_alloc_region
                ~current_region ),
          arg ) ]
  | Punbox_mask, [[arg]] -> [Unary (Unbox_number Naked_mask, arg)]
  | Pbox_mask mode, [[arg]] ->
    [ Unary
        ( Box_number
            ( Naked_mask,
              Alloc_mode.For_allocations.from_lambda mode ~current_alloc_region
                ~current_region ),
          arg ) ]
  | Punbox_unit, [[_]] -> [Unboxed_product []]
  | Pfield_computed sem, [[obj]; [field]] ->
    (* We are reinterpreting a block(/object) as a value array, so it needs to
       be opaque. *)
    let obj =
      H.Unary (Opaque_identity { middle_end_only = true; kind = K.value }, obj)
    in
    [ Binary
        ( Array_load (Values, Values, convert_field_read_semantics sem),
          Prim obj,
          field ) ]
  | ( Psetfield_computed (imm_or_pointer, init_or_assign),
      [[obj]; [field]; [value]] ) ->
    (* We are reinterpreting a block(/object) as a value array, so it needs to
       be opaque. *)
    let obj =
      H.Unary (Opaque_identity { middle_end_only = true; kind = K.value }, obj)
    in
    let array_kind : P.Array_kind.t =
      match imm_or_pointer with Immediate -> Immediates | Pointer -> Values
    in
    let array_set_kind : P.Array_set_kind.t =
      match imm_or_pointer with
      | Immediate -> Immediates
      | Pointer -> Values (convert_init_or_assign init_or_assign)
    in
    [Ternary (Array_set (array_kind, array_set_kind), Prim obj, field, value)]
  | Parraylength kind, [[arg]] -> (
    let array_kind = convert_array_kind_for_length dbg kind in
    let prim : H.expr_primitive = Unary (Array_length array_kind, arg) in
    match array_kind with
    | Array_kind
        ( Immediates | Gc_ignorable_values | Values | Naked_floats
        | Naked_float32s | Naked_ints | Naked_int8s | Naked_int16s
        | Naked_int32s | Naked_int64s | Naked_nativeints | Naked_vec128s
        | Naked_vec256s | Naked_vec512s | Naked_masks )
    | Float_array_opt_dynamic ->
      [prim]
    | Array_kind (Unboxed_product _ as array_kind) ->
      (* [Array_length] returns the unarized length (see
         flambda_primitive.mli). *)
      let divisor =
        P.Array_kind.width_in_scalars array_kind
        |> Target_ocaml_int.of_int machine_width
        |> Simple.const_int
      in
      [ Binary
          (Int_arith (Tagged_immediate, Div Signed), Prim prim, Simple divisor)
      ])
  | Pduparray (kind, mutability), [[arg]] -> (
    let duplicate_array_kind =
      convert_array_kind_to_duplicate_array_kind dbg kind
    in
    let source_mutability = Mutability.Immutable in
    let destination_mutability = Mutability.from_lambda mutability in
    match duplicate_array_kind with
    | Duplicate_array_kind duplicate_array_kind ->
      [ Unary
          ( Duplicate_array
              { kind = duplicate_array_kind;
                source_mutability;
                destination_mutability;
                alloc_region = current_alloc_region
              },
            arg ) ]
    | Float_array_opt_dynamic ->
      [ If_then_else
          ( Unary (Is_flat_float_array, arg),
            Unary
              ( Duplicate_array
                  { kind = Naked_floats { length = None };
                    source_mutability;
                    destination_mutability;
                    alloc_region = current_alloc_region
                  },
                arg ),
            Unary
              ( Duplicate_array
                  { kind = Values;
                    source_mutability;
                    destination_mutability;
                    alloc_region = current_alloc_region
                  },
                arg ),
            [K.With_subkind.any_value] ) ])
  | Pstringlength, [[arg]] -> [tag_int (Unary (String_length String, arg))]
  | Pbyteslength, [[arg]] -> [tag_int (Unary (String_length Bytes, arg))]
  | Pstringrefu, [[str]; [index]] ->
    let checks = string_or_bytes_checks Eight true in
    [ string_like_load ~checks ~dbg ~machine_width ~access_size:Eight String
        None ~boxed_or_tagged:true str ~index_kind:Ptagged_int_index index
        ~current_alloc_region ~current_region ]
  | Pbytesrefu, [[bytes]; [index]] ->
    let checks = string_or_bytes_checks Eight true in
    [ string_like_load ~checks ~dbg ~machine_width ~access_size:Eight Bytes None
        ~boxed_or_tagged:true bytes ~index_kind:Ptagged_int_index index
        ~current_alloc_region ~current_region ]
  | Pstringrefs, [[str]; [index]] ->
    let checks = string_or_bytes_checks Eight false in
    [ string_like_load ~checks ~dbg ~machine_width ~access_size:Eight String
        ~boxed_or_tagged:true None str ~index_kind:Ptagged_int_index index
        ~current_alloc_region ~current_region ]
  | Pbytesrefs, [[bytes]; [index]] ->
    let checks = string_or_bytes_checks Eight false in
    [ string_like_load ~checks ~dbg ~machine_width ~access_size:Eight Bytes
        ~boxed_or_tagged:true None bytes ~index_kind:Ptagged_int_index index
        ~current_alloc_region ~current_region ]
  | Pstring_load_i8 { unsafe; index_kind; tagged }, [[str]; [index]] ->
    let checks = string_or_bytes_checks Eight_signed unsafe in
    [ string_like_load ~checks ~dbg ~machine_width ~access_size:Eight_signed
        String ~boxed_or_tagged:tagged None str ~index_kind index
        ~current_alloc_region ~current_region ]
  | Pbytes_load_i8 { unsafe; index_kind; tagged }, [[bytes]; [index]] ->
    let checks = string_or_bytes_checks Eight_signed unsafe in
    [ string_like_load ~checks ~dbg ~machine_width ~access_size:Eight_signed
        Bytes ~boxed_or_tagged:tagged None bytes ~index_kind index
        ~current_alloc_region ~current_region ]
  | Pstring_load_i16 { unsafe; index_kind; tagged }, [[str]; [index]] ->
    let checks = string_or_bytes_checks Sixteen_signed unsafe in
    [ string_like_load ~checks ~dbg ~machine_width ~access_size:Sixteen_signed
        String ~boxed_or_tagged:tagged None str ~index_kind index
        ~current_alloc_region ~current_region ]
  | Pbytes_load_i16 { unsafe; index_kind; tagged }, [[bytes]; [index]] ->
    let checks = string_or_bytes_checks Sixteen_signed unsafe in
    [ string_like_load ~checks ~dbg ~machine_width ~access_size:Sixteen_signed
        Bytes ~boxed_or_tagged:tagged None bytes ~index_kind index
        ~current_alloc_region ~current_region ]
  | Pstring_load_16 { unsafe; index_kind }, [[str]; [index]] ->
    let checks = string_or_bytes_checks Sixteen unsafe in
    [ string_like_load ~checks ~dbg ~machine_width ~access_size:Sixteen String
        ~boxed_or_tagged:true None str ~index_kind index ~current_alloc_region
        ~current_region ]
  | Pbytes_load_16 { unsafe; index_kind }, [[bytes]; [index]] ->
    let checks = string_or_bytes_checks Sixteen unsafe in
    [ string_like_load ~checks ~dbg ~machine_width ~access_size:Sixteen Bytes
        ~boxed_or_tagged:true None bytes ~index_kind index ~current_alloc_region
        ~current_region ]
  | Pstring_load_32 { unsafe; index_kind; mode; boxed }, [[str]; [index]] ->
    let checks = string_or_bytes_checks Thirty_two unsafe in
    [ string_like_load ~checks ~dbg ~machine_width ~access_size:Thirty_two
        String ~boxed_or_tagged:boxed (Some mode) str ~index_kind index
        ~current_alloc_region ~current_region ]
  | Pstring_load_f32 { unsafe; index_kind; mode; boxed }, [[str]; [index]] ->
    let checks = string_or_bytes_checks Single unsafe in
    [ string_like_load ~checks ~dbg ~machine_width ~access_size:Single String
        ~boxed_or_tagged:boxed (Some mode) str ~index_kind index
        ~current_alloc_region ~current_region ]
  | Pbytes_load_32 { unsafe; index_kind; mode; boxed }, [[bytes]; [index]] ->
    let checks = string_or_bytes_checks Thirty_two unsafe in
    [ string_like_load ~checks ~dbg ~machine_width ~access_size:Thirty_two Bytes
        ~boxed_or_tagged:boxed (Some mode) bytes ~index_kind index
        ~current_alloc_region ~current_region ]
  | Pbytes_load_f32 { unsafe; index_kind; mode; boxed }, [[bytes]; [index]] ->
    let checks = string_or_bytes_checks Single unsafe in
    [ string_like_load ~checks ~dbg ~machine_width ~access_size:Single Bytes
        ~boxed_or_tagged:boxed (Some mode) bytes ~index_kind index
        ~current_alloc_region ~current_region ]
  | Pstring_load_64 { unsafe; index_kind; mode; boxed }, [[str]; [index]] ->
    let checks = string_or_bytes_checks Sixty_four unsafe in
    [ string_like_load ~checks ~dbg ~machine_width ~access_size:Sixty_four
        String ~boxed_or_tagged:boxed (Some mode) str ~index_kind index
        ~current_alloc_region ~current_region ]
  | Pbytes_load_64 { unsafe; index_kind; mode; boxed }, [[bytes]; [index]] ->
    let checks = string_or_bytes_checks Sixty_four unsafe in
    [ string_like_load ~checks ~dbg ~machine_width ~access_size:Sixty_four Bytes
        ~boxed_or_tagged:boxed (Some mode) bytes ~index_kind index
        ~current_alloc_region ~current_region ]
  | Pstring_load_vec { size; unsafe; index_kind; mode; boxed }, [[str]; [index]]
    ->
    let access_size = vec_accessor_width ~aligned:false size in
    let checks = string_or_bytes_checks access_size unsafe in
    [ string_like_load ~checks ~dbg ~machine_width ~access_size String
        ~boxed_or_tagged:boxed (Some mode) str ~index_kind index
        ~current_alloc_region ~current_region ]
  | Pbytes_load_vec { size; unsafe; index_kind; mode; boxed }, [[str]; [index]]
    ->
    let access_size = vec_accessor_width ~aligned:false size in
    let checks = string_or_bytes_checks access_size unsafe in
    [ string_like_load ~checks ~dbg ~machine_width ~access_size Bytes
        ~boxed_or_tagged:boxed (Some mode) str ~index_kind index
        ~current_alloc_region ~current_region ]
  | Pstring_load_mask { unsafe; index_kind; mode; boxed }, [[str]; [index]] ->
    let checks = string_or_bytes_checks Mask unsafe in
    [ string_like_load ~checks ~dbg ~machine_width ~access_size:Mask String
        ~boxed_or_tagged:boxed (Some mode) str ~index_kind index
        ~current_alloc_region ~current_region ]
  | Pbytes_load_mask { unsafe; index_kind; mode; boxed }, [[bytes]; [index]] ->
    let checks = string_or_bytes_checks Mask unsafe in
    [ string_like_load ~checks ~dbg ~machine_width ~access_size:Mask Bytes
        ~boxed_or_tagged:boxed (Some mode) bytes ~index_kind index
        ~current_alloc_region ~current_region ]
  | Pbytes_set_8 { unsafe; index_kind; tagged }, [[bytes]; [index]; [new_value]]
    ->
    let checks = string_or_bytes_checks Eight unsafe in
    [ bytes_like_set ~checks ~dbg ~machine_width ~access_size:Eight Bytes
        ~boxed_or_tagged:tagged bytes ~index_kind index new_value ]
  | Pbytes_set_16 { unsafe; index_kind; tagged }, [[bytes]; [index]; [new_value]]
    ->
    let checks = string_or_bytes_checks Sixteen unsafe in
    [ bytes_like_set ~checks ~dbg ~machine_width ~access_size:Sixteen Bytes
        ~boxed_or_tagged:tagged bytes ~index_kind index new_value ]
  | Pbytes_set_32 { unsafe; index_kind; boxed }, [[bytes]; [index]; [new_value]]
    ->
    let checks = string_or_bytes_checks Thirty_two unsafe in
    [ bytes_like_set ~checks ~dbg ~machine_width ~access_size:Thirty_two Bytes
        ~boxed_or_tagged:boxed bytes ~index_kind index new_value ]
  | Pbytes_set_f32 { unsafe; index_kind; boxed }, [[bytes]; [index]; [new_value]]
    ->
    let checks = string_or_bytes_checks Single unsafe in
    [ bytes_like_set ~checks ~dbg ~machine_width ~access_size:Single Bytes
        ~boxed_or_tagged:boxed bytes ~index_kind index new_value ]
  | Pbytes_set_64 { unsafe; index_kind; boxed }, [[bytes]; [index]; [new_value]]
    ->
    let checks = string_or_bytes_checks Sixty_four unsafe in
    [ bytes_like_set ~checks ~dbg ~machine_width ~access_size:Sixty_four Bytes
        ~boxed_or_tagged:boxed bytes ~index_kind index new_value ]
  | ( Pbytes_set_vec { size; unsafe; index_kind; boxed },
      [[bytes]; [index]; [new_value]] ) ->
    let access_size = vec_accessor_width ~aligned:false size in
    let checks = string_or_bytes_checks access_size unsafe in
    [ bytes_like_set ~checks ~dbg ~machine_width ~access_size Bytes
        ~boxed_or_tagged:boxed bytes ~index_kind index new_value ]
  | ( Pbytes_set_mask { unsafe; index_kind; boxed },
      [[bytes]; [index]; [new_value]] ) ->
    let checks = string_or_bytes_checks Mask unsafe in
    [ bytes_like_set ~checks ~dbg ~machine_width ~access_size:Mask Bytes
        ~boxed_or_tagged:boxed bytes ~index_kind index new_value ]
  | Pisint { variant_only }, [[arg]] ->
    [tag_int (Unary (Is_int { variant_only }, arg))]
  | Pisnull, [[arg]] -> [tag_int (Unary (Is_null, arg))]
  | Pisout, [[arg1]; [arg2]] ->
    [ tag_int
        (Binary
           ( Int_comp (I.Tagged_immediate, Yielding_bool (Lt Unsigned)),
             arg1,
             arg2 )) ]
  | Pfield (index, _int_or_ptr, sem), [[arg]] ->
    (* CR mshinwell: make use of the int-or-ptr flag (new in OCaml 5)? *)
    let imm = Target_ocaml_int.of_int machine_width index in
    check_non_negative_imm imm "Pfield";
    let mutability = convert_field_read_semantics sem in
    let block_access : P.Block_access_kind.t =
      Values { tag = Unknown; size = Unknown; field_kind = Any_value }
    in
    [ Unary
        (Block_load { kind = block_access; mut = mutability; field = imm }, arg)
    ]
  | Pfloatfield (field, sem, mode), [[arg]] ->
    let imm = Target_ocaml_int.of_int machine_width field in
    check_non_negative_imm imm "Pfloatfield";
    let mutability = convert_field_read_semantics sem in
    let block_access : P.Block_access_kind.t =
      Naked_floats { size = Unknown }
    in
    [ box_float mode
        (Unary
           ( Block_load { kind = block_access; mut = mutability; field = imm },
             arg ))
        ~current_alloc_region ~current_region ]
  | Pufloatfield (field, sem), [[arg]] ->
    let imm = Target_ocaml_int.of_int machine_width field in
    check_non_negative_imm imm "Pufloatfield";
    let mutability = convert_field_read_semantics sem in
    let block_access : P.Block_access_kind.t =
      Naked_floats { size = Unknown }
    in
    [ Unary
        (Block_load { kind = block_access; mut = mutability; field = imm }, arg)
    ]
  | Pmixedfield (field_path, shape, sem), [[arg]] ->
    if List.length field_path < 1
    then Misc.fatal_error "Pmixedfield: field_path must be non-empty";
    let shape =
      Mixed_block_shape.of_mixed_block_elements shape
        ~print_locality:Printlambda.locality_mode
    in
    let flattened_reordered_shape =
      Mixed_block_shape.flattened_reordered_shape shape
    in
    let kind_shape = K.Scannable_block_shape.from_mixed_block_shape shape in
    let new_indexes =
      Mixed_block_shape.lookup_path_producing_new_indexes shape field_path
    in
    List.map
      (fun new_index ->
        let imm = Target_ocaml_int.of_int machine_width new_index in
        check_non_negative_imm imm "Pmixedfield";
        let mutability = convert_field_read_semantics sem in
        let field_elt = flattened_reordered_shape.(new_index) in
        let block_access =
          H.block_access_kind_of_mixed_field_element ~kind_shape ~tag:Unknown
            ~size:Unknown field_elt
        in
        let prim : H.expr_primitive =
          Unary
            ( Block_load { kind = block_access; mut = mutability; field = imm },
              arg )
        in
        match field_elt with
        | Float_boxed (mode : Lambda.locality_mode) ->
          box_float mode prim ~current_alloc_region ~current_region
        | Value _ | Float64 | Float32 | Bits8 | Bits16 | Bits32 | Bits64
        | Vec128 | Vec256 | Vec512 | Mask | Word | Untagged_immediate ->
          prim)
      new_indexes
  | ( Psetfield (index, immediate_or_pointer, initialization_or_assignment),
      [[block]; [value]] ) ->
    let field_kind = convert_block_access_field_kind immediate_or_pointer in
    let imm = Target_ocaml_int.of_int machine_width index in
    check_non_negative_imm imm "Psetfield";
    let init_or_assign = convert_init_or_assign initialization_or_assignment in
    let block_access : P.Block_access_kind.t =
      Values { tag = Unknown; size = Unknown; field_kind }
    in
    [ Binary
        ( Block_set { kind = block_access; init = init_or_assign; field = imm },
          block,
          value ) ]
  | Psetfloatfield (field, initialization_or_assignment), [[block]; [value]] ->
    let imm = Target_ocaml_int.of_int machine_width field in
    check_non_negative_imm imm "Psetfloatfield";
    let block_access : P.Block_access_kind.t =
      Naked_floats { size = Unknown }
    in
    let init_or_assign = convert_init_or_assign initialization_or_assignment in
    [ Binary
        ( Block_set { kind = block_access; init = init_or_assign; field = imm },
          block,
          unbox_float value ) ]
  | Psetufloatfield (field, initialization_or_assignment), [[block]; [value]] ->
    let imm = Target_ocaml_int.of_int machine_width field in
    check_non_negative_imm imm "Psetufloatfield";
    let block_access : P.Block_access_kind.t =
      Naked_floats { size = Unknown }
    in
    let init_or_assign = convert_init_or_assign initialization_or_assignment in
    [ Binary
        ( Block_set { kind = block_access; init = init_or_assign; field = imm },
          block,
          value ) ]
  | ( Psetmixedfield (field_path, shape, initialization_or_assignment),
      [[block]; values] ) ->
    if List.length field_path < 1
    then Misc.fatal_error "Psetmixedfield: field_path must be non-empty";
    let shape =
      Mixed_block_shape.of_mixed_block_elements shape
        ~print_locality:(fun ppf () -> Format.fprintf ppf "()")
    in
    let flattened_reordered_shape =
      Mixed_block_shape.flattened_reordered_shape shape
    in
    let kind_shape = K.Scannable_block_shape.from_mixed_block_shape shape in
    let new_indexes =
      Mixed_block_shape.lookup_path_producing_new_indexes shape field_path
    in
    let num_indices = List.length new_indexes in
    let num_values = List.length values in
    if num_indices <> num_values
    then
      Misc.fatal_errorf "inconsistent Psetmixedfield: %d indices and %d values"
        num_indices num_values;
    let exprs =
      List.map2
        (fun new_index value : H.expr_primitive ->
          let imm = Target_ocaml_int.of_int machine_width new_index in
          check_non_negative_imm imm "Psetmixedfield";
          let field_elt = flattened_reordered_shape.(new_index) in
          let block_access =
            H.block_access_kind_of_mixed_field_element ~kind_shape ~tag:Unknown
              ~size:Unknown field_elt
          in
          let init_or_assign =
            convert_init_or_assign initialization_or_assignment
          in
          let value : H.simple_or_prim =
            match field_elt with
            | Value _ | Float64 | Float32 | Bits8 | Bits16 | Bits32 | Bits64
            | Vec128 | Vec256 | Vec512 | Mask | Word | Untagged_immediate ->
              value
            | Float_boxed _ -> unbox_float value
          in
          Binary
            ( Block_set
                { kind = block_access; init = init_or_assign; field = imm },
              block,
              value ))
        new_indexes values
    in
    (* CR mshinwell: should these be set in reverse order, to match the
       evaluation order? *)
    [H.Sequence exprs]
  | Parrayrefu (array_ref_kind, index_kind, mut), [[array]; [index]] ->
    (* For this and the following cases we will end up relying on the backend to
       CSE the two accesses to the array's header word in the [Pgenarray]
       case. *)
    [ match_on_array_ref_kind dbg ~array array_ref_kind
        (array_load_unsafe ~machine_width ~array ~mut
           ~index:(convert_index_to_tagged_int ~index ~index_kind)
           ~current_alloc_region ~current_region) ]
  | Parrayrefs (array_ref_kind, index_kind, mut), [[array]; [index]] ->
    let array_length_kind =
      convert_array_ref_kind_for_length dbg array_ref_kind
    in
    [ check_array_access ~dbg ~array array_length_kind ~index ~index_kind
        ~machine_width
        (match_on_array_ref_kind dbg ~array array_ref_kind
           (array_load_unsafe ~machine_width ~array ~mut
              ~index:(convert_index_to_tagged_int ~index ~index_kind)
              ~current_alloc_region ~current_region)) ]
  | Parraysetu (array_set_kind, index_kind), [[array]; [index]; new_values] ->
    [ match_on_array_set_kind dbg ~array array_set_kind
        (array_set_unsafe ~machine_width dbg ~array
           ~index:(convert_index_to_tagged_int ~index ~index_kind)
           ~new_values) ]
  | Parraysets (array_set_kind, index_kind), [[array]; [index]; new_values] ->
    let array_length_kind =
      convert_array_set_kind_for_length dbg array_set_kind
    in
    [ check_array_access ~dbg ~array array_length_kind ~index ~index_kind
        ~machine_width
        (match_on_array_set_kind dbg ~array array_set_kind
           (array_set_unsafe ~machine_width dbg ~array
              ~index:(convert_index_to_tagged_int ~index ~index_kind)
              ~new_values)) ]
  | Pbytessetu (* unsafe *), [[bytes]; [index]; [new_value]] ->
    let checks = string_or_bytes_checks Eight true in
    [ bytes_like_set ~checks ~dbg ~machine_width ~access_size:Eight Bytes
        ~boxed_or_tagged:true bytes ~index_kind:Ptagged_int_index index
        new_value ]
  | Pbytessets, [[bytes]; [index]; [new_value]] ->
    let checks = string_or_bytes_checks Eight false in
    [ bytes_like_set ~checks ~dbg ~machine_width ~access_size:Eight Bytes
        ~boxed_or_tagged:true bytes ~index_kind:Ptagged_int_index index
        new_value ]
  | Poffsetref n, [[block]] ->
    let block_access : P.Block_access_kind.t =
      Values
        { tag = Known Tag.Scannable.zero;
          size = Known (Target_ocaml_int.one machine_width);
          field_kind = Immediate
        }
    in
    let old_ref_value =
      H.Prim
        (Unary
           ( Block_load
               { kind = block_access;
                 mut = Mutable;
                 field = Target_ocaml_int.zero machine_width
               },
             block ))
    in
    let new_ref_value =
      H.Prim
        (Binary
           ( Int_arith (Tagged_immediate, Add),
             Simple (Simple.const_int (Target_ocaml_int.of_int machine_width n)),
             old_ref_value ))
    in
    [ Binary
        ( Block_set
            { kind = block_access;
              init = Assignment (Alloc_mode.For_assignments.local ());
              field = Target_ocaml_int.zero machine_width
            },
          block,
          new_ref_value ) ]
  | Pctconst const, _ -> (
    if Clflags.target_is_jsir ()
    then
      Misc.fatal_errorf
        "Saw %a in JSIR mode, but it should've been simplified away in \
         [Lambda_to_lambda_transforms]:@ %a"
        Printlambda.primitive prim Debuginfo.print_compact dbg
    else
      match const with
      | Big_endian -> [Simple (Simple.const_bool machine_width big_endian)]
      | Word_size ->
        [ Simple
            (Simple.const_int
               (Target_ocaml_int.of_int machine_width (8 * size_int))) ]
      | Int_size ->
        [ Simple
            (Simple.const_int
               (Target_ocaml_int.of_int machine_width ((8 * size_int) - 1))) ]
      | Max_wosize ->
        [ Simple
            (Simple.const_int
               (Target_ocaml_int.of_int machine_width
                  ((1 lsl ((8 * size_int) - (10 + Config.reserved_header_bits)))
                  - 1))) ]
      | Ostype_unix ->
        [ Simple
            (Simple.const_bool machine_width
               (String.equal Config.target_os_type "Unix")) ]
      | Ostype_win32 ->
        [ Simple
            (Simple.const_bool machine_width
               (String.equal Config.target_os_type "Win32")) ]
      | Ostype_cygwin ->
        [ Simple
            (Simple.const_bool machine_width
               (String.equal Config.target_os_type "Cygwin")) ]
      (* CR-someday gyorsh: replace string comparisons with dedicated types for
         [arch] and [os_type]. *)
      | Arch_amd64 ->
        [ Simple
            (Simple.const_bool machine_width
               (String.equal Config.architecture "amd64")) ]
      | Arch_arm64 ->
        [ Simple
            (Simple.const_bool machine_width
               (String.equal Config.architecture "arm64")) ]
      | Backend_type -> [Simple (Simple.const_zero machine_width)])
  | Pint_as_pointer mode, [[arg]] ->
    (* This is not a stack allocation, but nonetheless has a region
       constraint. *)
    (* CR ncourant: it should maybe not have an [alloc_region] in case it is
       [Heap]? *)
    let mode =
      Alloc_mode.For_allocations.from_lambda mode ~current_alloc_region
        ~current_region:current_ghost_region
    in
    [Unary (Int_as_pointer mode, arg)]
  | Pbigarrayref (unsafe, num_dimensions, kind, layout), args -> (
    let args =
      List.map
        (function
          | [arg] -> arg
          | [] | _ :: _ :: _ ->
            Misc.fatal_errorf "Non-singleton arguments for Pbigarrayref: %a %a"
              Printlambda.primitive prim H.print_list_of_lists_of_simple_or_prim
              args)
        args
    in
    match
      P.Bigarray_kind.from_lambda kind, P.Bigarray_layout.from_lambda layout
    with
    | Some kind, Some layout ->
      let b, indexes =
        match args with
        | b :: indexes ->
          if List.compare_length_with indexes num_dimensions <> 0
          then Misc.fatal_errorf "Bad index arity for Pbigarrayref";
          b, indexes
        | [] -> Misc.fatal_errorf "Pbigarrayref is missing its arguments"
      in
      let box =
        bigarray_box_or_tag_raw_value_to_read kind
          (Alloc_mode.For_allocations.heap ~alloc_region:current_alloc_region)
      in
      [box (bigarray_load ~machine_width ~dbg ~unsafe kind layout b indexes)]
    | None, _ ->
      Misc.fatal_errorf
        "Lambda_to_flambda_primitives.convert_lprim: Pbigarrayref primitives \
         with an unknown kind should have been removed by Lambda_to_flambda."
    | _, None ->
      Misc.fatal_errorf
        "Lambda_to_flambda_primitives.convert_lprim: Pbigarrayref primitives \
         with an unknown layout should have been removed by Lambda_to_flambda.")
  | Pbigarrayset (unsafe, num_dimensions, kind, layout), args -> (
    let args =
      List.map
        (function
          | [arg] -> arg
          | [] | _ :: _ :: _ ->
            Misc.fatal_errorf "Non-singleton arguments for Pbigarrayset: %a %a"
              Printlambda.primitive prim H.print_list_of_lists_of_simple_or_prim
              args)
        args
    in
    match
      P.Bigarray_kind.from_lambda kind, P.Bigarray_layout.from_lambda layout
    with
    | Some kind, Some layout ->
      let b, indexes, value =
        match args with
        | b :: args ->
          let indexes, value = Misc.split_last args in
          if List.compare_length_with indexes num_dimensions <> 0
          then Misc.fatal_errorf "Bad index arity for Pbigarrayset";
          b, indexes, value
        | [] -> Misc.fatal_errorf "Pbigarrayset is missing its arguments"
      in
      let unbox = bigarray_unbox_or_untag_value_to_store kind in
      [ bigarray_set ~machine_width ~dbg ~unsafe kind layout b indexes
          (unbox value) ]
    | None, _ ->
      Misc.fatal_errorf
        "Lambda_to_flambda_primitives.convert_lprim: Pbigarrayref primitives \
         with an unknown kind should have been removed by Lambda_to_flambda."
    | _, None ->
      Misc.fatal_errorf
        "Lambda_to_flambda_primitives.convert_lprim: Pbigarrayref primitives \
         with an unknown layout should have been removed by Lambda_to_flambda.")
  | Pbigarraydim dimension, [[arg]] ->
    [tag_int (Unary (Bigarray_length { dimension }, arg))]
  | Pbigstring_load_i8 { unsafe; index_kind; tagged }, [[big_str]; [index]] ->
    let checks = string_or_bytes_checks Eight_signed unsafe in
    [ string_like_load ~checks ~dbg ~machine_width ~access_size:Eight_signed
        Bigstring ~boxed_or_tagged:tagged None big_str ~index_kind index
        ~current_alloc_region ~current_region ]
  | Pbigstring_load_i16 { unsafe; index_kind; tagged }, [[big_str]; [index]] ->
    let checks = string_or_bytes_checks Sixteen_signed unsafe in
    [ string_like_load ~checks ~dbg ~machine_width ~access_size:Sixteen_signed
        Bigstring ~boxed_or_tagged:tagged None big_str ~index_kind index
        ~current_alloc_region ~current_region ]
  | Pbigstring_load_16 { unsafe; index_kind }, [[big_str]; [index]] ->
    let checks = string_or_bytes_checks Sixteen unsafe in
    [ string_like_load ~checks ~dbg ~machine_width ~access_size:Sixteen
        Bigstring ~boxed_or_tagged:true None big_str ~index_kind index
        ~current_alloc_region ~current_region ]
  | Pbigstring_load_32 { unsafe; index_kind; mode; boxed }, [[big_str]; [index]]
    ->
    let checks = string_or_bytes_checks Thirty_two unsafe in
    [ string_like_load ~checks ~dbg ~machine_width ~access_size:Thirty_two
        Bigstring (Some mode) ~boxed_or_tagged:boxed big_str ~index_kind index
        ~current_alloc_region ~current_region ]
  | Pbigstring_load_f32 { unsafe; index_kind; mode; boxed }, [[big_str]; [index]]
    ->
    let checks = string_or_bytes_checks Single unsafe in
    [ string_like_load ~checks ~dbg ~machine_width ~access_size:Single Bigstring
        (Some mode) ~boxed_or_tagged:boxed big_str ~index_kind index
        ~current_alloc_region ~current_region ]
  | Pbigstring_load_64 { unsafe; index_kind; mode; boxed }, [[big_str]; [index]]
    ->
    let checks = string_or_bytes_checks Sixty_four unsafe in
    [ string_like_load ~checks ~dbg ~machine_width ~access_size:Sixty_four
        Bigstring (Some mode) ~boxed_or_tagged:boxed big_str ~index_kind index
        ~current_alloc_region ~current_region ]
  | ( Pbigstring_load_vec { size; checks; aligned; index_kind; mode; boxed },
      [[big_str]; [index]] ) ->
    let access_size = vec_accessor_width ~aligned size in
    [ string_like_load ~checks ~dbg ~machine_width ~access_size Bigstring
        (Some mode) ~boxed_or_tagged:boxed big_str ~index_kind index
        ~current_alloc_region ~current_region ]
  | ( Pbigstring_load_mask { unsafe; index_kind; mode; boxed },
      [[big_str]; [index]] ) ->
    let checks = string_or_bytes_checks Mask unsafe in
    [ string_like_load ~checks ~dbg ~machine_width ~access_size:Mask Bigstring
        (Some mode) ~boxed_or_tagged:boxed big_str ~index_kind index
        ~current_alloc_region ~current_region ]
  | ( Pbigstring_set_8 { unsafe; index_kind; tagged },
      [[bigstring]; [index]; [new_value]] ) ->
    let checks = string_or_bytes_checks Eight unsafe in
    [ bytes_like_set ~checks ~dbg ~machine_width ~access_size:Eight Bigstring
        ~boxed_or_tagged:tagged bigstring ~index_kind index new_value ]
  | ( Pbigstring_set_16 { unsafe; index_kind; tagged },
      [[bigstring]; [index]; [new_value]] ) ->
    let checks = string_or_bytes_checks Sixteen unsafe in
    [ bytes_like_set ~checks ~dbg ~machine_width ~access_size:Sixteen Bigstring
        ~boxed_or_tagged:tagged bigstring ~index_kind index new_value ]
  | ( Pbigstring_set_32 { unsafe; index_kind; boxed },
      [[bigstring]; [index]; [new_value]] ) ->
    let checks = string_or_bytes_checks Thirty_two unsafe in
    [ bytes_like_set ~checks ~dbg ~machine_width ~access_size:Thirty_two
        Bigstring ~boxed_or_tagged:boxed bigstring ~index_kind index new_value
    ]
  | ( Pbigstring_set_f32 { unsafe; index_kind; boxed },
      [[bigstring]; [index]; [new_value]] ) ->
    let checks = string_or_bytes_checks Single unsafe in
    [ bytes_like_set ~checks ~dbg ~machine_width ~access_size:Single Bigstring
        ~boxed_or_tagged:boxed bigstring ~index_kind index new_value ]
  | ( Pbigstring_set_64 { unsafe; index_kind; boxed },
      [[bigstring]; [index]; [new_value]] ) ->
    let checks = string_or_bytes_checks Sixty_four unsafe in
    [ bytes_like_set ~checks ~dbg ~machine_width ~access_size:Sixty_four
        Bigstring ~boxed_or_tagged:boxed bigstring ~index_kind index new_value
    ]
  | ( Pbigstring_set_vec { size; checks; aligned; index_kind; boxed },
      [[bigstring]; [index]; [new_value]] ) ->
    let access_size = vec_accessor_width ~aligned size in
    [ bytes_like_set ~checks ~dbg ~machine_width ~access_size Bigstring
        ~boxed_or_tagged:boxed bigstring ~index_kind index new_value ]
  | ( Pbigstring_set_mask { unsafe; index_kind; boxed },
      [[bigstring]; [index]; [new_value]] ) ->
    let checks = string_or_bytes_checks Mask unsafe in
    [ bytes_like_set ~checks ~dbg ~machine_width ~access_size:Mask Bigstring
        ~boxed_or_tagged:boxed bigstring ~index_kind index new_value ]
  | ( Pfloatarray_load_vec { size; unsafe; index_kind; mode; boxed },
      [[array]; [index]] )
  | ( Punboxed_float_array_load_vec { size; unsafe; index_kind; mode; boxed },
      [[array]; [index]] ) ->
    [ array_like_load_vec ~dbg ~machine_width ~current_alloc_region
        ~current_region ~unsafe ~mode ~boxed ~vec_kind:(vec_kind size)
        Naked_floats array ~index_kind index ]
  | ( Punboxed_float32_array_load_vec { size; unsafe; index_kind; mode; boxed },
      [[array]; [index]] ) ->
    [ array_like_load_vec ~dbg ~machine_width ~current_alloc_region
        ~current_region ~unsafe ~mode ~boxed ~vec_kind:(vec_kind size)
        Naked_float32s array ~index_kind index ]
  | ( Pint_array_load_vec { size; unsafe; index_kind; mode; boxed },
      [[array]; [index]] ) ->
    (match machine_width with
    | Sixty_four -> ()
    | Thirty_two | Thirty_two_no_gc_tag_bit ->
      Misc.fatal_error "[Pint_array_load_vec]: immediates must be 64 bits.");
    [ array_like_load_vec ~dbg ~machine_width ~current_alloc_region
        ~current_region ~unsafe ~mode ~boxed ~vec_kind:(vec_kind size)
        Immediates array ~index_kind index ]
  | ( Punboxed_int64_array_load_vec { size; unsafe; index_kind; mode; boxed },
      [[array]; [index]] ) ->
    [ array_like_load_vec ~dbg ~machine_width ~current_alloc_region
        ~current_region ~unsafe ~mode ~boxed ~vec_kind:(vec_kind size)
        Naked_int64s array ~index_kind index ]
  | ( Punboxed_nativeint_array_load_vec { size; unsafe; index_kind; mode; boxed },
      [[array]; [index]] ) ->
    (match machine_width with
    | Sixty_four -> ()
    | Thirty_two | Thirty_two_no_gc_tag_bit ->
      Misc.fatal_error
        "[Punboxed_nativeint_array_load_vec]: nativeint must be 64 bits.");
    [ array_like_load_vec ~dbg ~machine_width ~current_alloc_region
        ~current_region ~unsafe ~mode ~boxed ~vec_kind:(vec_kind size)
        Naked_nativeints array ~index_kind index ]
  | ( Punboxed_int32_array_load_vec { size; unsafe; index_kind; mode; boxed },
      [[array]; [index]] ) ->
    [ array_like_load_vec ~dbg ~machine_width ~current_alloc_region
        ~current_region ~unsafe ~mode ~boxed ~vec_kind:(vec_kind size)
        Naked_int32s array ~index_kind index ]
  | ( Puntagged_int8_array_load_vec { size; unsafe; index_kind; mode; boxed },
      [[array]; [index]] ) ->
    [ array_like_load_vec ~dbg ~machine_width ~current_alloc_region
        ~current_region ~unsafe ~mode ~boxed ~vec_kind:(vec_kind size)
        Naked_int8s array ~index_kind index ]
  | ( Puntagged_int16_array_load_vec { size; unsafe; index_kind; mode; boxed },
      [[array]; [index]] ) ->
    [ array_like_load_vec ~dbg ~machine_width ~current_alloc_region
        ~current_region ~unsafe ~mode ~boxed ~vec_kind:(vec_kind size)
        Naked_int16s array ~index_kind index ]
  | ( Pfloatarray_set_vec { size; unsafe; index_kind; boxed },
      [[array]; [index]; [new_value]] )
  | ( Punboxed_float_array_set_vec { size; unsafe; index_kind; boxed },
      [[array]; [index]; [new_value]] ) ->
    [ array_like_set_vec ~dbg ~machine_width ~unsafe ~boxed
        ~vec_kind:(vec_kind size) Naked_floats array ~index_kind index new_value
    ]
  | ( Punboxed_float32_array_set_vec { size; unsafe; index_kind; boxed },
      [[array]; [index]; [new_value]] ) ->
    [ array_like_set_vec ~dbg ~machine_width ~unsafe ~boxed
        ~vec_kind:(vec_kind size) Naked_float32s array ~index_kind index
        new_value ]
  | ( Pint_array_set_vec { size; unsafe; index_kind; boxed },
      [[array]; [index]; [new_value]] ) ->
    (match machine_width with
    | Sixty_four -> ()
    | Thirty_two | Thirty_two_no_gc_tag_bit ->
      Misc.fatal_error "[Pint_array_set_vec]: immediates must be 64 bits.");
    [ array_like_set_vec ~dbg ~machine_width ~unsafe ~boxed
        ~vec_kind:(vec_kind size) Immediates array ~index_kind index new_value
    ]
  | ( Punboxed_int64_array_set_vec { size; unsafe; index_kind; boxed },
      [[array]; [index]; [new_value]] ) ->
    [ array_like_set_vec ~dbg ~machine_width ~unsafe ~boxed
        ~vec_kind:(vec_kind size) Naked_int64s array ~index_kind index new_value
    ]
  | ( Punboxed_nativeint_array_set_vec { size; unsafe; index_kind; boxed },
      [[array]; [index]; [new_value]] ) ->
    (match machine_width with
    | Sixty_four -> ()
    | Thirty_two | Thirty_two_no_gc_tag_bit ->
      Misc.fatal_error
        "[Punboxed_nativeint_array_set_vec]: nativeint must be 64 bits.");
    [ array_like_set_vec ~dbg ~machine_width ~unsafe ~boxed
        ~vec_kind:(vec_kind size) Naked_nativeints array ~index_kind index
        new_value ]
  | ( Punboxed_int32_array_set_vec { size; unsafe; index_kind; boxed },
      [[array]; [index]; [new_value]] ) ->
    [ array_like_set_vec ~dbg ~machine_width ~unsafe ~boxed
        ~vec_kind:(vec_kind size) Naked_int32s array ~index_kind index new_value
    ]
  | ( Puntagged_int8_array_set_vec { size; unsafe; index_kind; boxed },
      [[array]; [index]; [new_value]] ) ->
    [ array_like_set_vec ~dbg ~machine_width ~unsafe ~boxed
        ~vec_kind:(vec_kind size) Naked_int8s array ~index_kind index new_value
    ]
  | ( Puntagged_int16_array_set_vec { size; unsafe; index_kind; boxed },
      [[array]; [index]; [new_value]] ) ->
    [ array_like_set_vec ~dbg ~machine_width ~unsafe ~boxed
        ~vec_kind:(vec_kind size) Naked_int16s array ~index_kind index new_value
    ]
  | Pprobe_is_enabled { name; enabled_at_init }, [] ->
    [tag_int (Nullary (Probe_is_enabled { name; enabled_at_init }))]
  | Pobj_dup, [[v]] ->
    [Unary (Obj_dup { alloc_region = current_alloc_region }, v)]
  | Pget_header m, [[obj]] ->
    [get_header obj m ~current_alloc_region ~current_region]
  | Patomic_load_field { immediate_or_pointer }, [[atomic]; [field]] ->
    [ Binary
        ( Atomic_load
            (Field_index, convert_block_access_field_kind immediate_or_pointer),
          atomic,
          field ) ]
  | Patomic_load_mixed_field { index; shape }, [[atomic]] ->
    let imm, field_kind =
      mixed_field_index_and_kind ~machine_width
        ~prim_name:"Patomic_load_mixed_field" index shape
    in
    [ Binary
        ( Atomic_load (Field_index, field_kind),
          atomic,
          H.Simple (Simple.const_int imm) ) ]
  | ( Patomic_set_field { immediate_or_pointer; mode },
      [[atomic]; [field]; [new_value]] ) ->
    [ Ternary
        ( Atomic_set
            ( Field_index,
              convert_block_access_field_kind immediate_or_pointer,
              Alloc_mode.For_assignments.from_lambda mode ),
          atomic,
          field,
          new_value ) ]
  | Patomic_set_mixed_field { index; shape; mode }, [[atomic]; [new_value]] ->
    let imm, field_kind =
      mixed_field_index_and_kind ~machine_width
        ~prim_name:"Patomic_set_mixed_field" index shape
    in
    [ Ternary
        ( Atomic_set
            ( Field_index,
              field_kind,
              Alloc_mode.For_assignments.from_lambda mode ),
          atomic,
          H.Simple (Simple.const_int imm),
          new_value ) ]
  | ( Patomic_exchange_field { immediate_or_pointer; mode },
      [[atomic]; [field]; [new_value]] ) ->
    [ Ternary
        ( Atomic_exchange
            ( Field_index,
              convert_block_access_field_kind immediate_or_pointer,
              Alloc_mode.For_assignments.from_lambda mode ),
          atomic,
          field,
          new_value ) ]
  | ( Patomic_compare_exchange_field { immediate_or_pointer; mode },
      [[atomic]; [field]; [comparison_value]; [new_value]] ) ->
    let access_kind = convert_block_access_field_kind immediate_or_pointer in
    [ Quaternary
        ( Atomic_compare_exchange
            { offset_units = Field_index;
              atomic_kind = access_kind;
              args_kind = access_kind;
              mode = Alloc_mode.For_assignments.from_lambda mode
            },
          atomic,
          field,
          comparison_value,
          new_value ) ]
  | ( Patomic_compare_set_field { immediate_or_pointer; mode },
      [[atomic]; [field]; [old_value]; [new_value]] ) ->
    [ Quaternary
        ( Atomic_compare_and_set
            ( Field_index,
              convert_block_access_field_kind immediate_or_pointer,
              Alloc_mode.For_assignments.from_lambda mode ),
          atomic,
          field,
          old_value,
          new_value ) ]
  | Patomic_fetch_add_field, [[atomic]; [field]; [i]] ->
    [Ternary (Atomic_int_arith (Field_index, Fetch_add), atomic, field, i)]
  | Patomic_add_field, [[atomic]; [field]; [i]] ->
    [Ternary (Atomic_int_arith (Field_index, Add), atomic, field, i)]
  | Patomic_sub_field, [[atomic]; [field]; [i]] ->
    [Ternary (Atomic_int_arith (Field_index, Sub), atomic, field, i)]
  | Patomic_land_field, [[atomic]; [field]; [i]] ->
    [Ternary (Atomic_int_arith (Field_index, And), atomic, field, i)]
  | Patomic_lor_field, [[atomic]; [field]; [i]] ->
    [Ternary (Atomic_int_arith (Field_index, Or), atomic, field, i)]
  | Patomic_lxor_field, [[atomic]; [field]; [i]] ->
    [Ternary (Atomic_int_arith (Field_index, Xor), atomic, field, i)]
  | Patomic_load_idx { layout }, [[ptr]; [idx]] ->
    let offset, field_kind =
      idx_atomic_offset_and_field_kind ~machine_width prim dbg layout ~idx
    in
    [Binary (Atomic_load (Byte_offset, field_kind), ptr, offset)]
  | Patomic_set_idx { layout; mode }, [[ptr]; [idx]; [new_value]] ->
    let offset, field_kind =
      idx_atomic_offset_and_field_kind ~machine_width prim dbg layout ~idx
    in
    [ Ternary
        ( Atomic_set
            ( Byte_offset,
              field_kind,
              Alloc_mode.For_assignments.from_lambda mode ),
          ptr,
          offset,
          new_value ) ]
  | Patomic_exchange_idx { layout; mode }, [[ptr]; [idx]; [new_value]] ->
    let offset, field_kind =
      idx_atomic_offset_and_field_kind ~machine_width prim dbg layout ~idx
    in
    [ Ternary
        ( Atomic_exchange
            ( Byte_offset,
              field_kind,
              Alloc_mode.For_assignments.from_lambda mode ),
          ptr,
          offset,
          new_value ) ]
  | ( Patomic_compare_exchange_idx { layout; mode },
      [[ptr]; [idx]; [comparison_value]; [new_value]] ) ->
    let offset, field_kind =
      idx_atomic_offset_and_field_kind ~machine_width prim dbg layout ~idx
    in
    [ Quaternary
        ( Atomic_compare_exchange
            { offset_units = Byte_offset;
              atomic_kind = field_kind;
              args_kind = field_kind;
              mode = Alloc_mode.For_assignments.from_lambda mode
            },
          ptr,
          offset,
          comparison_value,
          new_value ) ]
  | ( Patomic_compare_set_idx { layout; mode },
      [[ptr]; [idx]; [old_value]; [new_value]] ) ->
    let offset, field_kind =
      idx_atomic_offset_and_field_kind ~machine_width prim dbg layout ~idx
    in
    [ Quaternary
        ( Atomic_compare_and_set
            ( Byte_offset,
              field_kind,
              Alloc_mode.For_assignments.from_lambda mode ),
          ptr,
          offset,
          old_value,
          new_value ) ]
  | Patomic_fetch_add_idx, [[ptr]; [idx]; [i]] ->
    let offset, _ =
      idx_atomic_offset_and_field_kind ~machine_width prim dbg L.layout_int ~idx
    in
    [Ternary (Atomic_int_arith (Byte_offset, Fetch_add), ptr, offset, i)]
  | Patomic_add_idx, [[ptr]; [idx]; [i]] ->
    let offset, _ =
      idx_atomic_offset_and_field_kind ~machine_width prim dbg L.layout_int ~idx
    in
    [Ternary (Atomic_int_arith (Byte_offset, Add), ptr, offset, i)]
  | Patomic_sub_idx, [[ptr]; [idx]; [i]] ->
    let offset, _ =
      idx_atomic_offset_and_field_kind ~machine_width prim dbg L.layout_int ~idx
    in
    [Ternary (Atomic_int_arith (Byte_offset, Sub), ptr, offset, i)]
  | Patomic_land_idx, [[ptr]; [idx]; [i]] ->
    let offset, _ =
      idx_atomic_offset_and_field_kind ~machine_width prim dbg L.layout_int ~idx
    in
    [Ternary (Atomic_int_arith (Byte_offset, And), ptr, offset, i)]
  | Patomic_lor_idx, [[ptr]; [idx]; [i]] ->
    let offset, _ =
      idx_atomic_offset_and_field_kind ~machine_width prim dbg L.layout_int ~idx
    in
    [Ternary (Atomic_int_arith (Byte_offset, Or), ptr, offset, i)]
  | Patomic_lxor_idx, [[ptr]; [idx]; [i]] ->
    let offset, _ =
      idx_atomic_offset_and_field_kind ~machine_width prim dbg L.layout_int ~idx
    in
    [Ternary (Atomic_int_arith (Byte_offset, Xor), ptr, offset, i)]
  | Pcpu_relax, _ -> [Nullary Cpu_relax]
  | Pdls_get, _ -> [Nullary Dls_get]
  | Ptls_get, _ -> [Nullary Tls_get]
  | Pdomain_index, _ -> [Nullary Domain_index]
  | Pthread_self_id, _ -> [Nullary Thread_self_id]
  | Ppoll, _ -> [Nullary Poll]
  | Preinterpret_unboxed_int64_as_tagged_int63, [[i]] ->
    if not (Target_system.is_64_bit ())
    then
      Misc.fatal_error
        "Preinterpret_unboxed_int64_as_tagged_int63 can only be used on 64-bit \
         targets";
    [Unary (Reinterpret_64_bit_word Unboxed_int64_as_tagged_int63, i)]
  | Preinterpret_tagged_int63_as_unboxed_int64, [[i]] ->
    if not (Target_system.is_64_bit ())
    then
      Misc.fatal_error
        "Preinterpret_tagged_int63_as_unboxed_int64 can only be used on 64-bit \
         targets";
    [Unary (Reinterpret_64_bit_word Tagged_int63_as_unboxed_int64, i)]
  | Preinterpret_boxed_vector_as_tuple _, [[arg]]
  | Preinterpret_tuple_as_boxed_vector _, [[arg]]
  | Preinterpret_boxed_mask_as_tuple, [[arg]]
  | Preinterpret_tuple_as_boxed_mask, [[arg]] ->
    [Unary (Reinterpret_boxed_vector, arg)]
  | Ppeek layout, [[ptr]] ->
    let kind = standard_int_or_float_of_peek_or_poke layout in
    [Unary (Peek kind, ptr)]
  | Ppoke layout, [[ptr]; [new_value]] ->
    let kind = standard_int_or_float_of_peek_or_poke layout in
    [Binary (Poke kind, ptr, new_value)]
  | Pget_idx (layout, mut), [[ptr]; [idx]] ->
    convert_pget_indirect ~machine_width ~dbg prim layout mut ~ptr ~idx
  | Pget_ptr (layout, mut), [[ptr; idx]] ->
    convert_pget_indirect ~machine_width ~dbg prim layout mut ~ptr ~idx
  | Pget_ptr _, [([] | [_] | _ :: _ :: _ :: _)] ->
    Misc.fatal_errorf
      "Closure_convertion.convert_primitive: Expected unboxed product of \
       length 2 as first arg to ptr primitive %a (%a)"
      Printlambda.primitive prim H.print_list_of_lists_of_simple_or_prim args
  | Pset_idx (layout, mode), [[ptr]; [idx]; new_values] ->
    convert_pset_indirect ~machine_width ~dbg prim Into_block layout mode ~ptr
      ~idx ~new_values
  | Pset_ptr (layout, mode), [[ptr; idx]; new_values] ->
    convert_pset_indirect ~machine_width ~dbg prim Into_block_or_off_heap layout
      mode ~ptr ~idx ~new_values
  | Pset_ptr _, [([] | [_] | _ :: _ :: _ :: _); _] ->
    Misc.fatal_errorf
      "Closure_convertion.convert_primitive: Expected unboxed product of \
       length 2 as first arg to ptr primitive %a (%a)"
      Printlambda.primitive prim H.print_list_of_lists_of_simple_or_prim args
  | Pget_ext_ptr (layout, mut), [[idx]] ->
    convert_pget_indirect ~machine_width ~dbg prim layout mut ~ptr:null_base
      ~idx
  | Pset_ext_ptr (layout, mode), [[idx]; new_values] ->
    convert_pset_indirect ~machine_width ~dbg prim Into_block_or_off_heap layout
      mode ~ptr:null_base ~idx ~new_values
  | Pbox (layout, mode), [args] ->
    let mode =
      Alloc_mode.For_allocations.from_lambda mode ~current_alloc_region
        ~current_region
    in
    let shape : L.block_shape =
      Shape (block_shape_for_boxing ~prim_name:"Pbox" layout)
    in
    (* A boxed all-void product must be [Immutable] for the middle-end *)
    (* CR box: we default to [Mutable], but we should consider storing
       mutability information in the primitive and refining it from the type to
       get better code generation. For now, we don't, and instead choose to be
       entirely layout directed. *)
    let mutability =
      if List.is_empty args then Mutability.Immutable else Mutability.Mutable
    in
    convert_block_creation ~machine_width ~prim_name:"Pbox" Tag.Scannable.zero
      shape mutability mode args
  | Punbox layout, [[arg]] ->
    let shape = block_shape_for_boxing ~prim_name:"Punbox" layout in
    (* CR box: always [Mutable], see [Pbox] above. In this case, we may actually
       want to store a list of mutabilities to determine which fields should be
       read (im)mutably. *)
    let mut = Mutability.Mutable in
    convert_block_unboxing ~machine_width Tag.Scannable.zero shape mut arg
  | (Praise _ | Pccall _), _ ->
    Misc.fatal_errorf
      "Closure_conversion.convert_primitive: Primitive %a (%a) shouldn't be \
       here, either a bug in [Closure_conversion] or the wrong number of \
       arguments"
      Printlambda.primitive prim H.print_list_of_lists_of_simple_or_prim args
  | (Pprobe_is_enabled _ | Pmake_idx_field _ | Pmake_idx_mixed_field _), _ :: _
    ->
    Misc.fatal_errorf
      "Closure_conversion.convert_primitive: Wrong arity for nullary primitive \
       %a (%a)"
      Printlambda.primitive prim H.print_list_of_simple_or_prim
      (List.flatten args)
  | ( ( Pfield _ | Pnot | Pstringlength | Pbyteslength | Popaque _
      | Pduprecord _ | Parraylength _ | Pduparray _ | Pfloatfield _
      | Poffsetref _ | Pisint _ | Pisnull | Pint_as_pointer _ | Pbigarraydim _
      | Pobj_dup | Pobj_magic _ | Punbox_vector _ | Punbox_unit
      | Pbox_vector (_, _)
      | Punbox_mask | Pbox_mask _ | Punboxed_product_field _ | Pget_header _
      | Pufloatfield _ | Patomic_load_field _ | Patomic_load_mixed_field _
      | Pmixedfield _ | Preinterpret_unboxed_int64_as_tagged_int63
      | Preinterpret_tagged_int63_as_unboxed_int64
      | Preinterpret_boxed_vector_as_tuple _
      | Preinterpret_tuple_as_boxed_vector _ | Preinterpret_boxed_mask_as_tuple
      | Preinterpret_tuple_as_boxed_mask | Parray_element_size_in_bytes _
      | Pmake_idx_array _ | Pidx_deepen _ | Ppeek _ | Pmakelazyblock _
      | Pscalar (Unary _)
      | Pget_ptr _ | Pget_ext_ptr _ | Pbox _ | Punbox _ ),
      ([] | _ :: _ :: _ | [([] | _ :: _ :: _)]) ) ->
    Misc.fatal_errorf
      "Closure_conversion.convert_primitive: Wrong arity for unary primitive \
       %a (%a)"
      Printlambda.primitive prim H.print_list_of_lists_of_simple_or_prim args
  | ( ( Psetfield _ | Pstringrefu | Pbytesrefu | Pstringrefs | Pbytesrefs
      | Pstring_load_i8 _ | Pstring_load_i16 _ | Pstring_load_16 _
      | Pstring_load_32 _ | Pstring_load_f32 _ | Pstring_load_64 _
      | Pstring_load_vec _ | Pbytes_load_i8 _ | Pbytes_load_i16 _
      | Pstring_load_mask _ | Pbytes_load_16 _ | Pbytes_load_32 _
      | Pbytes_load_f32 _ | Pbytes_load_64 _ | Pbytes_load_vec _ | Pisout
      | Pfield_computed _ | Pbytes_load_mask _ | Psetfloatfield _
      | Psetufloatfield _ | Psetmixedfield _ | Pbigstring_load_i8 _
      | Pbigstring_load_i16 _ | Pbigstring_load_16 _ | Pbigstring_load_32 _
      | Pbigstring_load_f32 _ | Pbigstring_load_64 _ | Pbigstring_load_vec _
      | Pfloatarray_load_vec _ | Pint_array_load_vec _ | Pbigstring_load_mask _
      | Punboxed_float_array_load_vec _ | Punboxed_float32_array_load_vec _
      | Puntagged_int8_array_load_vec _ | Puntagged_int16_array_load_vec _
      | Punboxed_int32_array_load_vec _ | Punboxed_int64_array_load_vec _
      | Punboxed_nativeint_array_load_vec _
      | Parrayrefu
          ( ( Pgenarray_ref _ | Paddrarray_ref | Pgcignorableaddrarray_ref
            | Pintarray_ref | Pfloatarray_ref _ | Punboxedfloatarray_ref _
            | Punboxedoruntaggedintarray_ref _ | Punboxedvectorarray_ref _
            | Punboxedmaskarray_ref | Pgcscannableproductarray_ref _
            | Pgcignorableproductarray_ref _ | Punspecializedarray_ref _ ),
            _,
            _ )
      | Parrayrefs
          ( ( Pgenarray_ref _ | Paddrarray_ref | Pgcignorableaddrarray_ref
            | Pintarray_ref | Pfloatarray_ref _ | Punboxedfloatarray_ref _
            | Punboxedoruntaggedintarray_ref _ | Punboxedvectorarray_ref _
            | Punboxedmaskarray_ref | Pgcscannableproductarray_ref _
            | Pgcignorableproductarray_ref _ | Punspecializedarray_ref _ ),
            _,
            _ )
      | Patomic_load_field _ | Patomic_set_mixed_field _ | Ppoke _
      | Pphys_equal _
      | Pscalar (Binary _)
      | Patomic_load_idx _ | Pget_idx _ | Pset_ptr _ | Pset_ext_ptr _ ),
      ( []
      | [_]
      | _ :: _ :: _ :: _
      | [_; ([] | _ :: _ :: _)]
      | [([] | _ :: _ :: _); _] ) ) ->
    Misc.fatal_errorf
      "Closure_conversion.convert_primitive: Wrong arity for binary primitive \
       %a (%a)"
      Printlambda.primitive prim H.print_list_of_lists_of_simple_or_prim args
  | ( ( Psetfield_computed _ | Pbytessetu | Pbytessets
      | Parraysetu
          ( ( Pgenarray_set _ | Paddrarray_set _ | Pgcignorableaddrarray_set
            | Pintarray_set | Pfloatarray_set | Punboxedfloatarray_set _
            | Punboxedoruntaggedintarray_set _ | Punboxedvectorarray_set _
            | Punboxedmaskarray_set | Pgcscannableproductarray_set _
            | Pgcignorableproductarray_set _ | Punspecializedarray_set _ ),
            _ )
      | Parraysets
          ( ( Pgenarray_set _ | Paddrarray_set _ | Pgcignorableaddrarray_set
            | Pintarray_set | Pfloatarray_set | Punboxedfloatarray_set _
            | Punboxedoruntaggedintarray_set _ | Punboxedvectorarray_set _
            | Punboxedmaskarray_set | Pgcscannableproductarray_set _
            | Pgcignorableproductarray_set _ | Punspecializedarray_set _ ),
            _ )
      | Pbytes_set_8 _ | Pbytes_set_16 _ | Pbytes_set_32 _ | Pbytes_set_f32 _
      | Pbytes_set_64 _ | Pbytes_set_vec _ | Pbigstring_set_8 _
      | Pbytes_set_mask _ | Pbigstring_set_16 _ | Pbigstring_set_32 _
      | Pbigstring_set_f32 _ | Pbigstring_set_64 _ | Pbigstring_set_vec _
      | Pfloatarray_set_vec _ | Pbigstring_set_mask _ | Pint_array_set_vec _
      | Punboxed_float_array_set_vec _ | Punboxed_float32_array_set_vec _
      | Puntagged_int8_array_set_vec _ | Puntagged_int16_array_set_vec _
      | Punboxed_int32_array_set_vec _ | Punboxed_int64_array_set_vec _
      | Punboxed_nativeint_array_set_vec _ | Patomic_set_field _
      | Patomic_exchange_field _ | Patomic_fetch_add_field | Patomic_add_field
      | Patomic_sub_field | Patomic_land_field | Patomic_lxor_field
      | Patomic_lor_field | Patomic_exchange_idx _ | Patomic_fetch_add_idx
      | Patomic_add_idx | Patomic_sub_idx | Patomic_land_idx | Patomic_lxor_idx
      | Patomic_lor_idx | Patomic_set_idx _ | Pset_idx _ ),
      ( []
      | [_]
      | [_; _]
      | _ :: _ :: _ :: _ :: _
      | [_; _; ([] | _ :: _ :: _)]
      | [_; ([] | _ :: _ :: _); _]
      | [([] | _ :: _ :: _); _; _] ) ) ->
    Misc.fatal_errorf
      "Closure_conversion.convert_primitive: Wrong arity for ternary primitive \
       %a (%a)"
      Printlambda.primitive prim H.print_list_of_lists_of_simple_or_prim args
  | ( ( Patomic_compare_exchange_field _ | Patomic_compare_set_field _
      | Patomic_compare_exchange_idx _ | Patomic_compare_set_idx _ ),
      ( []
      | [_]
      | [_; _]
      | [_; _; _]
      | _ :: _ :: _ :: _ :: _ :: _
      | [_; _; _; ([] | _ :: _ :: _)]
      | [_; _; ([] | _ :: _ :: _); _]
      | [_; ([] | _ :: _ :: _); _; _]
      | [([] | _ :: _ :: _); _; _; _] ) ) ->
    Misc.fatal_errorf
      "Closure_conversion.convert_primitive: Wrong arity for quaternary \
       primitive %a (%a)"
      Printlambda.primitive prim H.print_list_of_lists_of_simple_or_prim args
  | ( ( Pignore | Psequand | Psequor | Pbytes_of_string | Pbytes_to_string
      | Parray_of_iarray | Parray_to_iarray | Pwith_stack
      | Pwith_stack_preemptible | Pperform | Pcontinue | Pdiscontinue
      | Pdiscontinue_with_backtrace | Preperform ),
      _ ) ->
    Misc.fatal_errorf
      "[%a] should have been removed by [Lambda_to_flambda.transform_primitive]"
      Printlambda.primitive prim
  | Pgetglobal _, _ | Pgetpredef _, _ ->
    Misc.fatal_errorf
      "[%a] should have been handled by [Closure_conversion.close_primitive]"
      Printlambda.primitive prim

module Acc = Closure_conversion_aux.Acc
module Expr_with_acc = Closure_conversion_aux.Expr_with_acc

let convert_and_bind acc ~big_endian exn_cont ~register_const0
    (prim : L.primitive) ~(args : Simple.t list list) (dbg : Debuginfo.t)
    ~current_alloc_region ~current_region ~current_ghost_region
    (cont : Acc.t -> Flambda.Named.t list -> Expr_with_acc.t) : Expr_with_acc.t
    =
  let machine_width = Acc.machine_width acc in
  let exprs =
    convert_lprim ~machine_width ~big_endian prim args dbg ~current_alloc_region
      ~current_region ~current_ghost_region
  in
  H.bind_recs acc exn_cont ~register_const0
    (H.maybe_create_unboxed_product exprs)
    dbg cont
