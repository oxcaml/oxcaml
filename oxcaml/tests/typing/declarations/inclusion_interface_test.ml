(* Inclusion checks, and the reports of their errors, in states that source
   programs don't reach, through the interfaces of [Includecore], [Includemod],
   [Includemod_errorprinter] and [Env]. *)

open Types

let () = ignore Printtyp.type_expr

let print_exn exn =
  match Location.error_of_exn exn with
  | Some (`Ok err) -> Format.printf "%a@." Location.print_report err
  | Some `Already_displayed | None ->
    Format.printf "Exception %s@." (Printexc.to_string exn)

let typecheck src =
  let lexbuf = Lexing.from_string src in
  Location.init lexbuf "test.ml";
  let str = Parse.implementation lexbuf in
  let _, sg, _, _, _, env =
    Typemod.type_structure (Lazy.force Env.initial) str
  in
  sg, env

let value name sg =
  List.find_map
    (function
      | Sig_value (id, vd, _) when Ident.name id = name -> Some vd | _ -> None)
    sg
  |> Option.get

let modtype_signature name sg =
  List.find_map
    (function
      | Sig_modtype (id, { mtd_type = Some (Mty_signature sg); _ }, _)
        when Ident.name id = name ->
        Some sg
      | _ -> None)
    sg
  |> Option.get

let loc_at line =
  let pos =
    { Lexing.pos_fname = "test.ml"; pos_lnum = line; pos_bol = 0; pos_cnum = 0 }
  in
  { Location.loc_start = pos; loc_end = pos; loc_ghost = false }

(* The coercion of a primitive to a value records the location of the
   declaration from the current unit, preferring the primitive, and otherwise
   the location of the inclusion check. *)
let () =
  let sg, env =
    typecheck
      "module type S = sig\n\
      \  external f : int -> int = \"%identity\"\n\
      \  val g : int -> int\n\
       end"
  in
  let sg = modtype_signature "S" sg in
  let prim = value "f" sg and v = value "g" sg in
  let prim = { prim with val_loc = loc_at 1 }
  and v = { v with val_loc = loc_at 2 } in
  let inclusion_loc = loc_at 3 in
  let print_location name prim v =
    let where =
      match
        Includecore.value_descriptions ~loc:inclusion_loc env "f" ~mmodes:All
          ~self_check:false prim Subst.identity v
      with
      | Tcoerce_primitive { pc_loc; _ } ->
        if pc_loc = prim.val_loc
        then "the primitive"
        else if pc_loc = v.val_loc
        then "the value"
        else if pc_loc = inclusion_loc
        then "the inclusion check"
        else "elsewhere"
      | _ -> "not a primitive coercion"
    in
    Format.printf "%s: %s@." name where
  in
  let unit name =
    Unit_info.make_dummy ~input_name:name
      (Compilation_unit.create Compilation_unit.Prefix.empty
         (Compilation_unit.Name.of_string name))
  in
  let from name = Shape.Uid.mk ~current_unit:(Some (unit name)) in
  let internal = Shape.Uid.internal_not_actually_unique in
  print_location "no current unit"
    { prim with val_uid = from "Test" }
    { v with val_uid = from "Test" };
  Env.set_current_unit (unit "Test");
  print_location "primitive from the current unit"
    { prim with val_uid = from "Test" }
    { v with val_uid = from "Test" };
  print_location "value from the current unit"
    { prim with val_uid = from "Other" }
    { v with val_uid = from "Test" };
  print_location "primitive with an internal uid"
    { prim with val_uid = internal }
    { v with val_uid = from "Other" }

(* With the same inferred modalities on both sides, the modes of the children of
   related parents are related, and otherwise are left to the checks of the
   children. *)
let () =
  let sg, _ = typecheck "let x = 1" in
  let moda = (value "x" sg).val_modalities in
  Format.printf "inferred modalities: %b@."
    (Option.is_none (Mode.Modality.to_const_opt moda));
  let open Mode.With_regionality in
  let children name m0 m1 =
    let modes : Includecore.mmodes =
      Specific ((disallow_right m0, None), disallow_left m1)
    in
    match
      Includecore.child_modes_with_modalities "x" ~modalities:(moda, moda) modes
    with
    | Ok All -> Format.printf "%s: all children included@." name
    | Ok (Specific _) -> Format.printf "%s: children checked@." name
    | Error _ -> Format.printf "%s: modalities not included@." name
  in
  children "min below max" min max;
  children "max not below min" max min

(* A mismatch of modalities between value descriptions. *)
let () =
  let sg, env =
    typecheck
      "module type S = sig val f : unit -> unit end\n\
       module type T = sig val f : unit -> unit @@ portable end"
  in
  let vd1 = value "f" (modtype_signature "S" sg)
  and vd2 = value "f" (modtype_signature "T" sg) in
  match
    Includecore.value_descriptions ~loc:Location.none env "f" ~mmodes:All
      ~self_check:false vd1 Subst.identity vd2
  with
  | _ -> Format.printf "included@."
  | exception Includecore.Dont_match err ->
    Format.printf "@[%a@]@."
      (fun ppf err ->
        Format_doc.compat
          (Includecore.report_value_mismatch ~pp:(Location.none, Unknown)
             "the first" "the second" env)
          ppf err)
      err

(* With [-ikinds-debug], a failure of a mode crossing check is reported as found
   by ikinds (rather than by checking the kinds again, which can only happen in
   the compiler where ikinds are stricter), here for the kind of an abstract
   type in an expected signature. The debugging output is discarded: it is not
   part of this test. *)
let () =
  let sg, env =
    typecheck
      "type r = { mutable x : int }\n\
       module type S = sig type t : immutable_data end\n\
       module type T = sig type t = r end"
  in
  let decl name sg =
    List.find_map
      (function
        | Sig_type (id, decl, _, _) when Ident.name id = name -> Some (id, decl)
        | _ -> None)
      sg
    |> Option.get
  in
  let id, decl2 = decl "t" (modtype_signature "S" sg) in
  let _, decl1 = decl "t" (modtype_signature "T" sg) in
  let err_out = Format.pp_get_formatter_out_functions Format.err_formatter () in
  let mismatch =
    Fun.protect
      ~finally:(fun () ->
        Clflags.ikinds_debug := false;
        Format.pp_print_flush Format.err_formatter ();
        Format.pp_set_formatter_out_functions Format.err_formatter err_out)
      (fun () ->
        Format.pp_set_formatter_out_functions Format.err_formatter
          { err_out with out_string = (fun _ _ _ -> ()); out_flush = ignore };
        Clflags.ikinds_debug := true;
        Includecore.type_declarations ~loc:Location.none env ~mark:false "t"
          decl1 (Path.Pident id) decl2)
  in
  match mismatch with
  | None -> Format.printf "included@."
  | Some err ->
    Format.printf "@[%a@]@."
      (Format_doc.compat
         (Includecore.report_type_mismatch "the first" "the second"
            "declaration" env))
      err

(* Items hidden by an [open] are part of the signature that [type_structure]
   returns (they are removed when simplifying it). As an expected signature,
   such a signature isn't included in itself: its hidden items are never paired
   with those of the actual signature, and so are reported as missing.
   CR-someday: either skip hidden items of the expected signature when pairing
   items, or don't count them in [Includemod.signatures]. *)
let () =
  let sg, env = typecheck "open struct let y = 1 end let x = y" in
  match
    Includemod.check_implementation env ~modes:Includemod.modes_toplevel sg sg
  with
  | () -> Format.printf "included@."
  | exception exn -> print_exn exn

(* Looking up a type in the application of a functor to a module that doesn't
   match its parameter, without reporting errors, fails. *)
let () =
  let _, env =
    typecheck
      "module F (X : sig type t end) = struct type u = X.t end\n\
       module A = struct end\n\
       module B = struct type t = int end"
  in
  let lid arg =
    let open Longident in
    let mk = Location.mknoloc in
    Ldot (mk (Lapply (mk (Lident "F"), mk (Lident arg))), mk "u")
  in
  List.iter
    (fun arg ->
      match Env.find_type_by_name (lid arg) env with
      | _ -> Format.printf "F(%s).u: found@." arg
      | exception Not_found -> Format.printf "F(%s).u: not found@." arg)
    ["A"; "B"]

(* Explaining a mismatch of functor parameters whose parameters all match lists
   every parameter as matching. *)
let () =
  let sg, env =
    typecheck "module type F = functor (X : sig end) (Y : sig end) -> sig end"
  in
  let mty =
    List.find_map
      (function
        | Sig_modtype (_, { mtd_type = Some mty; _ }, _) -> Some mty | _ -> None)
      sg
    |> Option.get
  in
  match mty with
  | Mty_functor (x, Mty_functor (y, res, _, _), _, _) ->
    let params : Includemod.Error.functor_params_info =
      { params = [x; y]; res }
    in
    let err : Includemod.Error.all =
      In_Module_type
        { got = mty;
          expected = mty;
          modes = All;
          symptom =
            Functor
              (Params
                 { got = params; expected = params; symptom = Incompatible })
        }
    in
    Format.printf "@[%a@]@."
      (Format_doc.compat Includemod_errorprinter.err_msgs)
      (env, err)
  | _ -> assert false

(* Expanding an alias to a module that isn't in the environment. *)
let () =
  let _, env = typecheck "" in
  match
    Includemod.expand_module_alias ~strengthen:false env
      (Path.Pident (Ident.create_local "Missing"))
  with
  | _ -> Format.printf "expanded@."
  | exception exn -> print_exn exn

(* Explaining a coercion between first-class modules whose path to the first
   change doesn't match the module type: here the coercion permutes the
   components of a submodule at position 0, which is a value. *)
let () =
  let sg, env = typecheck "let a = 1" in
  let structure pos_cc_list =
    Typedtree.Tcoerce_structure
      { input_repr = [||]; output_repr = [||]; pos_cc_list; id_pos_list = [] }
  in
  let c =
    structure [0, structure [1, Typedtree.Tcoerce_none; 0, Tcoerce_none]]
  in
  Format.printf "%a@." Format_doc.Doc.format
    (Includemod_errorprinter.coercion_in_package_subtype env (Mty_signature sg)
       c)
