(******************************************************************************
 *                                  OxCaml                                    *
 *                          Simon Spies, Jane Street                          *
 * -------------------------------------------------------------------------- *
 *                               MIT License                                  *
 *                                                                            *
 * Copyright (c) 2026 Jane Street Group LLC                                   *
 * opensource-contacts@janestreet.com                                         *
 *                                                                            *
 * Permission is hereby granted, free of charge, to any person obtaining a    *
 * copy of this software and associated documentation files (the "Software"), *
 * to deal in the Software without restriction, including without limitation  *
 * the rights to use, copy, modify, merge, publish, distribute, sublicense,   *
 * and/or sell copies of the Software, and to permit persons to whom the      *
 * Software is furnished to do so, subject to the following conditions:       *
 *                                                                            *
 * The above copyright notice and this permission notice shall be included    *
 * in all copies or substantial portions of the Software.                     *
 *                                                                            *
 * THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR *
 * IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,   *
 * FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL    *
 * THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER *
 * LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING    *
 * FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER        *
 * DEALINGS IN THE SOFTWARE.                                                  *
 ******************************************************************************)

(* The laws data of a unit, see [Laws_data]. The laws are found by a walk of
   the unit, which roots their paths at the unit. Their syntax is then
   written with the global modules that they refer to replaced by aliases. *)

open Types
module String = Misc.Stdlib.String

(* Kinds, without locations *)
module Jkind = struct
  open Parsetree

  let mk pjka_desc = { pjka_desc; pjka_loc = Location.none }
  let default = mk Pjk_default

  let abbreviation name =
    mk (Pjk_abbreviation (Location.mknoloc (Longident.Lident name)))

  let mod_ k modes = mk (Pjk_mod (k, List.map Location.mknoloc modes))
  let product ks = mk (Pjk_product ks)
end

(* Laws and scopes *)

(* The paths that the idents of a context stand for *)
type paths = Path.t Ident.Map.t

let rec reroot (paths : paths) (p : Path.t) : Path.t =
  match p with
  | Pident id -> Option.value (Ident.Map.find_opt id paths) ~default:p
  | Pdot (q, s) -> Pdot (reroot paths q, s)
  | Papply (f, arg) -> Papply (reroot paths f, reroot paths arg)
  | Pextra_ty (q, extra) -> Pextra_ty (reroot paths q, extra)

type law = {
  l_name : string;
  (* The modules of the law in its scope. *)
  l_modules : string list;
  l_loc : Location.t;
  (* The scopes of the law, outermost first. *)
  l_frames : frame list;
  l_params : Typedtree.law_param list;
  l_assumptions : Typedtree.expression list;
  l_conclusion : Typedtree.expression;
  (* The paths of the idents of the law, in types *)
  l_paths : paths;
}

(* An applicative functor with laws: a scope. In types, its parameters are
   its fields, and its result is its application [F (X1) ... (Xn)]. In
   values, its parameters are the fields of the module [M] of its choices,
   and its result is the module [I]. *)
and frame = {
  (* The modules of the functor in the enclosing scope, ending with the
     functor. *)
  f_modules : string list;
  f_loc : Location.t;
  f_functor : Path.t;
  f_params : (Ident.t * Typedtree.module_type) list;
  (* The paths of the idents of the parameters, in types *)
  f_paths : paths;
  f_application : Path.t;
  f_choices : Ident.t;
  f_instance : Ident.t;
}

type item = Law of law | Scope of frame * item list

let rec laws_of_items items =
  List.concat_map
    (function Law law -> [ law ] | Scope (_, items) -> laws_of_items items)
    items

let rec frames_of_items items =
  List.concat_map
    (function
      | Law _ -> [] | Scope (frame, items) -> frame :: frames_of_items items)
    items

let error ~loc fmt = Location.raise_errorf ~loc fmt

let fresh used base =
  let rec loop i =
    let name = if i = 0 then base else base ^ "_" ^ Int.to_string i in
    if String.Set.mem name !used then loop (i + 1)
    else (
      used := String.Set.add name !used;
      name)
  in
  loop 0

(* The laws of a unit *)

(* The laws of a unit are the ones written in it. The laws of a module
   that the unit refers to, applies or unpacks are recorded where they
   are written, and the ones of a functor are recorded in its scope rather
   than at each application. *)

(* The walk of a unit. [path] below is the path of the current module. *)
type context = {
  (* The unit bound to its interface, to check that the laws refer to
     exported items only. *)
  exported : Env.t;
  paths : paths;
  (* The module path from the scope. *)
  relative : string list;
  (* The module path, for messages. *)
  display : string list;
  (* The enclosing scopes, innermost first. *)
  frames : frame list;
}

let add_items paths prefix sg =
  List.fold_left
    (fun paths item ->
      let id = signature_item_id item in
      Ident.Map.add id (Path.Pdot (prefix, Ident.name id)) paths)
    paths sg

let enter ctx name =
  {
    ctx with
    relative = ctx.relative @ [ name ];
    display = ctx.display @ [ name ];
  }

(* CR sspies: The laws and the types of their parameters come from the
   implementation, while the generated file is compiled against the
   interface. A law whose types are more general than the interface, for
   example over the ['a : value_or_null] of an inferred [let f x = x]
   exported as [val f : 'a -> 'a], gives a laws file that does not
   compile. *)

(* A law may refer to exported items only. The items are looked up through
   the unit, in an environment that binds the unit to its interface. *)
(* CR sspies: The check belongs in typing, next to the other errors about
   laws, so that Merlin and [-stop-after typing] report it. It needs the
   paths of the law rooted at the unit, which only this walk computes. *)
let check_exported ctx ~loc display (ld : law_declaration) =
  let check what find p =
    let p = reroot ctx.paths p in
    match find p ctx.exported with
    | _ -> ()
    | exception Not_found ->
        error ~loc
          "@[The law %a refers to the %s %a,@ which the interface of the unit \
           does not export.@]"
          Misc.Style.inline_code display what
          (Misc.Style.as_inline_code Printtyp.Doc.path)
          p
  in
  List.iter
    (fun ((Value : Spec.namespace), p) -> check "value" Env.find_value p)
    (List.concat_map Spec.paths (ld.law_conclusion :: ld.law_assumptions));
  with_type_mark (fun mark ->
      let it =
        {
          (Btype.type_iterators mark) with
          it_path = check "type" Env.find_type;
        }
      in
      List.iter (fun (_, ty) -> it.it_type_expr it ty) ld.law_params)

let law ctx (ld : Typedtree.law_declaration) =
  let name = Ident.name ld.law_id in
  let display = String.concat "." (ctx.display @ [ name ]) in
  check_exported ctx ~loc:ld.law_loc display ld.law_law;
  {
    l_name = name;
    l_modules = ctx.relative;
    l_loc = ld.law_loc;
    l_frames = List.rev ctx.frames;
    l_params = ld.law_params;
    l_assumptions = List.map Translspec.typedtree ld.law_assumptions;
    l_conclusion = Translspec.typedtree ld.law_conclusion;
    l_paths = ctx.paths;
  }

let rec walk_structure ctx ~path (str : Typedtree.structure) =
  let ctx = { ctx with paths = add_items ctx.paths path str.str_type } in
  List.concat_map (walk_structure_item ctx ~path) str.str_items

and walk_structure_item ctx ~path (item : Typedtree.structure_item) =
  match item.str_desc with
  | Tstr_law ld -> [ Law (law ctx ld) ]
  | Tstr_module mb -> walk_module_binding ctx ~path mb
  | Tstr_recmodule mbs -> List.concat_map (walk_module_binding ctx ~path) mbs
  | Tstr_include { incl_kind = Tincl_structure; incl_mod; _ } ->
      walk_module_expr ctx ~path incl_mod
  | Tstr_include { incl_kind = Tincl_functor _ | Tincl_gen_functor _; _ }
  | Tstr_eval _ | Tstr_value _ | Tstr_primitive _ | Tstr_type _ | Tstr_typext _
  | Tstr_exception _ | Tstr_modtype _ | Tstr_open _ | Tstr_class _
  | Tstr_class_type _ | Tstr_attribute _ | Tstr_jkind _ ->
      []

and walk_module_binding ctx ~path (mb : Typedtree.module_binding) =
  match mb.mb_id with
  | None -> []
  | Some id ->
      let name = Ident.name id in
      walk_module_expr (enter ctx name)
        ~path:(Path.Pdot (path, name))
        mb.mb_expr

(* A constraint keeps the laws of the structure, also the ones that its
   signature hides. *)
and walk_module_expr ctx ~path (me : Typedtree.module_expr) =
  match me.mod_desc with
  | Tmod_structure str -> walk_structure ctx ~path str
  | Tmod_constraint (me, _, _, _) -> walk_module_expr ctx ~path me
  | Tmod_functor _ -> walk_functor ctx ~path me
  | Tmod_ident _ | Tmod_apply _ | Tmod_apply_unit _ | Tmod_unpack _ -> []

(* An applicative functor, maybe with several parameters, is a scope.
   Generative functors have no laws, see [Typemod]. *)
and walk_functor ctx ~path (me : Typedtree.module_expr) =
  let rec parameters acc (me : Typedtree.module_expr) =
    match me.mod_desc with
    | Tmod_functor (Named (id, _, mty, _), body, _) ->
        parameters ((id, mty) :: acc) body
    | Tmod_functor (Unit, _, _) -> None
    | Tmod_ident _ | Tmod_structure _ | Tmod_apply _ | Tmod_apply_unit _
    | Tmod_constraint _ | Tmod_unpack _ ->
        Some (List.rev acc, me)
  in
  match parameters [] me with
  | None -> []
  | Some (params, body) -> (
      let ctx, frame = scope ctx ~path ~loc:me.mod_loc params in
      match walk_module_expr ctx ~path:frame.f_application body with
      | [] -> []
      | items -> [ Scope (frame, items) ])

(* A parameter with the name of a parameter of an enclosing functor, which
   is a field of an enclosing choice module, is renamed. *)
and scope ctx ~path ~loc params =
  let used =
    ref
      (String.Set.of_list
         (List.concat_map
            (fun frame ->
              List.map (fun (id, _) -> Ident.name id) frame.f_params)
            ctx.frames))
  in
  let ctx, params =
    List.fold_left_map
      (fun ctx (id, (mty : Typedtree.module_type)) ->
        let id =
          match id with Some id -> id | None -> Ident.create_local "Arg"
        in
        let name = fresh used (Ident.name id) in
        let field =
          if String.equal name (Ident.name id) then id
          else Ident.create_local name
        in
        let exported =
          Env.add_module ~arg:true field Mp_present mty.mty_type ctx.exported
        in
        let paths = Ident.Map.add id (Path.Pident field) ctx.paths in
        ({ ctx with exported; paths }, (field, mty)))
      ctx params
  in
  let depth = List.length ctx.frames in
  let numbered name = if depth = 0 then name else name ^ Int.to_string depth in
  let frame =
    {
      f_modules = ctx.relative;
      f_loc = loc;
      f_functor = path;
      f_params = params;
      f_paths = ctx.paths;
      f_application =
        List.fold_left
          (fun f (field, _) -> Path.Papply (f, Pident field))
          path params;
      f_choices = Ident.create_local (numbered "M");
      f_instance = Ident.create_local (numbered "I");
    }
  in
  ({ ctx with relative = []; frames = frame :: ctx.frames }, frame)

(* Paths *)

(* The paths of the laws are rooted at the unit: the items of the unit are
   qualified by the unit. *)

(* In a scope, the items of the result of the functor are qualified by its
   application to its parameters. In the clauses, which are values, the
   application is the instance [I] of the scope and the parameters are the
   fields of the module [M] of its choices. *)
let rec in_scope frames (p : Path.t) : Path.t =
  match List.find_opt (fun f -> Path.same f.f_application p) frames with
  | Some frame -> Pident frame.f_instance
  | None -> (
      match p with
      | Pident id -> (
          let is_param f =
            List.exists (fun (field, _) -> Ident.same field id) f.f_params
          in
          match List.find_opt is_param frames with
          | Some frame -> Pdot (Pident frame.f_choices, Ident.name id)
          | None -> p)
      | Pdot (q, s) -> Pdot (in_scope frames q, s)
      | Papply (f, arg) -> Papply (in_scope frames f, in_scope frames arg)
      | Pextra_ty (q, extra) -> Pextra_ty (in_scope frames q, extra))

(* [t#] is the constructor ["t#"], see [Parser.unboxed_type]. *)
let lident : Path.t -> Longident.t = function
  | Pextra_ty (Pident id, Punboxed_ty) -> Lident (Ident.name id ^ "#")
  | Pextra_ty (Pdot (q, name), Punboxed_ty) ->
      Untypeast.lident_of_path (Pdot (q, name ^ "#"))
  | p -> Untypeast.lident_of_path p

(* The syntax of typed trees, with the paths written by [print] *)

let mapper print =
  {
    Untypeast.default_mapper with
    ident = (fun _ path lid -> { lid with txt = print path });
  }

let core_type print cty =
  let m = mapper print in
  m.typ m cty

let module_type print mty =
  let m = mapper print in
  m.module_type m mty

let expression print e =
  let m = mapper print in
  m.expr m e

let law_print print law p = print (reroot law.l_paths p)

let clause_print print law p =
  print (in_scope law.l_frames (reroot law.l_paths p))

(* Kinds *)

(* Kinds are converted through their outcome trees, which is how the
   compiler prints them. Not every outcome tree is a kind that can be
   written in a source file; [Unsupported] names the construct that cannot
   be. *)
module Jkind_of_outcometree = struct
  open Outcometree

  exception Unsupported of string

  let unsupported what = raise (Unsupported what)

  let rec jkind : out_jkind -> Parsetree.jkind_annotation = function
    | Ojkind_const const -> jkind_const const
    | Ojkind_product ks -> Jkind.product (List.map jkind ks)
    | Ojkind_var _ -> unsupported "a kind variable"
    | Ojkind_addressable _ -> unsupported "an addressable kind"
    | Ojkind_box _ -> unsupported "a boxed kind"

  and jkind_const : out_jkind_const -> Parsetree.jkind_annotation = function
    | Ojkind_const_default -> Jkind.default
    | Ojkind_const_abbreviation (name, []) -> Jkind.abbreviation name
    | Ojkind_const_abbreviation (_, _ :: _) -> unsupported "a kind with axes"
    | Ojkind_const_mod (Some base, ms) ->
        Jkind.mod_ (jkind_const base) (List.map (fun m -> Parsetree.Pmode m) ms)
    | Ojkind_const_mod (None, _) -> unsupported "a mod kind without a base"
    | Ojkind_const_with _ -> unsupported "a kind with a with-bound"
    | Ojkind_const_kind_of _ -> unsupported "the kind of a type"
    | Ojkind_const_product consts -> Jkind.product (List.map jkind_const consts)
end

let printable_jkind ~loc name ty =
  match Out_type.tree_of_type_jkind ty with
  | None -> None
  | Some tree -> (
      try Some (Jkind_of_outcometree.jkind tree)
      with Jkind_of_outcometree.Unsupported construct ->
        error ~loc
          "@[The kind of %a@ cannot be written in the laws data:@ it contains \
           %s.@]"
          Misc.Style.inline_code ("'" ^ name) construct)

(* The type variables of the parameters of a law, with their kinds *)
let type_variables law =
  List.concat_map
    (fun (p : Typedtree.law_param) ->
      Typemod.law_type_variables p.lp_type.ctyp_type)
    law.l_params
  |> List.fold_left
       (fun vars (name, ty, _) ->
         if List.mem_assoc name vars then vars else (name, ty) :: vars)
       []
  |> List.rev_map (fun (name, ty) ->
      (name, printable_jkind ~loc:law.l_loc name ty))

let params print law =
  List.map
    (fun (p : Typedtree.law_param) ->
      (Ident.name p.lp_id, core_type (law_print print law) p.lp_type))
    law.l_params

let clause print law (e : Typedtree.expression) : Laws_data.clause =
  {
    clause_expr = expression (clause_print print law) e;
    clause_loc = e.exp_loc;
  }

let frame_parameters print frame =
  List.map
    (fun (id, mty) ->
      let print p = print (reroot frame.f_paths p) in
      (Ident.name id, module_type print mty))
    frame.f_params

(* Aliases *)

(* The global modules and the unit that the laws refer to. The syntax is
   built once with a [print] that records them. *)
let global_roots ~unit items =
  let roots = ref Ident.Set.empty in
  let print p =
    List.iter
      (fun id ->
        if Ident.is_global id || Ident.same id unit then
          roots := Ident.Set.add id !roots)
      (Path.heads p);
    lident p
  in
  List.iter
    (fun law ->
      ignore (params print law);
      List.iter
        (fun e -> ignore (clause print law e))
        (law.l_conclusion :: law.l_assumptions);
      List.iter
        (fun frame -> ignore (print (in_scope law.l_frames frame.f_functor)))
        law.l_frames)
    (laws_of_items items);
  List.iter
    (fun frame -> ignore (frame_parameters print frame))
    (frames_of_items items);
  Ident.Set.elements !roots

(* The aliases of the roots are fresh among the roots and the parameters
   of functors. *)
let aliases ~unit items =
  let params =
    List.concat_map
      (fun frame -> List.map (fun (id, _) -> Ident.name id) frame.f_params)
      (frames_of_items items)
  in
  let roots = global_roots ~unit items in
  let used = ref (String.Set.of_list (List.map Ident.name roots @ params)) in
  List.map
    (fun id ->
      (id, Ident.create_persistent (fresh used ("Laws_gen_" ^ Ident.name id))))
    roots

(* The laws data *)

let law_data print law : Laws_data.law =
  {
    law_name = law.l_name;
    law_modules = law.l_modules;
    law_loc = law.l_loc;
    law_type_variables = type_variables law;
    law_params = params print law;
    law_assumptions = List.map (clause print law) law.l_assumptions;
    law_conclusion = clause print law law.l_conclusion;
  }

(* [frames] are the enclosing scopes, innermost first. *)
let rec item_data print frames = function
  | Law law -> Laws_data.Law (law_data print law)
  | Scope (frame, items) ->
      Laws_data.Scope
        {
          scope_modules = frame.f_modules;
          scope_loc = frame.f_loc;
          scope_functor = print (in_scope frames frame.f_functor);
          scope_params = frame_parameters print frame;
          scope_choices = Ident.name frame.f_choices;
          scope_instance = Ident.name frame.f_instance;
          scope_items = List.map (item_data print (frame :: frames)) items;
        }

let generate_laws ~unit (impl : Typedtree.implementation) =
  let str = impl.structure in
  (* The unit is a local ident, bound to its interface in the environment
     of [check_exported]; the laws refer to it through an alias with its
     name. *)
  let unit =
    Ident.create_local
      (Compilation_unit.Name.to_string (Compilation_unit.name unit))
  in
  let exported =
    Env.add_module unit Mp_present (Mty_signature impl.signature)
      str.str_final_env
  in
  let ctx =
    {
      exported;
      paths = Ident.Map.empty;
      relative = [];
      display = [];
      frames = [];
    }
  in
  let items = walk_structure ctx ~path:(Path.Pident unit) str in
  let aliases = aliases ~unit items in
  let alias_paths =
    List.fold_left
      (fun paths (id, alias) -> Ident.Map.add id (Path.Pident alias) paths)
      Ident.Map.empty aliases
  in
  let print p = lident (reroot alias_paths p) in
  Laws_data.of_laws
    {
      unit_name = Ident.name unit;
      aliases =
        List.map
          (fun (root, alias) -> (Ident.name alias, Ident.name root))
          aliases;
      items = List.map (item_data print []) items;
    }

let generate ~unit impl =
  if !Clflags.allow_laws then generate_laws ~unit impl else Laws_data.none
