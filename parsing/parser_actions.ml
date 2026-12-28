(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*             Xavier Leroy, projet Cristal, INRIA Rocquencourt           *)
(*                        The OxCaml developers                           *)
(*                                                                        *)
(*   Copyright 1996 Institut National de Recherche en Informatique et     *)
(*     en Automatique.                                                    *)
(*   Copyright 2026 Jane Street Group LLC                                 *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

(* Building parsetrees.

   These functions come from the semantic actions of the Menhir grammar in
   [parser.mly], so that both parsers build the same parsetrees. They take
   locations as pairs of positions. Those that detect an error raise
   [Syntaxerr.Error]: [Parser_state.protect] is what makes them
   recoverable. *)

[@@@ocaml.warning "-60"] module Str = Ast_helper.Str (* For ocamldep *)
[@@@ocaml.warning "+60"]

open Asttypes
open Longident
open Parsetree
open Ast_helper
open Docstrings
open Docstrings.WithMenhir
open Parser_types

let mkloc = Location.mkloc
let mknoloc = Location.mknoloc

let make_loc (startpos, endpos) = {
  Location.loc_start = startpos;
  Location.loc_end = endpos;
  Location.loc_ghost = false;
}

let ghost_loc (startpos, endpos) = {
  Location.loc_start = startpos;
  Location.loc_end = endpos;
  Location.loc_ghost = true;
}

let mktyp ~loc ?attrs d = Typ.mk ~loc:(make_loc loc) ?attrs d
let mkpat ~loc ?attrs d = Pat.mk ~loc:(make_loc loc) ?attrs d
let mkexp ~loc ?attrs d = Exp.mk ~loc:(make_loc loc) ?attrs d
let mkmty ~loc ?attrs d = Mty.mk ~loc:(make_loc loc) ?attrs d
let mksig ~loc d = Sig.mk ~loc:(make_loc loc) d
let mkmod ~loc ?attrs d = Mod.mk ~loc:(make_loc loc) ?attrs d
let mkstr ~loc d = Str.mk ~loc:(make_loc loc) d
let mkclass ~loc ?attrs d = Cl.mk ~loc:(make_loc loc) ?attrs d
let mkcty ~loc ?attrs d = Cty.mk ~loc:(make_loc loc) ?attrs d
let mkconst ~loc c = Const.mk ~loc:(make_loc loc) c

let pstr_typext (te, ext) =
  (Pstr_typext te, ext)
let pstr_primitive (vd, ext) =
  (Pstr_primitive vd, ext)
let pstr_type ((nr, ext), tys) =
  (Pstr_type (nr, tys), ext)
let pstr_exception (te, ext) =
  (Pstr_exception te, ext)
let pstr_recmodule (ext, bindings) =
  (Pstr_recmodule bindings, ext)

let psig_typext (te, ext) =
  (Psig_typext te, ext)
let psig_value (vd, ext) =
  (Psig_value vd, ext)
let psig_type ((nr, ext), tys) =
  (Psig_type (nr, tys), ext)
let psig_typesubst ((_nr, ext), tys) =
  (Psig_typesubst tys, ext)
let psig_exception (te, ext) =
  (Psig_exception te, ext)

let mkctf ~loc ?attrs ?docs d =
  Ctf.mk ~loc:(make_loc loc) ?attrs ?docs d
let mkcf ~loc ?attrs ?docs d =
  Cf.mk ~loc:(make_loc loc) ?attrs ?docs d

let mkrhs rhs loc = mkloc rhs (make_loc loc)
let ghrhs rhs loc = mkloc rhs (ghost_loc loc)

let ldot lid lid_loc name loc = Ldot (mkrhs lid lid_loc, mkrhs name loc)

let push_loc x acc =
  if x.Location.loc_ghost
  then acc
  else x :: acc

(* A hole that stands for something missing after an error has a ghost
   location, and keeps one. *)
let reloc_pat ~loc x =
  let ppat_loc =
    match x.ppat_desc with
    | Ppat_any when x.ppat_loc.loc_ghost -> ghost_loc loc
    | _ -> make_loc loc
  in
  { x with ppat_loc; ppat_loc_stack = push_loc x.ppat_loc x.ppat_loc_stack }
let reloc_exp ~loc x =
  let pexp_loc =
    match x.pexp_desc with
    | Pexp_hole when x.pexp_loc.loc_ghost -> ghost_loc loc
    | _ -> make_loc loc
  in
  { x with pexp_loc; pexp_loc_stack = push_loc x.pexp_loc x.pexp_loc_stack }

let mkexpvar ~loc (name : string) =
  mkexp ~loc (Pexp_ident(mkrhs (Lident name) loc))

let mkoperator =
  mkexpvar

let mkpatvar ~loc name =
  mkpat ~loc (Ppat_var (mkrhs name loc))

(*
  See ./location.mli for when to use a ghost location or not.

  Every grammar rule that generates an element with a location must
  make at most one non-ghost element, the topmost one.
*)
let ghexp ~loc ?attrs d = Exp.mk ~loc:(ghost_loc loc) ?attrs d
let ghpat ~loc ?attrs d = Pat.mk ~loc:(ghost_loc loc) ?attrs d
let ghtyp ~loc ?attrs d = Typ.mk ~loc:(ghost_loc loc) ?attrs d
let ghloc ~loc d = { txt = d; loc = ghost_loc loc }
let ghstr ~loc d = Str.mk ~loc:(ghost_loc loc) d
let ghsig ~loc d = Sig.mk ~loc:(ghost_loc loc) d

let ghexpvar ~loc name =
  ghexp ~loc (Pexp_ident (ghrhs (Lident name) loc))

let mkinfix arg1 op arg2 =
  Pexp_apply(op, [Nolabel, arg1; Nolabel, arg2])

let neg_string f =
  if String.length f > 0 && f.[0] = '-'
  then String.sub f 1 (String.length f - 1)
  else "-" ^ f

(* Pre-apply the special [-], [-.], [+] and [+.] prefix operators into
   constants if possible, otherwise turn them into the corresponding prefix
   operators [~-], [~-.], etc.. *)
let mkuminus ~sloc ~oploc name arg =
  let result =
    match arg.pexp_desc with
    | Pexp_constant const -> begin
        match name, const.pconst_desc with
        | "-", Pconst_integer (n, m) ->
           Some (Pconst_integer (neg_string n, m))
        | "-", Pconst_unboxed_integer (n, m) ->
           Some (Pconst_unboxed_integer (neg_string n, m))
        | ("-" | "-."), Pconst_float (f, m) ->
           Some (Pconst_float (neg_string f, m))
        | ("-" | "-."), Pconst_unboxed_float (f, m) ->
           Some (Pconst_unboxed_float (neg_string f, m))
        | _, _ -> None
      end
    | _ -> None
  in
  match result with
  | Some desc -> Pexp_constant (mkconst ~loc:sloc desc), arg.pexp_attributes
  | None ->
      Pexp_apply (mkoperator ~loc:oploc ("~" ^ name), [Nolabel, arg]), []

let mkuplus ~sloc ~oploc name arg =
  let desc = arg.pexp_desc in
  match name, desc with
  | "+",
    Pexp_constant
      {pconst_desc = (Pconst_integer _ | Pconst_unboxed_integer _) as desc;
       pconst_loc=_}
  | ("+" | "+."),
    Pexp_constant
      {pconst_desc = (Pconst_float _ | Pconst_unboxed_float _) as desc;
       pconst_loc=_} ->
     Pexp_constant (mkconst ~loc:sloc desc), arg.pexp_attributes
  | _ ->
     Pexp_apply (mkoperator ~loc:oploc ("~" ^ name), [Nolabel, arg]), []

let mk_attr ~loc name payload =
  Builtin_attributes.(register_attr Parser name);
  Attr.mk ~loc name payload

let mkpat_with_modes ~loc ~pat ~cty ~modes =
  match pat.ppat_desc with
  | Ppat_constraint (pat', cty', modes') ->
    begin match cty, cty' with
    | Some _, None ->
      { pat with
        ppat_desc = Ppat_constraint (pat', cty, modes @ modes');
        ppat_loc = make_loc loc
      }
    | None, _ ->
      { pat with
        ppat_desc = Ppat_constraint (pat', cty', modes @ modes');
        ppat_loc = make_loc loc
      }
    | _ ->
      mkpat ~loc (Ppat_constraint (pat, cty, modes))
    end
  | _ ->
    begin match cty, modes with
    | None, [] -> pat
    | cty, modes -> mkpat ~loc (Ppat_constraint (pat, cty, modes))
    end

let ghpat_with_modes ~loc ~pat ~cty ~modes =
  let pat = mkpat_with_modes ~loc ~pat ~cty ~modes in
  { pat with ppat_loc = { pat.ppat_loc with loc_ghost = true }}

let mkexp_constraint ~loc ~exp ~cty ~modes =
  match exp.pexp_desc with
  | Pexp_constraint (exp', cty', modes') ->
     begin match cty, cty' with
     | cty, None | None, cty ->
        { exp with
          pexp_desc = Pexp_constraint (exp', cty, modes @ modes');
          pexp_loc = make_loc loc
        }
     | _ ->
        mkexp ~loc (Pexp_constraint (exp, cty, modes))
     end
  | _ ->
     begin match cty, modes with
     | None, [] -> exp
     | cty, modes -> mkexp ~loc (Pexp_constraint (exp, cty, modes))
     end

let ghexp_constraint ~loc ~exp ~cty ~modes =
  let exp = mkexp_constraint ~loc ~exp ~cty ~modes in
  { exp with pexp_loc = { exp.pexp_loc with loc_ghost = true }}

let exclave_ext_loc loc = mkloc "extension.exclave" loc

let exclave_extension loc =
  Exp.mk ~loc:Location.none
    (Pexp_extension(exclave_ext_loc loc, PStr []))

let mkexp_exclave ~loc ~kwd_loc exp =
  ghexp ~loc (Pexp_apply(exclave_extension (make_loc kwd_loc), [Nolabel, exp]))

let mktyp_curry typ loc =
  {typ with ptyp_attributes =
     Builtin_attributes.curry_attr loc :: typ.ptyp_attributes}

let maybe_curry_typ typ loc =
  match typ.ptyp_desc with
  | Ptyp_arrow _ ->
      if Builtin_attributes.has_curry typ.ptyp_attributes then typ
      else mktyp_curry typ (make_loc loc)
  | _ -> typ

let mkexp_cons_desc consloc args =
  Pexp_construct(mkrhs (Lident "::") consloc, Some args)
let mkexp_cons ~loc consloc args =
  mkexp ~loc (mkexp_cons_desc consloc args)

let mkpat_cons_desc consloc args =
  Ppat_construct(mkrhs (Lident "::") consloc, Some ([], args))
let mkpat_cons ~loc consloc args =
  mkpat ~loc (mkpat_cons_desc consloc args)

let ghexp_cons_desc consloc args =
  Pexp_construct(ghrhs (Lident "::") consloc, Some args)
let ghpat_cons_desc consloc args =
  Ppat_construct(ghrhs (Lident "::") consloc, Some ([], args))

let rec mktailexp nilloc = let open Location in function
    [] ->
      let nil = ghloc ~loc:nilloc (Lident "[]") in
      Pexp_construct (nil, None), nilloc
  | e1 :: el ->
      let exp_el, el_loc = mktailexp nilloc el in
      let loc = (e1.pexp_loc.loc_start, snd el_loc) in
      let arg =
        ghexp ~loc (Pexp_tuple [None, e1; None, ghexp ~loc:el_loc exp_el])
      in
      ghexp_cons_desc loc arg, loc

let rec mktailpat nilloc = let open Location in function
    [] ->
      let nil = ghloc ~loc:nilloc (Lident "[]") in
      Ppat_construct (nil, None), nilloc
  | p1 :: pl ->
      let pat_pl, el_loc = mktailpat nilloc pl in
      let loc = (p1.ppat_loc.loc_start, snd el_loc) in
      let arg =
        ghpat ~loc
          (Ppat_tuple ([None, p1; None, ghpat ~loc:el_loc pat_pl], Closed))
      in
      ghpat_cons_desc loc arg, loc

let mkstrexp e attrs =
  { pstr_desc = Pstr_eval (e, attrs); pstr_loc = e.pexp_loc }

let removed_string_set loc =
  raise(Syntaxerr.Error(Syntaxerr.Removed_string_set(make_loc loc)))

(* [not_expecting] reports a form that is parsed but is in fact incorrect,
   with an ad hoc message. *)

let not_expecting loc nonterm =
    raise Syntaxerr.(Error(Not_expecting(make_loc loc, nonterm)))

let mkexp_type_constraint_with_modes ?(ghost=false) ~loc ~modes e t =
  match t with
  | Pconstraint t ->
     let mk = if ghost then ghexp_constraint else mkexp_constraint in
     mk ~loc ~exp:e ~cty:(Some t) ~modes
  | Pcoerce(t1, t2)  ->
     match modes with
     | [] ->
      let mk = if ghost then ghexp ?attrs:None else mkexp ?attrs:None in
      mk ~loc (Pexp_coerce(e, t1, t2))
     | _ :: _ -> not_expecting loc "mode annotations"

let mkexp_opt_type_constraint_with_modes ?(ghost=false) ~loc ~modes e t =
  match t, modes with
  | None, [] -> e
  | None, _ :: _ ->
     let mk = if ghost then ghexp_constraint else mkexp_constraint in
     mk ~loc ~exp:e ~cty:None ~modes
  | Some c, _ -> mkexp_type_constraint_with_modes ~ghost ~loc ~modes e c

(* Helper functions for desugaring array indexing operators *)
type paren_kind = Paren | Brace | Bracket

(* We classify the dimension of indices: Bigarray distinguishes
   indices of dimension 1,2,3, or more. Similarly, user-defined
   indexing operator behave differently for indices of dimension 1
   or more.
*)
type index_dim =
  | One
  | Two
  | Three
  | Many
type ('dot,'index) array_family = {

  name:
    Lexing.position * Lexing.position -> 'dot -> assign:bool -> paren_kind
  -> index_dim -> Longident.t Location.loc
  (*
    This functions computes the name of the explicit indexing operator
    associated with a sugared array indexing expression.

    For instance, for builtin arrays, if Clflags.unsafe is set,
    * [ a.[index] ]     =>  [String.unsafe_get]
    * [ a.{x,y} <- 1 ]  =>  [ Bigarray.Array2.unsafe_set]

    User-defined indexing operator follows a more local convention:
    * [ a .%(index)]     => [ (.%()) ]
    * [ a.![1;2] <- 0 ]  => [(.![;..]<-)]
    * [ a.My.Map.?(0) => [My.Map.(.?())]
  *);

  index:
    Lexing.position * Lexing.position -> paren_kind -> 'index
    -> index_dim * (arg_label * expression) list
   (*
     [index (start,stop) paren index] computes the dimension of the
     index argument and how it should be desugared when transformed
     to a list of arguments for the indexing operator.
     In particular, in both the Bigarray case and the user-defined case,
     beyond a certain dimension, multiple indices are packed into a single
     array argument:
     * [ a.(x) ]       => [ [One, [Nolabel, <<x>>] ]
     * [ a.{1,2} ]     => [ [Two, [Nolabel, <<1>>; Nolabel, <<2>>] ]
     * [ a.{1,2,3,4} ] => [ [Many, [Nolabel, <<[|1;2;3;4|]>>] ] ]
   *);

}

let bigarray_untuplify exp =
  match exp.pexp_desc with
  | Pexp_tuple explist
       when List.for_all (fun (l, _) -> Option.is_none l) explist ->
     List.map snd explist
  | _ -> [exp]

(* Immutable array indexing is a regular operator, so it doesn't need a special
   case here *)
let builtin_arraylike_name loc _ ~assign paren_kind n =
  let opname = if assign then "set" else "get" in
  let opname = if !Clflags.unsafe then "unsafe_" ^ opname else opname in
  let prefix = match paren_kind with
    | Paren -> Lident "Array"
    | Bracket ->
        if assign then removed_string_set loc
        else Lident "String"
    | Brace ->
       let submodule_name = match n with
         | One -> "Array1"
         | Two -> "Array2"
         | Three -> "Array3"
         | Many -> "Genarray" in
       Ldot(mknoloc (Lident "Bigarray"), mknoloc submodule_name) in
   ghloc ~loc (Ldot(mknoloc prefix, mknoloc opname))

let builtin_arraylike_index loc paren_kind index = match paren_kind with
    | Paren | Bracket -> One, [Nolabel, index]
    | Brace ->
       (* Multi-indices for bigarray are comma-separated ([a.{1,2,3,4}]) *)
       match bigarray_untuplify index with
     | [x] -> One, [Nolabel, x]
     | [x;y] -> Two, [Nolabel, x; Nolabel, y]
     | [x;y;z] -> Three, [Nolabel, x; Nolabel, y; Nolabel, z]
     | coords -> Many, [Nolabel, ghexp ~loc (Pexp_array (Mutable, coords))]

let builtin_indexing_operators : (unit, expression) array_family  =
  { index = builtin_arraylike_index; name = builtin_arraylike_name }

let paren_to_strings = function
  | Paren -> "(", ")"
  | Bracket -> "[", "]"
  | Brace -> "{", "}"

let user_indexing_operator_name loc (prefix,ext) ~assign paren_kind n =
  let name =
    let assign = if assign then "<-" else "" in
    let mid = match n with
        | Many | Three | Two  -> ";.."
        | One -> "" in
    let left, right = paren_to_strings paren_kind in
    String.concat "" ["."; ext; left; mid; right; assign] in
  let lid = match prefix with
    | None -> Lident name
    | Some p -> Ldot(mknoloc p,mknoloc name) in
  ghloc ~loc lid

let user_index loc _ index =
  (* Multi-indices for user-defined operators are semicolon-separated
     ([a.%[1;2;3;4]]) *)
  match index with
    | [a] -> One, [Nolabel, a]
    | l -> Many, [Nolabel, mkexp ~loc (Pexp_array (Mutable, l))]

let user_indexing_operators:
      (Longident.t option * string, expression list) array_family
  = { index = user_index; name = user_indexing_operator_name }

let mk_indexop_expr array_indexing_operator ~loc
      (array,dot,paren,index,set_expr) =
  let assign = match set_expr with None -> false | Some _ -> true in
  let n, index = array_indexing_operator.index loc paren index in
  let fn = array_indexing_operator.name loc dot ~assign paren n in
  let set_arg = match set_expr with
    | None -> []
    | Some expr -> [Nolabel, expr] in
  let args = (Nolabel,array) :: index @ set_arg in
  mkexp ~loc (Pexp_apply(ghexp ~loc (Pexp_ident fn), args))

let lapply ~loc p1 loc_p1 p2 loc_p2 =
  if !Clflags.applicative_functors
  then Lapply(mkrhs p1 loc_p1, mkrhs p2 loc_p2)
  else raise (Syntaxerr.Error(
                  Syntaxerr.Applicative_path (make_loc loc)))

let make_ghost x =
  if x.loc.loc_ghost
  then x (* Save an allocation *)
  else { x with loc = Location.ghostify x.loc }

let loc_last (id : Longident.t Location.loc) : string Location.loc =
  Location.map Longident.last id

let loc_lident (id : string Location.loc) : Longident.t Location.loc =
  Location.map (fun x -> Lident x) id

let exp_of_longident lid =
  let lid = Location.map (fun id -> Lident (Longident.last id)) lid in
  Exp.mk ~loc:lid.loc (Pexp_ident lid)

let exp_of_label lbl =
  Exp.mk ~loc:lbl.loc (Pexp_ident (loc_lident lbl))

let pat_of_label lbl =
  Pat.mk ~loc:lbl.loc  (Ppat_var (loc_last lbl))

let mk_newtypes ~loc newtypes exp =
  let mk_one (name, jkind) exp =
    ghexp ~loc (Pexp_newtype (name, jkind, exp))
  in
  let exp = List.fold_right mk_one newtypes exp in
  (* outermost expression should have non-ghost location *)
  { exp with pexp_loc = make_loc loc }

(* The [typloc] argument is used to adjust a location for something we're
   parsing a bit differently than upstream.  See comment about [Pvc_constraint]
   in [let_binding_body_no_punning]. *)
let wrap_type_annotation ~loc ?(typloc=loc) ~modes newtypes core_type body =
  let mk_newtypes = mk_newtypes ~loc in
  let exp = mkexp_constraint ~loc ~exp:body ~cty:(Some core_type) ~modes in
  let exp = mk_newtypes newtypes exp in
  let inner_type = Typ.varify_constructors (List.map fst newtypes) core_type in
  (exp, ghtyp ~loc:typloc (Ptyp_poly (newtypes, inner_type)))

let pexp_extension ~id e = Pexp_extension (id, PStr [mkstrexp e []])

let mkexp_attrs ~loc desc (ext, attrs) =
  (* todo: keep exact location for the entire attribute *)
  match ext with
  | None -> mkexp ~loc ~attrs desc
  | Some id ->
     mkexp ~loc (pexp_extension ~id (ghexp ~loc ~attrs desc))

let mktyp_attrs ~loc desc (ext, attrs) =
  (* todo: keep exact location for the entire attribute *)
  match ext with
  | None -> mktyp ~loc ~attrs desc
  | Some id ->
     mktyp ~loc (Ptyp_extension (id, PTyp (ghtyp ~loc ~attrs desc)))

let mkpat_attrs ~loc desc (ext, attrs) =
  (* todo: keep exact location for the entire attribute *)
  match ext with
  | None -> mkpat ~loc ~attrs desc
  | Some id ->
     mkpat ~loc (Ppat_extension (id, PPat (ghpat ~loc ~attrs desc, None)))

let wrap_class_attrs ~loc:_ body attrs =
  {body with pcl_attributes = attrs @ body.pcl_attributes}
let wrap_mod_attrs ~loc:_ attrs body =
  {body with pmod_attributes = attrs @ body.pmod_attributes}
let wrap_mty_attrs ~loc:_ attrs body =
  {body with pmty_attributes = attrs @ body.pmty_attributes}

let wrap_mkstr_ext ~loc (item, ext) =
  match ext with
  | None -> mkstr ~loc item
  | Some id -> mkstr ~loc (Pstr_extension ((id, PStr [ghstr ~loc item]), []))

let wrap_mksig_ext ~loc (item, ext) =
  match ext with
  | None -> mksig ~loc item
  | Some id ->
     let psig =
       {psg_items=[ghsig ~loc item]; psg_modalities=[]; psg_loc=make_loc loc}
     in
     mksig ~loc (Psig_extension ((id, PSig psig), []))

let mk_quotedext ~loc (id, idloc, str, strloc, delim) =
  let exp_id = mkloc id idloc in
  let const = Const.mk ~loc:strloc (Pconst_string (str, strloc, delim)) in
  let e = ghexp ~loc (Pexp_constant const) in
  (exp_id, PStr [mkstrexp e []])

let text_str pos = Str.text (rhs_text pos)
let text_sig pos = Sig.text (rhs_text pos)
let text_cstr pos = Cf.text (rhs_text pos)
let text_csig pos = Ctf.text (rhs_text pos)
let text_def pos =
  List.map (fun def -> Ptop_def [def]) (Str.text (rhs_text pos))

let extra_text startpos endpos text items =
  match items with
  | [] ->
      let post = rhs_post_text endpos in
      let post_extras = rhs_post_extra_text endpos in
      text post @ text post_extras
  | _ :: _ ->
      let pre_extras = rhs_pre_extra_text startpos in
      let post_extras = rhs_post_extra_text endpos in
        text pre_extras @ items @ text post_extras

let extra_str p1 p2 items = extra_text p1 p2 Str.text items
let extra_sig p1 p2 items = extra_text p1 p2 Sig.text items
let extra_cstr p1 p2 items = extra_text p1 p2 Cf.text items
let extra_csig p1 p2 items = extra_text p1 p2 Ctf.text  items
let extra_def p1 p2 items =
  extra_text p1 p2
    (fun txt -> List.map (fun def -> Ptop_def [def]) (Str.text txt))
    items

let extra_rhs_core_type ct ~pos =
  let docs = rhs_info pos in
  { ct with ptyp_attributes = add_info_attrs docs ct.ptyp_attributes }

let mklb first ~loc (p, e, typ, modes, is_pun, poly) attrs =
  {
    lb_pattern = p;
    lb_expression = e;
    lb_constraint=typ;
    lb_is_pun = is_pun;
    lb_is_poly = poly;
    lb_modes = modes;
    lb_attributes = attrs;
    lb_docs = symbol_docs_lazy loc;
    lb_text = (if first then empty_text_lazy
               else symbol_text_lazy (fst loc));
    lb_loc = make_loc loc;
  }

let val_of_let_bindings ~loc lbs =
  let bindings =
    List.map
      (fun lb ->
         Vb.mk ~loc:lb.lb_loc ~attrs:lb.lb_attributes
           ~poly:lb.lb_is_poly
           ~modes:lb.lb_modes
           ~docs:(Lazy.force lb.lb_docs)
           ~text:(Lazy.force lb.lb_text)
           ?value_constraint:lb.lb_constraint lb.lb_pattern lb.lb_expression)
      lbs.lbs_bindings
  in
  match lbs.lbs_mutable with
  | Mutable ->
    raise (Syntaxerr.Error
      (Syntaxerr.Let_mutable_not_allowed_at_structure_level (make_loc loc)))
  | Immutable ->
    let str = mkstr ~loc (Pstr_value(lbs.lbs_rec, List.rev bindings)) in
    match lbs.lbs_extension with
    | None -> str
    | Some id -> ghstr ~loc (Pstr_extension((id, PStr [str]), []))


(* Find the location of the first binding in [bindings] that contains a ghost
 * function expression. This is used to disallow [let mutable f x y = ..]. *)
let ghost_fun_binding_loc bindings =
  List.find_opt (fun binding ->
    match binding.lb_expression.pexp_loc.loc_ghost,
          binding.lb_expression.pexp_desc
    with
    | true, Pexp_function _ -> true | _ -> false)
  bindings
  |> Option.map (fun binding -> binding.lb_loc)

let expr_of_let_bindings ~loc lbs body =
  let bindings =
    List.map
      (fun lb ->
         Vb.mk ~loc:lb.lb_loc ~attrs:lb.lb_attributes
          ~poly:lb.lb_is_poly
          ~modes:lb.lb_modes
          ?value_constraint:lb.lb_constraint  lb.lb_pattern lb.lb_expression)
      lbs.lbs_bindings
  in
  (* Disallow [let mutable f x y = ..] but still allow
   * [let mutable f = fun x y -> ..]. *)
  match lbs.lbs_mutable, ghost_fun_binding_loc lbs.lbs_bindings with
  | Mutable, Some loc ->
    raise (Syntaxerr.Error
      (Syntaxerr.Let_mutable_not_allowed_with_function_bindings loc))
  | _ ->
    mkexp_attrs ~loc
      (Pexp_let(lbs.lbs_mutable, lbs.lbs_rec, List.rev bindings, body))
      (lbs.lbs_extension, [])

let class_of_let_bindings ~loc lbs body =
  let bindings =
    List.map
      (fun lb ->
         Vb.mk ~loc:lb.lb_loc ~attrs:lb.lb_attributes
          ~poly:lb.lb_is_poly
          ~modes:lb.lb_modes
          ?value_constraint:lb.lb_constraint lb.lb_pattern lb.lb_expression)
      lbs.lbs_bindings
  in
    match lbs.lbs_mutable with
    | Mutable ->
      raise (Syntaxerr.Error
        (Syntaxerr.Let_mutable_not_allowed_in_class_definition (make_loc loc)))
    | Immutable ->
          mkclass ~loc (Pcl_let (lbs.lbs_rec, List.rev bindings, body))

(* If all the parameters are [Pparam_newtype x], then return [Some xs] where
   [xs] is the corresponding list of values [x]. This function is optimized for
   the common case, where a list of parameters contains at least one value
   parameter.
*)
let all_params_as_newtypes =
  let is_newtype { pparam_desc; _ } =
    match pparam_desc with
    | Pparam_newtype _ -> true
    | Pparam_val _ -> false
  in
  let as_newtype { pparam_desc; pparam_loc } =
    match pparam_desc with
    | Pparam_newtype (x, jkind) -> Some (x, jkind, pparam_loc)
    | Pparam_val _ -> None
  in
  fun params ->
    if List.for_all is_newtype params
    then Some (List.filter_map as_newtype params)
    else None

let empty_body_constraint =
  { ret_type_constraint = None;
    mode_annotations = [];
    ret_mode_annotations = [] }

(* Given a construct [fun (type a b c) : t -> e], we construct
   [Pexp_newtype(a, Pexp_newtype(b, Pexp_newtype(c, Pexp_constraint(e, t))))]
   rather than a [Pexp_function].
*)
let mkghost_newtype_function_body newtypes body_constraint body =
  let wrapped_body =
    let { ret_type_constraint; mode_annotations; ret_mode_annotations } =
      body_constraint
    in
    let modes = mode_annotations @ ret_mode_annotations in
    let {Location.loc_start; loc_end} = body.pexp_loc in
    let loc = loc_start, loc_end in
    mkexp_opt_type_constraint_with_modes ~ghost:true ~loc ~modes body
      ret_type_constraint
  in
  let expr =
    List.fold_right
      (fun (newtype, jkind, newtype_loc) e ->
         (* Mints a ghost location that approximates the newtype's "extent" as
            being from the start of the newtype param until the end of the
            function body.
         *)
         let loc = (newtype_loc.Location.loc_start, body.pexp_loc.loc_end) in
         ghexp (Pexp_newtype (newtype, jkind, e)) ~loc)
      newtypes
      wrapped_body
  in
  expr.pexp_desc

let mkfunction params body_constraint body =
  match body with
  | Pfunction_cases _ -> Pexp_function (params, body_constraint, body)
  | Pfunction_body body_exp -> begin
    (* If all the params are newtypes, then we don't create a function node;
       we create nested newtype nodes. *)
      match all_params_as_newtypes params with
      | None -> Pexp_function (params, body_constraint, body)
      | Some newtypes ->
          mkghost_newtype_function_body newtypes body_constraint body_exp
    end

let mk_functor_typ args mty_mm =
  let mty, _ =
    List.fold_left (fun (mty, mm) (startpos, arg) ->
      let mty =
        mkmty ~loc:(startpos, mty.pmty_loc.loc_end)
          (Pmty_functor (arg, mty, mm))
      in
      let mm = [] in
      mty, mm)
    mty_mm args
  in
  mty

(* Alternatively, we could keep the generic module type in the Parsetree
   and extract the package type during type-checking. In that case,
   the assertions below should be turned into explicit checks. *)
let package_type_of_module_type pmty =
  let err loc s =
    raise (Syntaxerr.Error (Syntaxerr.Invalid_package_type (loc, s)))
  in
  let map_cstr = function
    | Pwith_type (lid, ptyp) ->
        let loc = ptyp.ptype_loc in
        if ptyp.ptype_params <> [] then
          err loc Syntaxerr.Parameterized_types;
        if ptyp.ptype_cstrs <> [] then
          err loc Syntaxerr.Constrained_types;
        if ptyp.ptype_private <> Public then
          err loc Syntaxerr.Private_types;

        (* restrictions below are checked by the 'with_constraint' rule *)
        assert (ptyp.ptype_kind = Ptype_abstract);
        assert (ptyp.ptype_attributes = []);
        let ty =
          match ptyp.ptype_manifest with
          | Some ty -> ty
          | None -> assert false
        in
        (lid, ty)
    | _ ->
        err pmty.pmty_loc Not_with_type
  in
  match pmty with
  | {pmty_desc = Pmty_ident lid} -> (lid, [], pmty.pmty_attributes)
  | {pmty_desc =
       Pmty_with
         ({pmty_desc = Pmty_ident lid; pmty_attributes = inner_attributes},
          cstrs)} ->
      begin match inner_attributes with
      | [] -> ()
      | attr :: _ ->
        err attr.attr_loc Syntaxerr.Misplaced_attribute
      end;
      (lid, List.map map_cstr cstrs, pmty.pmty_attributes)
  | _ ->
      err pmty.pmty_loc Neither_identifier_nor_with_type

(* There's no dedicated syntax for module instances. Functor application
   syntax is translated into a module instance expression.
*)
let pmod_instance : module_expr -> module_expr_desc =
  let raise_malformed_instance loc =
    raise (Syntaxerr.Error (Malformed_instance_identifier loc))
  in
  let head_of_ident (lid : Longident.t Location.loc) =
    match lid with
    | { txt = Lident s; loc = _ } -> s
    | { txt = _; loc } ->  raise_malformed_instance loc
  in
  let gather_args mexpr =
    let rec loop mexpr acc =
      match mexpr with
      | { pmod_desc = Pmod_apply (f, v); _ } ->
         (match f.pmod_desc with
          | Pmod_apply (f, n) -> loop f ((n, v) :: acc)
          | _ -> raise_malformed_instance f.pmod_loc)
      | head -> head, acc
    in
    loop mexpr []
  in
  let string_of_module_expr mexpr =
    match mexpr.pmod_desc with
    | Pmod_ident i -> head_of_ident i
    | _ -> raise_malformed_instance mexpr.pmod_loc
  in
  let rec instance_of_module_expr mexpr =
    match gather_args mexpr with
    | { pmod_desc = Pmod_ident i; _ }, args ->
        let head = head_of_ident i in
        let args = List.map instances_of_arg_pair args in
        { pmod_instance_head = head; pmod_instance_args = args }
    | { pmod_loc; _ }, _ -> raise_malformed_instance pmod_loc
  and instances_of_arg_pair (n, v) =
    string_of_module_expr n, instance_of_module_expr v
  in
  fun mexpr -> Pmod_instance (instance_of_module_expr mexpr)
;;

(* Unboxed literals *)

(* CR layouts v2.5: The [unboxed_*] functions will both be improved and lose
   their explicit assert once we have real unboxed literals in Jane syntax; they
   may also get re-inlined at that point *)
let unboxed_literals_extension = Language_extension.Layouts

type sign = Positive | Negative

let with_sign sign num =
  match sign with
  | Positive -> num
  | Negative -> "-" ^ num

let unboxed_int sloc int_loc sign (n, m) =
  match m with
  | Some m -> Pconst_unboxed_integer (with_sign sign n, m)
  | None ->
      if Language_extension.is_enabled unboxed_literals_extension then
        raise
          Syntaxerr.(Error(Missing_unboxed_literal_suffix (make_loc int_loc)))
      else
        not_expecting sloc "line number directive"

let unboxed_float sign (f, m) = Pconst_unboxed_float (with_sign sign f, m)

let maybe_pmod_constraint mode expr =
  match mode with
  | [] -> expr
  | _ :: _ -> Mod.constraint_ None mode expr
