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


(* Command-line access to the laws that compiled units record. *)

(* The laws file of a unit, from its laws data *)
module Laws_file : sig
  val implementation : Laws_data.laws -> Parsetree.structure
end = struct
(* The laws file of a unit [U] has the following shape, where [l1], ...,
   [ln] are the laws of [U], qualified by their modules, and [F] is an
   applicative functor of [U] with laws:
   {[
     [@@@ocaml.warning "-27"]
     module Laws_gen_U = U
     type 'a each = { l1 : 'a; ...; ln : 'a }
     let names = { l1 = "l1"; ...; ln = "ln" }
     let locations = { l1 = { CamlinternalLaw.file = "u.ml"; ... }; ... }
     let map { l1; ...; ln } ~f = { l1 = f l1; ...; ln = f ln }
     let to_list { l1; ...; ln } = [ l1; ...; ln ]
     type l1_input = L1_input : ... -> l1_input
     ...
     module Instantiate (Choice : CamlinternalLaw.Choice) = struct
       module Law = CamlinternalLaw.Make (Choice)
       module type F_choices = sig ... end
       module type Choices = sig
         val l1 : l1_input Choice.t
         ...
         val f : (module F_choices) Choice.t
       end
       let l1 ((module C) : (module Choices)) : unit Law.t = ...
       ...
       let laws choices = { l1 = l1 choices; ...; ln = ln choices }
     end
   ]}
   The unit, and every other unit that the laws refer to, is referred to
   through an alias. *)

module String = Misc.Stdlib.String
module D = Laws_data

(* Syntax *)

(* Locationless syntax for the generated file *)
module P : sig
  open Parsetree

  module Lid : sig
    val ident : string -> Longident.t
    val dot : Longident.t -> string -> Longident.t
  end

  module Exp : sig
    val ident : Longident.t -> expression
    val var : string -> expression
    val int : int -> expression
    val string : string -> expression
    val unit : expression
    val tuple : expression list -> expression
    val list : expression list -> expression
    val construct : Longident.t -> expression option -> expression
    val record : (Longident.t * expression) list -> expression

    val apply :
      expression -> (Asttypes.arg_label * expression) list -> expression

    val fun_ :
      ?return:core_type ->
      (Asttypes.arg_label * pattern) list ->
      expression ->
      expression
    (** [fun_ ~return params body] is [fun params : return -> body]. *)

    val constraint_ : expression -> core_type -> expression
    val letmodule : string -> module_expr -> expression -> expression
  end

  module Pat : sig
    val var : string -> pattern
    val any : pattern
    val unit : pattern
    val construct : Longident.t -> pattern option -> pattern
    val record : (Longident.t * pattern) list -> pattern
    val constraint_ : pattern -> core_type -> pattern

    val unpack : string -> Longident.t -> pattern
    (** [unpack m s] is [((module m) : (module s))]. *)
  end

  module Typ : sig
    val var : string -> core_type
    val constr : Longident.t -> core_type list -> core_type
    val package : Longident.t -> core_type
  end

  (** The parameters of a type declaration are its type variables with their
      kinds, as in [type ('a : k) t]. *)
  module Type : sig
    val abbrev :
      ?params:(string * jkind_annotation option) list ->
      string ->
      core_type ->
      type_declaration

    val record :
      ?params:(string * jkind_annotation option) list ->
      string ->
      (string * core_type) list ->
      type_declaration

    val variant :
      ?params:(string * jkind_annotation option) list ->
      string ->
      constructor_declaration list ->
      type_declaration

    val constructor :
      ?vars:(string * jkind_annotation option) list ->
      ?args:(string * core_type) list ->
      ?res:core_type ->
      string ->
      constructor_declaration
    (** [constructor ~vars ~args ~res c] is
        [c : ('a1 : k1) ... . { x1 : t1; ... } -> res], with no argument when
        [args] is empty. *)
  end

  module Mod : sig
    val ident : Longident.t -> module_expr
    val apply : module_expr -> module_expr -> module_expr
    val structure : structure_item list -> module_expr
    val functor_ : string -> module_type -> module_expr -> module_expr
  end

  module Mty : sig
    val ident : Longident.t -> module_type
    val signature : signature_item list -> module_type
  end

  module Sig : sig
    val value : string -> core_type -> signature_item
    val type_ : type_declaration -> signature_item
    val module_ : string -> module_type -> signature_item
    val modtype : string -> module_type -> signature_item
  end

  module Str : sig
    val value : string -> expression -> structure_item
    val type_ : type_declaration -> structure_item
    val module_ : string -> module_expr -> structure_item
    val modtype : string -> module_type -> structure_item

    val warning : string -> structure_item
    (** [warning spec] is [[@@@ocaml.warning spec]]. *)
  end
end = struct
  open Parsetree
  module H = Ast_helper

  let mknoloc = Location.mknoloc

  module Lid = struct
    let ident name : Longident.t = Lident name
    let dot m name : Longident.t = Ldot (mknoloc m, mknoloc name)
  end

  let type_params params =
    List.map
      (fun (a, k) ->
        (H.Typ.var a k, (Asttypes.NoVariance, Asttypes.NoInjectivity)))
      params

  let fields decls = List.map (fun (x, ty) -> H.Type.field (mknoloc x) ty) decls

  module Exp = struct
    let ident l = H.Exp.ident (mknoloc l)
    let var x = ident (Lid.ident x)
    let int n = H.Exp.constant (H.Const.int n)
    let string s = H.Exp.constant (H.Const.string s)
    let construct c arg = H.Exp.construct (mknoloc c) arg
    let unit = construct (Lid.ident "()") None
    let tuple es = H.Exp.tuple (List.map (fun e -> (None, e)) es)

    let rec list = function
      | [] -> construct (Lid.ident "[]") None
      | e :: es -> construct (Lid.ident "::") (Some (tuple [ e; list es ]))

    let record fields =
      H.Exp.record (List.map (fun (f, e) -> (mknoloc f, e)) fields) None

    let apply f args = H.Exp.apply f args

    let fun_ ?return params body =
      let params =
        List.map
          (fun (label, pat) ->
            {
              pparam_desc = Pparam_val (label, None, pat);
              pparam_loc = Location.none;
            })
          params
      in
      let constraint_ =
        {
          mode_annotations = [];
          ret_mode_annotations = [];
          ret_type_constraint = Option.map (fun ty -> Pconstraint ty) return;
        }
      in
      H.Exp.function_ params constraint_ (Pfunction_body body)

    let constraint_ e ty = H.Exp.constraint_ e (Some ty) []
    let letmodule m me body = H.Exp.letmodule (mknoloc (Some m)) me body
  end

  module Pat = struct
    let var x = H.Pat.var (mknoloc x)
    let any = H.Pat.any ()

    let construct c arg =
      H.Pat.construct (mknoloc c) (Option.map (fun p -> ([], p)) arg)

    let unit = construct (Lid.ident "()") None

    let record fields =
      H.Pat.record (List.map (fun (f, p) -> (mknoloc f, p)) fields) Closed

    let constraint_ p ty = H.Pat.constraint_ p (Some ty) []

    let unpack m s =
      constraint_
        (H.Pat.unpack (mknoloc (Some m)))
        (H.Typ.package (H.Typ.package_type (mknoloc s) []))
  end

  module Typ = struct
    let var x = H.Typ.var x None
    let constr c args = H.Typ.constr (mknoloc c) args
    let package s = H.Typ.package (H.Typ.package_type (mknoloc s) [])
  end

  module Type = struct
    let abbrev ?(params = []) name manifest =
      H.Type.mk ~params:(type_params params) ~manifest (mknoloc name)

    let record ?(params = []) name decls =
      H.Type.mk ~params:(type_params params)
        ~kind:(Ptype_record (fields decls))
        (mknoloc name)

    let variant ?(params = []) name constructors =
      H.Type.mk ~params:(type_params params) ~kind:(Ptype_variant constructors)
        (mknoloc name)

    let constructor ?(vars = []) ?(args = []) ?res name =
      let vars = List.map (fun (v, k) -> (mknoloc v, k)) vars in
      let args =
        match args with
        | [] -> Pcstr_tuple []
        | decls -> Pcstr_record (fields decls)
      in
      H.Type.constructor ~vars ~args ?res (mknoloc name)
  end

  module Mod = struct
    let ident l = H.Mod.ident (mknoloc l)
    let apply f arg = H.Mod.apply f arg
    let structure items = H.Mod.structure items

    let functor_ x mty body =
      H.Mod.functor_ (Named (mknoloc (Some x), mty, [])) body
  end

  module Mty = struct
    let ident l = H.Mty.ident (mknoloc l)
    let signature items = H.Mty.signature (H.Sg.mk items)
  end

  module Sig = struct
    let value x ty = H.Sig.value (H.Val.mk (mknoloc x) ty)
    let type_ decl = H.Sig.type_ Recursive [ decl ]
    let module_ m mty = H.Sig.module_ (H.Md.mk (mknoloc (Some m)) mty)
    let modtype s mty = H.Sig.modtype (H.Mtd.mk ~typ:mty (mknoloc s))
  end

  module Str = struct
    let value x e = H.Str.value Nonrecursive [ H.Vb.mk (Pat.var x) e ]
    let type_ decl = H.Str.type_ Recursive [ decl ]
    let module_ m me = H.Str.module_ (H.Mb.mk (mknoloc (Some m)) me)
    let modtype s mty = H.Str.modtype (H.Mtd.mk ~typ:mty (mknoloc s))

    let warning spec =
      H.Str.attribute
        (H.Attr.mk (mknoloc "ocaml.warning")
           (PStr [ H.Str.eval (Exp.string spec) ]))
  end
end

(* Laws and scopes *)

type law = {
  (* The field of [each], qualified by the modules of the law. *)
  l_field : string;
  (* The name of the law in its scope. *)
  l_local : string;
  (* The path of the law, for messages. *)
  l_display : string;
  (* The scopes of the law, outermost first. *)
  l_frames : frame list;
  l_law : D.law;
}

and frame = {
  (* The name of its choice in the enclosing scope. *)
  f_local : string;
  (* The path of the functor, for messages. *)
  f_display : string;
  f_scope : D.scope;
}

type item = Law of law | Scope of frame * item list

let qualify path name = String.concat "_" (path @ [ name ])

let rec items ~qualifier ~display ~frames (ds : D.item list) =
  List.map
    (function
      | D.Law l ->
          let relative = List.map String.uncapitalize_ascii l.law_modules in
          Law
            {
              l_field = qualify (qualifier @ relative) l.law_name;
              l_local = qualify relative l.law_name;
              l_display =
                String.concat "." (display @ l.law_modules @ [ l.law_name ]);
              l_frames = List.rev frames;
              l_law = l;
            }
      | D.Scope s ->
          let relative = List.map String.uncapitalize_ascii s.scope_modules in
          let display = display @ s.scope_modules in
          let frame =
            {
              f_local = String.concat "_" relative;
              f_display = String.concat "." display;
              f_scope = s;
            }
          in
          Scope
            ( frame,
              items ~qualifier:(qualifier @ relative) ~display
                ~frames:(frame :: frames) s.scope_items ))
    ds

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

(* Names *)

let input_type law = law.l_local ^ "_input"

(* The constructor of the input type of a law. It does not capture the
   predefined constructors, which clauses refer to without
   qualification. *)
let constructor law = String.capitalize_ascii (input_type law)
let module_type_name frame = String.capitalize_ascii frame.f_local ^ "_choices"

let check_names laws =
  let rec duplicates seen = function
    | [] -> ()
    | law :: rest ->
        begin match List.assoc_opt law.l_field seen with
        | Some by ->
            error ~loc:law.l_law.law_loc
              "The laws %s and %s of the generated laws file have the same \
               name %s."
              by law.l_display law.l_field
        | None -> duplicates ((law.l_field, law.l_display) :: seen) rest
        end
  in
  duplicates [] laws;
  List.iter
    (fun law ->
      let c = constructor law in
      if c.[0] = '_' then
        error ~loc:law.l_law.law_loc
          "The law %s cannot be given a constructor in the generated laws \
           file: %s is not a valid constructor name."
          law.l_display c)
    laws

(* The choices of a scope are its laws and the scopes in it. *)
let rec check_choices items =
  let name = function
    | Law law -> (law.l_local, law.l_display, law.l_law.law_loc)
    | Scope (frame, _) ->
        (frame.f_local, frame.f_display, frame.f_scope.scope_loc)
  in
  let rec duplicates seen = function
    | [] -> ()
    | item :: rest -> (
        let local, display, loc = name item in
        match List.assoc_opt local seen with
        | Some by ->
            error ~loc
              "The choices for %s and %s of the generated laws file have the \
               same name %s."
              by display local
        | None -> duplicates ((local, display) :: seen) rest)
  in
  duplicates [] items;
  List.iter
    (function Law _ -> () | Scope (_, items) -> check_choices items)
    items

(* The generated file *)

let lid = P.Lid.ident
let ldot m name = P.Lid.dot (lid m) name
let tconstr name args = P.Typ.constr (lid name) args
let param pat = (Asttypes.Nolabel, pat)
let labelled_param label pat = (Asttypes.Labelled label, pat)

let variable laws base =
  fresh (ref (String.Set.of_list (List.map (fun law -> law.l_field) laws))) base

(** Where a law or a clause is written, for the messages of the backend:
    {[
    {
      CamlinternalLaw.file = "u.ml";
      start_line = 3;
      start_col = 0;
      end_line = 3;
      end_col = 40;
    }
    ]} *)
let location (loc : Location.t) =
  let column (pos : Lexing.position) = pos.pos_cnum - pos.pos_bol in
  P.Exp.record
    [
      (ldot "CamlinternalLaw" "file", P.Exp.string loc.loc_start.pos_fname);
      (lid "start_line", P.Exp.int loc.loc_start.pos_lnum);
      (lid "start_col", P.Exp.int (column loc.loc_start));
      (lid "end_line", P.Exp.int loc.loc_end.pos_lnum);
      (lid "end_col", P.Exp.int (column loc.loc_end));
    ]

(** The record of the laws, with one field per law:
    {[
      type 'a each = { l1 : 'a; ...; ln : 'a }
    ]}
    and [type 'a each = unit] without laws. *)
let each laws =
  match laws with
  | [] -> P.Type.abbrev ~params:[ ("a", None) ] "each" (tconstr "unit" [])
  | laws ->
      P.Type.record
        ~params:[ ("a", None) ]
        "each"
        (List.map (fun law -> (law.l_field, P.Typ.var "a")) laws)

(** The values of [each]:
    {[
      let names = { l1 = "l1"; ...; ln = "ln" }
      let locations = { l1 = { CamlinternalLaw.file = ...; ... }; ... }
      let map { l1; ...; ln } ~f = { l1 = f l1; ...; ln = f ln }
      let to_list { l1; ...; ln } = [ l1; ...; ln ]
    ]} *)
let each_values laws =
  let value name params body = P.Str.value name (P.Exp.fun_ params body) in
  match laws with
  | [] ->
      [
        P.Str.value "names" P.Exp.unit;
        P.Str.value "locations" P.Exp.unit;
        value "map"
          [ param P.Pat.unit; labelled_param "f" P.Pat.any ]
          P.Exp.unit;
        value "to_list" [ param P.Pat.unit ] (P.Exp.list []);
      ]
  | laws ->
      let field law = lid law.l_field in
      let fields =
        P.Pat.record
          (List.map (fun law -> (field law, P.Pat.var law.l_field)) laws)
      in
      let record value =
        P.Exp.record (List.map (fun law -> (field law, value law)) laws)
      in
      let f = variable laws "f" in
      [
        P.Str.value "names" (record (fun law -> P.Exp.string law.l_field));
        P.Str.value "locations"
          (record (fun law -> location law.l_law.law_loc));
        value "map"
          [ param fields; labelled_param "f" (P.Pat.var f) ]
          (record (fun law ->
               P.Exp.apply (P.Exp.var f) [ (Nolabel, P.Exp.var law.l_field) ]));
        value "to_list"
          [ param fields ]
          (P.Exp.list (List.map (fun law -> P.Exp.var law.l_field) laws));
      ]

(** The input type of a law [l (x1 : t1) ... (xn : tn)], which quantifies the
    type variables of the annotations with their kinds:
    {[
      type l_input =
        | L_input : ('a : k) ... . { x1 : t1; ...; xn : tn } -> l_input
    ]} *)
let input_declaration law =
  P.Type.variant (input_type law)
    [
      P.Type.constructor ~vars:law.l_law.law_type_variables
        ~args:law.l_law.law_params
        ~res:(tconstr (input_type law) [])
        (constructor law);
    ]

(* Choices *)

(** The choice of a law, or of a scope [F]:
    {[
    val l : l_input Choice.t
    val f : (module F_choices) Choice.t
    ]} *)
let choice_declaration choice item =
  let choice ty = P.Typ.constr (ldot choice "t") [ ty ] in
  match item with
  | Law law -> P.Sig.value law.l_local (choice (tconstr (input_type law) []))
  | Scope (frame, _) ->
      P.Sig.value frame.f_local
        (choice (P.Typ.package (lid (module_type_name frame))))

(** The parameters of a scope, as written:
    {[
      module X1 : S1
      ...
    ]} *)
let frame_parameters frame =
  List.map (fun (x, mty) -> P.Sig.module_ x mty) frame.f_scope.scope_params

(** The choice module type of a scope [F], with its parameters, the input types
    of its laws, the choice module types of its scopes, and their choices:
    {[
      module type F_choices = sig
        module X1 : S1
        ...
        type l_input = ...
        module type G_choices = sig ... end
        val l : l_input Choice.t
        val g : (module G_choices) Choice.t
      end
    ]} *)
let rec scope_module_type choice (frame, items) =
  let inputs =
    List.map
      (function
        | Law law -> P.Sig.type_ (input_declaration law)
        | Scope (frame, items) ->
            let name, mty = scope_module_type choice (frame, items) in
            P.Sig.modtype name mty)
      items
  in
  let choices = List.map (choice_declaration choice) items in
  ( module_type_name frame,
    P.Mty.signature (frame_parameters frame @ inputs @ choices) )

(** The choice module types of the scopes at the top, and [Choices]:
    {[
      module type F_choices = sig ... end
      ...
      module type Choices = sig
        val l : l_input Choice.t
        val f : (module F_choices) Choice.t
      end
    ]} *)
let module_types choice items =
  List.filter_map
    (function
      | Law _ -> None
      | Scope (frame, items) -> Some (scope_module_type choice (frame, items)))
    items
  @ [
      ( "Choices",
        P.Mty.signature (List.map (choice_declaration choice) items) );
    ]

(* Law bindings *)

(* The names in the binding of a law, in a scope: the choices [M] of the
   scope, which qualify the input types of its laws, and the input. *)
type law_names = { choices : string; qualifier : string option; input : string }

let qualified n name =
  match n.qualifier with None -> lid name | Some m -> ldot m name

let law_constructor name arg = P.Exp.construct (ldot "Law" name) (Some arg)

(** A clause of a law [l] in a scope with choices [M], an [Assumption] or an
    [Assertion]:
    {[
      Law.Assertion
        { value = input; source = M.l;
          predicate = (fun (M.L_input { x1; ...; xn } : M.l_input) ->
            (clause : bool));
          location = { CamlinternalLaw.file = ...; ... } }
    ]} *)
let clause_check ~check law n (clause : D.clause) =
  let fields =
    match law.l_law.law_params with
    | [] -> None
    | params ->
        let field (x, _) = (lid x, P.Pat.var x) in
        Some (P.Pat.record (List.map field params))
  in
  let pattern =
    P.Pat.constraint_
      (P.Pat.construct (qualified n (constructor law)) fields)
      (P.Typ.constr (qualified n (input_type law)) [])
  in
  let predicate =
    P.Exp.fun_ [ param pattern ]
      (P.Exp.constraint_ clause.clause_expr (tconstr "bool" []))
  in
  law_constructor check
    (P.Exp.record
       [
         (lid "value", P.Exp.var n.input);
         (lid "source", P.Exp.ident (ldot n.choices law.l_local));
         (lid "predicate", predicate);
         (lid "location", location clause.clause_loc);
       ])

(** The assumptions of a law, then its conclusion:
    {[
      Law.Bind (Law.Assumption { ... }, fun () -> ...
        Law.Assertion { ... })
    ]} *)
let clauses law n =
  let rec bind = function
    | [] -> clause_check ~check:"Assertion" law n law.l_law.law_conclusion
    | assumption :: rest ->
        law_constructor "Bind"
          (P.Exp.tuple
             [
               clause_check ~check:"Assumption" law n assumption;
               P.Exp.fun_ [ param P.Pat.unit ] (bind rest);
             ])
  in
  bind law.l_law.law_assumptions

(** The binding of a law [l], which chooses the scopes of the law, applies their
    functors, and then chooses the input of the law:
    {[
      let f_l ((module C) : (module Choices)) : unit Law.t =
        Law.Bind (Law.Choose C.f, fun ((module M) : (module F_choices)) ->
          let module I = Laws_gen_U.F (M.X1) ... (M.Xn) in
          ...
          Law.Bind (Law.Choose M.l, fun input -> clauses))
    ]} *)
let law_binding law =
  let input =
    fresh
      (ref (String.Set.of_list (List.map fst law.l_law.law_params)))
      "input"
  in
  let bind choices name k =
    law_constructor "Bind"
      (P.Exp.tuple
         [ law_constructor "Choose" (P.Exp.ident (ldot choices name)); k ])
  in
  let rec scopes n = function
    | [] ->
        bind n.choices law.l_local
          (P.Exp.fun_ [ param (P.Pat.var input) ] (clauses law n))
    | frame :: frames ->
        let scope = frame.f_scope in
        let m = scope.scope_choices in
        let instance =
          List.fold_left
            (fun f (x, _) -> P.Mod.apply f (P.Mod.ident (ldot m x)))
            (P.Mod.ident scope.scope_functor)
            scope.scope_params
        in
        bind n.choices frame.f_local
          (P.Exp.fun_
             [ param (P.Pat.unpack m (qualified n (module_type_name frame))) ]
             (P.Exp.letmodule scope.scope_instance instance
                (scopes { n with choices = m; qualifier = Some m } frames)))
  in
  P.Str.value law.l_field
    (P.Exp.fun_
       ~return:(P.Typ.constr (ldot "Law" "t") [ tconstr "unit" [] ])
       [ param (P.Pat.unpack "C" (lid "Choices")) ]
       (scopes { choices = "C"; qualifier = None; input } law.l_frames))

let laws_type =
  tconstr "each" [ P.Typ.constr (ldot "Law" "t") [ tconstr "unit" [] ] ]

(** The laws for the choices of a backend:
    {[
      let laws choices = { l1 = l1 choices; ...; ln = ln choices }
    ]}
    and [let laws (_ : (module Choices)) : unit Law.t each = ()] without laws.
*)
let laws_binding laws =
  match laws with
  | [] ->
      let choices = P.Typ.package (lid "Choices") in
      P.Str.value "laws"
        (P.Exp.fun_ ~return:laws_type
           [ param (P.Pat.constraint_ P.Pat.any choices) ]
           P.Exp.unit)
  | laws ->
      let choices = variable laws "choices" in
      P.Str.value "laws"
        (P.Exp.fun_
           [ param (P.Pat.var choices) ]
           (P.Exp.record
              (List.map
                 (fun law ->
                   ( lid law.l_field,
                     P.Exp.apply (P.Exp.var law.l_field)
                       [ (Nolabel, P.Exp.var choices) ] ))
                 laws)))

(** {[
      module Laws_gen_U = U
      ...
    ]} *)
let alias_bindings (data : D.laws) =
  List.map
    (fun (alias, global) -> P.Str.module_ alias (P.Mod.ident (lid global)))
    data.aliases

(* The file *)

let top_laws items =
  List.filter_map (function Law law -> Some law | Scope _ -> None) items

(* The laws file, of the shape above *)
let implementation (data : D.laws) =
  let items = items ~qualifier:[] ~display:[] ~frames:[] data.items in
  let laws = laws_of_items items in
  check_names laws;
  check_choices items;
  (* The fields for the parameters of functors in the choice module types
     must not shadow the parameter of [Instantiate]. *)
  let choice =
    fresh
      (ref
         (String.Set.of_list
            (List.concat_map
               (fun frame -> List.map fst frame.f_scope.scope_params)
               (frames_of_items items))))
      "Choice"
  in
  let law_module =
    P.Str.module_ "Law"
      (P.Mod.apply
         (P.Mod.ident (ldot "CamlinternalLaw" "Make"))
         (P.Mod.ident (lid choice)))
  in
  let instantiate =
    P.Mod.functor_ choice
      (P.Mty.ident (ldot "CamlinternalLaw" "Choice"))
      (P.Mod.structure
         (law_module
          :: List.map
               (fun (name, mty) -> P.Str.modtype name mty)
               (module_types choice items)
         @ List.map law_binding laws
         @ [ laws_binding laws ]))
  in
  (* Unused parameters of laws in clauses *)
  (P.Str.warning "-27" :: alias_bindings data)
  @ (P.Str.type_ (each laws) :: each_values laws)
  @ List.map (fun law -> P.Str.type_ (input_declaration law)) (top_laws items)
  @ [ P.Str.module_ "Instantiate" instantiate ]
end

let bad ~prog ~spec ~usage msg =
  let usage = Arg.usage_string spec usage in
  raise (Arg.Bad (Printf.sprintf "%s: %s\n%s" prog msg usage))

type format = Laws_file

let formats = ["laws-file", Laws_file]

type object_file =
  | Cmo
  | Cmx

let object_file_of_filename file =
  if Filename.check_suffix file ".cmo"
  then Some Cmo
  else if Filename.check_suffix file ".cmx"
  then Some Cmx
  else None

let laws_of_object_file object_file file =
  match object_file with
  | Cmo -> (Cmo_io.read_cmo file).cu_laws
  | Cmx ->
    let ui, _crc = Compilenv.read_unit_info file in
    Option.map (File_sections.get ui.ui_file_sections) ui.ui_laws

let extract_law_file ~output object_file file =
  match laws_of_object_file object_file file with
  | None ->
    Location.raise_errorf ~loc:(Location.in_file file)
      "%a records no laws data"
      Location.Doc.filename file
  | Some laws -> (
    (* [Pprintast] escapes keywords, which needs the keyword table. *)
    Lexer.init ();
    let contents =
      Format.asprintf "%a@." Pprintast.structure
        (Laws_file.implementation (Laws_data.Serializable.laws laws))
    in
    match output with
    | None -> print_string contents
    | Some output ->
      Out_channel.with_open_bin output (fun oc ->
          Out_channel.output_string oc contents;
          Out_channel.close oc))

let extract ~prog argv =
  let format = ref None in
  let output = ref None in
  let files = ref [] in
  let usage =
    Printf.sprintf
      "Usage: %s -format <format> [-o <file>] <unit>.cmo|<unit>.cmx\n\
       Extract the laws of a compiled unit.\n\
       Options are:"
      prog
  in
  let spec =
    Arg.align
      [ ( "-format",
          Arg.Symbol
            ( List.map fst formats,
              fun s -> format := Some (List.assoc s formats) ),
          " Which laws to extract" );
        ( "-o",
          Arg.String (fun file -> output := Some file),
          "<file> Write to <file> instead of standard output" ) ]
  in
  let fail msg = bad ~prog ~spec ~usage msg in
  Arg.parse_argv ~current:(ref 0) argv spec
    (fun file -> files := file :: !files)
    usage;
  match !format, !files with
  | None, _ -> fail "expected -format"
  | Some Laws_file, [file] -> (
    match object_file_of_filename file with
    | Some object_file -> extract_law_file ~output:!output object_file file
    | None -> fail (Printf.sprintf "%s is not a .cmo or .cmx file" file))
  | Some Laws_file, _ -> fail "expected exactly one object file"

let commands = ["extract", (extract, "Extract the laws of a compiled unit")]

let usage =
  "Usage: ocamllaws <command> [<options>]\nCommands are:\n"
  ^ String.concat ""
      (List.map
         (fun (name, (_, doc)) -> Printf.sprintf "  %s  %s\n" name doc)
         commands)
  ^ "Run 'ocamllaws <command> -help' for the options of a command.\n"

let main () =
  match Array.to_list Sys.argv with
  | _ :: ("-help" | "--help") :: _ -> raise (Arg.Help usage)
  | _ :: name :: _ -> (
    match List.assoc_opt name commands with
    | Some (run, _) ->
      let argv = Array.sub Sys.argv 1 (Array.length Sys.argv - 1) in
      let prog = "ocamllaws " ^ name in
      argv.(0) <- prog;
      run ~prog argv
    | None ->
      let msg = Printf.sprintf "ocamllaws: unknown command %s\n%s" name usage in
      raise (Arg.Bad msg))
  | _ -> raise (Arg.Bad ("ocamllaws: expected a command\n" ^ usage))

let () =
  try main () with
  | Arg.Help msg ->
    print_string msg;
    exit 0
  | Arg.Bad msg ->
    prerr_string msg;
    exit 2
  | exn ->
    Location.report_exception Format.err_formatter exn;
    exit 2
