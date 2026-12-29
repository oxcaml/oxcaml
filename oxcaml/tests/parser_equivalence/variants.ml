(* Subjects other than the hand-written parser, for checking that the tests find
   differences: Menhir itself (no difference), a Menhir parser built from a
   grammar with changed precedences, and wrappers around Menhir that introduce
   bugs of the kinds that a hand-written parser might have. *)

open Harness
open Parser_token

(* Menhir raises [Parsing.Parse_error] and [Syntaxerr.Escape_error], which
   [Parse] turns into [Syntaxerr.Error], as the hand-written parser raises
   directly. *)
let strict_errors (p : 'a parser) : 'a parser =
 fun tokfn lexbuf ->
  try p tokfn lexbuf
  with Parsing.Parse_error | Syntaxerr.Escape_error ->
    raise (Syntaxerr.Error (Syntaxerr.Other (Location.curr lexbuf)))

let menhir_strict =
  { name = "menhir"; parse = (fun e -> strict_errors (menhir.parse e)) }

let mutant_grammar =
  let parse : type a. a entry -> a parser = function
    | Implementation -> Parser_mutant.implementation
    | Interface -> Parser_mutant.interface
    | Toplevel_phrase -> Parser_mutant.toplevel_phrase
    | Use_file -> Parser_mutant.use_file
    | Module_type -> Parser_mutant.parse_module_type
    | Module_expr -> Parser_mutant.parse_module_expr
    | Core_type -> Parser_mutant.parse_core_type
    | Expression -> Parser_mutant.parse_expression
    | Pattern -> Parser_mutant.parse_pattern
    | Constr_longident -> Parser_mutant.parse_constr_longident
    | Val_longident -> Parser_mutant.parse_val_longident
    | Mty_longident -> Parser_mutant.parse_mty_longident
    | Mod_ext_longident -> Parser_mutant.parse_mod_ext_longident
    | Mod_longident -> Parser_mutant.parse_mod_longident
    | Any_longident -> Parser_mutant.parse_any_longident
    | Unprefixed_compilation_unit ->
      Parser_mutant.parse_unprefixed_compilation_unit
  in
  { name = "mutant-grammar"; parse = (fun e -> strict_errors (parse e)) }

(* Bugs in the trees: applied with a mapper to the result of Menhir. *)
let tree_bugs =
  let open Parsetree in
  let super = Ast_mapper.default_mapper in
  let typ m t =
    let t = super.typ m t in
    match t.ptyp_desc with
    | Ptyp_arrow (Optional _, _, _, _, _) ->
      (* A wrong ghostness. *)
      { t with ptyp_loc = { t.ptyp_loc with loc_ghost = true } }
    | _ -> t
  in
  let expr m e =
    let e = super.expr m e in
    match e.pexp_desc with
    | Pexp_constraint _ -> { e with pexp_loc_stack = [] }
    (* A lost [loc_stack], which Printast does not show. *)
    | _ -> e
  in
  let value_binding m vb =
    let vb = super.value_binding m vb in
    (* Attributes in the wrong order. *)
    { vb with pvb_attributes = List.rev vb.pvb_attributes }
  in
  { super with typ; expr; value_binding }

let map_tree : type a. a entry -> a -> a =
 fun e v ->
  let m = tree_bugs in
  match e with
  | Implementation -> m.structure m v
  | Interface -> m.signature m v
  | Toplevel_phrase -> (
    match v with
    | Parsetree.Ptop_def s -> Parsetree.Ptop_def (m.structure m s)
    | d -> d)
  | Use_file ->
    List.map
      (function
        | Parsetree.Ptop_def s -> Parsetree.Ptop_def (m.structure m s) | d -> d)
      v
  | Module_type -> m.module_type m v
  | Module_expr -> m.module_expr m v
  | Core_type -> m.typ m v
  | Expression -> m.expr m v
  | Pattern -> m.pat m v
  | Constr_longident -> v
  | Val_longident -> v
  | Mty_longident -> v
  | Mod_ext_longident -> v
  | Mod_longident -> v
  | Any_longident -> v
  | Unprefixed_compilation_unit -> v

let tree_bug =
  { name = "tree-bugs";
    parse =
      (fun e tokfn lexbuf -> map_tree e (menhir_strict.parse e tokfn lexbuf))
  }

(* Bugs in the handling of tokens: applied to the token stream that Menhir sees.
   [PLUSDOT] is read as [PLUS]; a [BAR] after [FUNCTION] is dropped (it is
   optional, so this only changes locations); [LESSMINUS] is read as
   [COLONEQUAL]. *)
let token_bug =
  let wrap tokfn =
    let prev = ref EOF in
    let rec next lexbuf =
      let t = tokfn lexbuf in
      let p = !prev in
      prev := t;
      match t with
      | PLUSDOT -> PLUS
      | LESSMINUS -> COLONEQUAL
      | BAR when p = FUNCTION -> next lexbuf
      | t -> t
    in
    next
  in
  { name = "token-bugs";
    parse = (fun e tokfn lexbuf -> menhir_strict.parse e (wrap tokfn) lexbuf)
  }

(* Reads one token too many after a [toplevel_phrase], and errors two tokens
   late (the latter is only reported as a statistic). *)
let lookahead_bug =
  let parse : type a. a entry -> a parser =
   fun e tokfn lexbuf ->
    match menhir_strict.parse e tokfn lexbuf with
    | v ->
      (match e with Toplevel_phrase -> ignore (tokfn lexbuf) | _ -> ());
      v
    | exception (Syntaxerr.Error _ as exn) ->
      (try
         ignore (tokfn lexbuf);
         ignore (tokfn lexbuf)
       with _ -> ());
      raise exn
  in
  { name = "lookahead-bugs"; parse }

(* Menhir, read by toplevels that skip to [;;] after a syntax error like the
   toplevel, but also over lexer errors (a bug that resumes elsewhere), or over
   one more phrase (a bug that loses a phrase). See
   [Harness.toplevel_driver]. *)
let toplevel_skips_lexer_errors =
  { name = "toplevel-skips-lexer-errors"; parse = menhir_strict.parse }

let toplevel_loses_phrase =
  { name = "toplevel-loses-phrase"; parse = menhir_strict.parse }

(* Menhir, read by a toplevel that forgets the comments read while skipping to
   [;;] after an error. *)
let toplevel_forgets_comments =
  { name = "toplevel-forgets-comments"; parse = menhir_strict.parse }

(* Default trees, for building recovering parsers from strict ones. *)
let dummy : type a. a entry -> a =
  let open Ast_helper in
  function
  | Implementation -> []
  | Interface -> Ast_helper.Sg.mk []
  | Toplevel_phrase -> Parsetree.Ptop_def []
  | Use_file -> []
  | Module_type -> Mty.signature (Sg.mk [])
  | Module_expr -> Mod.structure []
  | Core_type -> Typ.any None
  | Expression -> Exp.unreachable ()
  | Pattern -> Pat.any ()
  | Constr_longident -> Longident.Lident "_"
  | Val_longident -> Longident.Lident "_"
  | Mty_longident -> Longident.Lident "_"
  | Mod_ext_longident -> Longident.Lident "_"
  | Mod_longident -> Longident.Lident "_"
  | Any_longident -> Longident.Lident "_"
  | Unprefixed_compilation_unit -> Compilation_unit.of_string "Dummy"

(* A recovering parser that satisfies the properties: the strict parser, which
   stops at the first error. *)
let recovering_of_strict (s : subject) =
  let recover : type a. a entry -> (a * exn list) parser =
   fun e tokfn lexbuf ->
    match s.parse e tokfn lexbuf with
    | v -> v, []
    | exception End_of_file -> raise End_of_file
    | exception exn -> dummy e, [exn]
  in
  { rname = s.name ^ "-recovering"; recover }

(* A recovering parser with bugs: it forgets the error when the input ends with
   [EOF] right after it, and reports a second, earlier error after the first
   when the error is on a [RPAREN]. *)
let buggy_recovering (s : subject) =
  let recover : type a. a entry -> (a * exn list) parser =
   fun e tokfn lexbuf ->
    let last = ref EOF in
    let tokfn lb =
      let t = tokfn lb in
      last := t;
      t
    in
    match s.parse e tokfn lexbuf with
    | v -> v, []
    | exception End_of_file -> raise End_of_file
    | exception exn -> (
      match !last with
      | EOF -> dummy e, []
      | RPAREN ->
        let earlier =
          Syntaxerr.Error (Syntaxerr.Other (Location.in_file "_none_"))
        in
        dummy e, [exn; earlier]
      | _ -> dummy e, [exn])
  in
  { rname = s.name ^ "-buggy-recovering"; recover }
