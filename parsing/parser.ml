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

(* A recursive-descent parser for the language of [parser.mly].

   Each parsing function is named after the nonterminal of [parser.mly] that
   it recognizes, and returns the same semantic value, with the same
   locations. Its argument is the state [p], whose current token is the first
   one of the construct, and it returns with the first token that follows the
   construct as the current token.

   Positions follow Menhir's conventions: [$startpos] is the start of the
   first token of a construct, or the end of the previous token if the
   construct begins with something empty; [$symbolstartpos] skips the leading
   empty symbols; [$endpos] is the end of the last token that was consumed
   ([p.prev_endp] once the construct is parsed).

   Errors are handled as described in [Parser_state]: an unexpected token is
   reported, and parsing goes on as if what was expected was there, which
   leaves holes in the parsetree. With the strict entry points, the first
   error is raised instead. *)

[@@@ocaml.warning "-60"] module Str = Ast_helper.Str (* For ocamldep *)
[@@@ocaml.warning "+60"]

include Parser_token
open Asttypes
open Longident
open Parsetree
open Ast_helper
open Docstrings
open Docstrings.WithMenhir
open Parser_types
open Parser_actions
open Parser_state

(* Locations *)

(* [sloc p startp] is the Menhir location [$sloc] of a construct that started
   at [startp], once it is parsed. *)
let sloc p startp = span p startp

let loc_of p startp = make_loc (span p startp)

(* Parses something with [f] and gives it the location of the tokens that it
   consumed ([mkrhs] in [parser.mly]). If it consumed nothing, it is a hole
   after an error, located as such. *)
let with_rhs p f =
  let startp = p.startp and index = p.index in
  let x = f p in
  if p.index = index then mkloc x (hole_loc p) else mkrhs x (span p startp)

(* Holes, which stand for what is missing after an error. They have a ghost
   location, which is empty and before the current token. *)

let hole_name = "_"

let expr_hole p = Exp.hole ~loc:(hole_loc p) ()

let pat_hole p = Pat.any ~loc:(hole_loc p) ()

let typ_hole p = Typ.any ~loc:(hole_loc p) None

let mod_hole p = Mod.hole ~loc:(hole_loc p) ()

let mty_hole p =
  let loc = hole_loc p in
  Mty.signature ~loc { psg_items = []; psg_modalities = []; psg_loc = loc }

let name_hole p = mkloc hole_name (hole_loc p)

let lid_hole p = mkloc (Lident hole_name) (hole_loc p)

(* Expected constructs, for error messages. All are here, so that the same
   thing is always called the same. *)

let an_attribute_name = Syntaxerr.Construct "an attribute name"
let a_class_expression = Syntaxerr.Construct "a class expression"
let a_class_field = Syntaxerr.Construct "a class field"
let a_class_name = Syntaxerr.Construct "a class name"
let a_class_type = Syntaxerr.Construct "a class type"
let a_constant = Syntaxerr.Construct "a constant"
let a_constructor = Syntaxerr.Construct "a constructor"
let an_expression = Syntaxerr.Construct "an expression"
let a_field_declaration = Syntaxerr.Construct "a field declaration"
let a_field_name = Syntaxerr.Construct "a field name"
let an_identifier = Syntaxerr.Construct "an identifier"
let a_kind = Syntaxerr.Construct "a kind"
let a_kind_name = Syntaxerr.Construct "a kind name"
let a_label = Syntaxerr.Construct "a label"
let a_law_name = Syntaxerr.Construct "a law name"
let a_method_name = Syntaxerr.Construct "a method name"
let a_modality = Syntaxerr.Construct "a modality"
let a_mode = Syntaxerr.Construct "a mode"
let a_module_expression = Syntaxerr.Construct "a module expression"
let a_module_name = Syntaxerr.Construct "a module name"
let a_module_path = Syntaxerr.Construct "a module path"
let a_module_type = Syntaxerr.Construct "a module type"
let a_module_type_name = Syntaxerr.Construct "a module type name"
let a_number = Syntaxerr.Construct "a number"
let an_operator = Syntaxerr.Construct "an operator"
let a_parameter = Syntaxerr.Construct "a parameter"
let a_pattern = Syntaxerr.Construct "a pattern"
let a_signature_item = Syntaxerr.Construct "a specification"
let a_string = Syntaxerr.Construct "a string"
let a_structure_item = Syntaxerr.Construct "a definition"
let the_end_of_the_input = Syntaxerr.Construct "the end of the input"
let a_type = Syntaxerr.Construct "a type"
let a_type_constructor = Syntaxerr.Construct "a type constructor"
let a_type_name = Syntaxerr.Construct "a type name"
let a_type_parameter = Syntaxerr.Construct "a type parameter"
let a_type_variable = Syntaxerr.Construct "a type variable"
let a_type_variance =
  Syntaxerr.Construct "a variance (+, -) or injectivity (!) annotation"
let a_variant_tag = Syntaxerr.Construct "a polymorphic variant tag"

let sym token = Syntaxerr.Symbol (token_text token)

(* Combinators *)

(* Runs [f] while the tokens that satisfy [wanted] are never skipped. *)
let expecting p wanted f =
  let frames = push p (Expects wanted) in
  let x = f p in
  pop p frames;
  x

(* [required p expected ~starts ~hole f] parses with [f] what starts with a
   token that satisfies [starts]. If the current token doesn't, it is reported,
   and skipped if it is alone in the way (and not wanted by an enclosing
   construct); otherwise [hole p] stands for what is missing. *)
let required p expected ~starts ~hole f =
  if starts p.token then f p
  else begin
    unexpected p expected;
    if (not (wanted p)) && starts (peek p 1) then begin
      skip p;
      if starts p.token then f p else hole p
    end
    else hole p
  end

(* [repeat p ~starts f] parses a possibly empty list of things that start with
   a token that satisfies [starts]. *)
let repeat p ~starts f =
  let rec loop acc =
    if starts p.token then begin
      let index = p.index in
      let x = f p in
      if p.index = index then List.rev (x :: acc) else loop (x :: acc)
    end
    else List.rev acc
  in
  loop []

(* [separated p ~sep f] parses a nonempty list of things separated by [sep]. *)
let separated p ~sep f =
  let rec loop acc =
    if accept p sep then loop (f p :: acc) else List.rev acc
  in
  let first = f p in
  loop [first]

let is_token token t = t == token

(* [semi_list p ~starts f] parses a nonempty list of things separated or
   terminated by [;] ([separated_or_terminated_nonempty_list(SEMI, X)]).
   While a thing is parsed, the [;] that follows it is never skipped. *)
let semi_list p ~starts f =
  let rec loop acc =
    let x = expecting p (is_token SEMI) f in
    if accept p SEMI && starts p.token then loop (x :: acc)
    else List.rev (x :: acc)
  in
  loop []

(* The location of an item that started at [startp], once it is parsed, and
   its documentation ([symbol_docs $sloc]). *)
let item_loc_docs p startp =
  let loc = sloc p startp in
  make_loc loc, symbol_docs loc

(* [at_eof f p] parses with [f] what must be followed by the end of the
   input. If it isn't, the error says that [expected] (by default the end of
   the input) or one of the tokens [continuations] were expected. *)
let at_eof ?(continuations = []) ?(expected = [the_end_of_the_input]) f p =
  let x = f p in
  if p.token != EOF then begin
    unexpected p (List.map sym continuations @ expected);
    resync p ~until:(is_token EOF)
  end;
  x


let starts_attribute = function LBRACKETAT -> true | _ -> false

let starts_post_item_attribute = function LBRACKETATAT -> true | _ -> false

let starts_floating_attribute = function LBRACKETATATAT -> true | _ -> false

let starts_extension = function
  | LBRACKETPERCENT | QUOTED_STRING_EXPR _ -> true
  | _ -> false

let starts_item_extension = function
  | LBRACKETPERCENTPERCENT | QUOTED_STRING_ITEM _ -> true
  | _ -> false

let starts_value_constant = function
  | INT _ | CHAR _ | STRING _ | FLOAT _ -> true
  | _ -> false

let starts_unboxed_constant = function
  | HASH_INT _ | HASH_FLOAT _ | HASH_CHAR _ -> true
  | _ -> false

let starts_constant token =
  starts_value_constant token || starts_unboxed_constant token

let is_lident = function LIDENT _ -> true | _ -> false

let is_uident = function UIDENT _ -> true | _ -> false

let is_ident = function LIDENT _ | UIDENT _ -> true | _ -> false

(* Operators: [operator] without the [DOTOP] forms *)

let infix_operator = function
  | INFIXOP0 op | INFIXOP1 op | INFIXOP2 op | INFIXOP3 op | INFIXOP4 op ->
    Some op
  | AT -> Some "@"
  | ATAT -> Some "@@"
  | MOD -> Some "mod"
  | PLUS -> Some "+"
  | PLUSDOT -> Some "+."
  | PLUSEQ -> Some "+="
  | MINUS -> Some "-"
  | MINUSDOT -> Some "-."
  | STAR -> Some "*"
  | PERCENT -> Some "%"
  | EQUAL -> Some "="
  | LESS -> Some "<"
  | GREATER -> Some ">"
  | OR -> Some "or"
  | BARBAR -> Some "||"
  | AMPERSAND -> Some "&"
  | AMPERAMPER -> Some "&&"
  | COLONEQUAL -> Some ":="
  | _ -> None

let simple_operator = function
  | PREFIXOP op | LETOP op | ANDOP op | HASHOP op -> Some op
  | BANG -> Some "!"
  | token -> infix_operator token

let starts_operator = function
  | DOTOP _ -> true
  | token -> Option.is_some (simple_operator token)

(* The first tokens of a toplevel directive argument *)
let starts_toplevel_directive_argument = function
  | STRING _ | INT _ | LPAREN | FALSE | TRUE -> true
  | token -> is_ident token



(* Core types, modes and modalities, jkinds (parser.mly 4138-4232, 4578-5237)
   and [newtypes] (3678-3690). *)

let starts_atomic_type = function
  | QUOTE | UNDERSCORE | LIDENT _ | UIDENT _ | LPAREN | LBRACKET
  | LBRACKETGREATER | LBRACKETLESS | LESS | HASH | HASHLPAREN
  | LESSLBRACKET | DOLLAR ->
    true
  | token -> starts_extension token

let starts_core_type = function
  | OPTLABEL _ | QUESTION -> true
  | token -> starts_atomic_type token

(* The delimited types that can follow [M.] *)
let starts_local_open_type = function
  | LPAREN | LBRACKET | LBRACKETGREATER | LBRACKETLESS | HASHLPAREN
  | LESSLBRACKET ->
    true
  | _ -> false

let starts_mode = function
  | LIDENT _ | QUOTE | LBRACKETLESS | LBRACKETGREATER -> true
  | _ -> false

let starts_newtype = function LIDENT _ | LPAREN -> true | _ -> false

let starts_jkind = function
  | LIDENT _ | UIDENT _ | KIND_OF | UNDERSCORE | LPAREN -> true
  | _ -> false



(* Patterns (parser.mly 3691-3970) and the pattern forms of function
   parameters and let bindings (2754-2837). *)

let starts_signed_constant = function
  | MINUS | PLUS -> true
  | token -> starts_constant token

let starts_simple_pattern = function
  | LIDENT _ | UIDENT _ | LPAREN | UNDERSCORE | TRUE | FALSE
  | LBRACKET | LBRACKETBAR | LBRACKETCOLON | LBRACE | HASHLBRACE | HASHLPAREN
  | HASHFALSE | HASHTRUE | BACKQUOTE | HASH | HASH_SUFFIX -> true
  | token -> starts_signed_constant token || starts_extension token

(* [pattern_gen] *)
let starts_pattern_gen = function
  | LAZY | DEREF | ADDR | ADDR_IMM -> true
  | token -> starts_simple_pattern token

let starts_pattern = function
  | EXCEPTION | EFFECT | TILDE | LABEL _ -> true
  | token -> starts_pattern_gen token

(* [labeled_simple_pattern], a function parameter *)
let starts_labeled_simple_pattern = function
  | QUESTION | OPTLABEL _ | TILDE | LABEL _ -> true
  | token -> starts_simple_pattern token

(* The tokens that continue a pattern: its operators. *)
let continues_pattern = function
  | AS | BAR | COMMA | LBRACKETAT | COLONCOLON -> true
  | _ -> false

let starts_labeled_tuple_pattern_element = function
  | TILDE | LABEL _ -> true
  | _ -> false



let starts_simple_expr = function
  | LPAREN | LBRACE | LBRACELESS | LBRACKET | LBRACKETBAR | LBRACKETCOLON
  | BEGIN | NEW | OBJECT | LIDENT _ | UIDENT _ | TRUE | FALSE | HASHTRUE
  | HASHFALSE | BACKQUOTE | PREFIXOP _ | BANG | HASHLPAREN | HASHLBRACE
  | DOLLAR | LESSLBRACKET | UNDERSCORE | METAOCAML_ESCAPE
  | METAOCAML_BRACKET_OPEN ->
    true
  | token -> starts_constant token || starts_extension token

let starts_labeled_simple_expr = function
  | LABEL _ | OPTLABEL _ | TILDE | QUESTION -> true
  | token -> starts_simple_expr token

(* The first tokens of [seq_expr], [fun_expr] and [expr] *)
let starts_expr = function
  | LET | LETOP _ | MATCH | TRY | OVERWRITE | IF | WHILE | FOR | ASSERT | LAZY
  | FUN | FUNCTION | EXCLAVE | STACK | BORROW | MINUS | MINUSDOT | PLUS
  | PLUSDOT | LABEL _ | TILDE ->
    true
  | token -> starts_simple_expr token



let starts_fun_param token =
  token == LPAREN || starts_labeled_simple_pattern token



(* Modules, structures, signatures and the entry points that read them. *)

let starts_module_expr = function
  | STRUCT | FUNCTOR | LPAREN | UIDENT _ | UNDERSCORE -> true
  | token -> starts_extension token

let starts_module_type_atomic = function
  | SIG | LPAREN | UIDENT _ | LIDENT _ -> true
  | _ -> false

let starts_module_type = function
  | FUNCTOR | MODULE -> true
  | token -> starts_module_type_atomic token || starts_extension token

(* The items that both structures and signatures can contain. *)
let starts_common_item = function
  | EXTERNAL | VAL | TYPE | EXCEPTION | MODULE | OPEN | INCLUDE | CLASS
  | LBRACKETATATAT | KIND | LAW -> true
  | token -> starts_item_extension token

let starts_structure_item = function
  | LET -> true
  | token -> starts_common_item token

let starts_signature_item = starts_common_item

(* The tokens that an enclosing list of definitions is waiting for: the start
   of the next definition, or [;;]. *)
let starts_structure_element token =
  token == SEMISEMI || starts_structure_item token

let starts_signature_element token =
  token == SEMISEMI || starts_signature_item token

let starts_directive = function
  | HASH | HASH_SUFFIX -> true
  | _ -> false



(* Declarations: value and primitive descriptions, type declarations and
   their kinds, constructors and labels, exceptions, type extensions, [with]
   constraints, jkind declarations and laws. *)

let starts_type_parameter = function
  | PLUS | MINUS | BANG | INFIXOP2 _ | PREFIXOP _ | QUOTE | UNDERSCORE -> true
  | _ -> false

(* Tokens that can start a [constr_ident]. *)
let starts_constr_ident = function
  | UIDENT _ | TRUE | FALSE | LPAREN | LBRACKET -> true
  | _ -> false

let starts_label_declaration = function
  | LIDENT _ | MUTABLE | INHERIT -> true
  | _ -> false

(* Whether the token can follow the kind of a type declaration (or its name,
   if it has no kind), so that it isn't worth an error message about the
   declaration. *)
let may_follow_type_kind = function
  | CONSTRAINT | AND | LBRACKETATAT | SEMISEMI | EOF | HASH -> true
  | token -> starts_structure_item token



let constant_hole p = Const.mk ~loc:(hole_loc p) (Pconst_integer ("0", None))

let value_constant_desc = function
  | INT (n, m) -> Some (Pconst_integer (n, m))
  | CHAR c -> Some (Pconst_char c)
  | STRING (s, strloc, d) -> Some (Pconst_string (s, strloc, d))
  | FLOAT (f, m) -> Some (Pconst_float (f, m))
  | _ -> None

(* [unboxed_int] of [Parser_actions], which rejects a literal without suffix *)
let unboxed_int_desc p sloc int_loc sign ((n, _) as literal) =
  protect p
    ~default:(fun () -> Pconst_integer (with_sign sign n, None))
    (fun () -> unboxed_int sloc int_loc sign literal)

(* Whether the token at offset [n] (0 is the current token) is the [(] of
   [( operator )]. An operator that can also start what a parenthesis may
   contain there ([starts_inner], e.g. [starts_expr] for [(- x)] or
   [(let* x = e in e)]) must be followed by [)]. *)
let paren_operator_at p n ~starts_inner =
  match peek p n with
  | LPAREN ->
    let op = peek p (n + 1) in
    starts_operator op
    && ((not (starts_inner op)) || peek p (n + 2) == RPAREN)
  | _ -> false

(* The token [(] of [(::)] *)
let paren_coloncolon_at p n =
  peek p n == LPAREN && peek p (n + 1) == COLONCOLON

(* [single_attr_id] of [parser.mly]: identifiers and most keywords. Unlike the
   keywords of [Parser_state.describe], it leaves out [mod], [exclave_],
   [implies_], [kind_], [kind_of_], [law_], [overwrite_] and [stack_]. *)
let single_attr_id = function
  | LIDENT s | UIDENT s -> Some s
  | ADDR -> Some "addr_"
  | ADDR_IMM -> Some "addr_imm_"
  | AND -> Some "and"
  | AS -> Some "as"
  | ASSERT -> Some "assert"
  | BEGIN -> Some "begin"
  | BORROW -> Some "borrow_"
  | CLASS -> Some "class"
  | CONSTRAINT -> Some "constraint"
  | DEREF -> Some "deref_"
  | DO -> Some "do"
  | DONE -> Some "done"
  | DOWNTO -> Some "downto"
  | EFFECT -> Some "effect"
  | ELSE -> Some "else"
  | END -> Some "end"
  | EXCEPTION -> Some "exception"
  | EXTERNAL -> Some "external"
  | FALSE -> Some "false"
  | FOR -> Some "for"
  | FUN -> Some "fun"
  | FUNCTION -> Some "function"
  | FUNCTOR -> Some "functor"
  | IF -> Some "if"
  | IN -> Some "in"
  | INCLUDE -> Some "include"
  | INHERIT -> Some "inherit"
  | INITIALIZER -> Some "initializer"
  | LAYOUT -> Some "layout_"
  | LAZY -> Some "lazy"
  | LET -> Some "let"
  | MATCH -> Some "match"
  | METHOD -> Some "method"
  | MODULE -> Some "module"
  | MUTABLE -> Some "mutable"
  | NEW -> Some "new"
  | NONREC -> Some "nonrec"
  | OBJECT -> Some "object"
  | OF -> Some "of"
  | OPEN -> Some "open"
  | OR -> Some "or"
  | POLY -> Some "poly_"
  | PRIVATE -> Some "private"
  | REC -> Some "rec"
  | REPR -> Some "repr_"
  | SIG -> Some "sig"
  | STRUCT -> Some "struct"
  | THEN -> Some "then"
  | TO -> Some "to"
  | TRUE -> Some "true"
  | TRY -> Some "try"
  | TYPE -> Some "type"
  | VAL -> Some "val"
  | VIRTUAL -> Some "virtual"
  | WHEN -> Some "when"
  | WHILE -> Some "while"
  | WITH -> Some "with"
  | _ -> None

(* Long identifiers *)

(* [dot_longident p ~startp prefix final]: the current token is the [.] that
   follows the module path [prefix], which started at [startp]. Parses the [.]
   and the last component with [final], and returns [prefix.final] with the
   locations of [ldot] ([mk_longident] in [parser.mly]). *)
let dot_longident p ~startp prefix final =
  let prefix_loc = span p startp in
  advance p;
  let name_startp = p.startp in
  let name = final p in
  ldot prefix prefix_loc name (span p name_startp)

(* [with_rhs p f] for a name parsed by [f] that can be missing ([val_ident],
   [ident]...): if it is ([hole_name]), its location is ghost. *)
let name_rhs p f =
  let startp = p.startp in
  let name = f p in
  if name == hole_name then ghrhs name (span p startp)
  else mkrhs name (span p startp)

(* From the header of [parser.mly] *)

let mk_directive_arg ~loc k = { pdira_desc = k; pdira_loc = make_loc loc }

let mk_directive ~loc name arg =
  Ptop_dir { pdir_name = name; pdir_arg = arg; pdir_loc = make_loc loc }

(* The parsing functions that don't depend on the rest of the parser *)

(* Constants *)

let value_constant p =
  match value_constant_desc p.token with
  | Some desc ->
    let startp = p.startp in
    advance p;
    mkconst ~loc:(sloc p startp) desc
  | None ->
    unexpected p [a_constant];
    constant_hole p

let unboxed_constant p =
  let startp = p.startp in
  match p.token with
  | HASH_INT n ->
    advance p;
    let loc = sloc p startp in
    mkconst ~loc (unboxed_int_desc p loc loc Positive n)
  | HASH_FLOAT f ->
    advance p;
    mkconst ~loc:(sloc p startp) (unboxed_float Positive f)
  | HASH_CHAR c ->
    advance p;
    mkconst ~loc:(sloc p startp) (Pconst_untagged_char c)
  | _ ->
    unexpected p [a_constant];
    constant_hole p

let constant p =
  if starts_unboxed_constant p.token then unboxed_constant p
  else value_constant p

(* A signed number, possibly unboxed: the current token is [-] or [+]. *)
let signed_number p =
  let startp = p.startp in
  let sign = if p.token == MINUS then Negative else Positive in
  advance p;
  let number_startp = p.startp in
  let number desc =
    advance p;
    mkconst ~loc:(sloc p startp) desc
  in
  match p.token with
  | INT (n, m) -> number (Pconst_integer (with_sign sign n, m))
  | FLOAT (f, m) -> number (Pconst_float (with_sign sign f, m))
  | HASH_INT n ->
    advance p;
    let loc = sloc p startp in
    mkconst ~loc (unboxed_int_desc p loc (sloc p number_startp) sign n)
  | HASH_FLOAT f -> number (unboxed_float sign f)
  | _ ->
    unexpected p [a_number];
    constant_hole p

let signed_constant p =
  match p.token with
  | MINUS | PLUS -> signed_number p
  | token when starts_unboxed_constant token -> unboxed_constant p
  | _ -> value_constant p

(* Identifiers *)

(* The string of a token that [of_token] accepts, which is consumed; otherwise
   reports [expected] and returns [hole_name]. *)
let string_token p expected of_token =
  match of_token p.token with
  | Some s ->
    advance p;
    s
  | None ->
    unexpected p [expected];
    hole_name

let ident p =
  string_token p an_identifier (function
    | UIDENT s | LIDENT s -> Some s
    | _ -> None)

(* A [LIDENT] or a [UIDENT]; [expected] describes it in error messages. *)
let lident p expected =
  string_token p expected (function LIDENT s -> Some s | _ -> None)

let uident p expected =
  string_token p expected (function UIDENT s -> Some s | _ -> None)

(* [mkrhs(LIDENT)] *)
let lident_loc p expected = name_rhs p (fun p -> lident p expected)

let index_mod p =
  if accept p SEMI then begin
    expect p DOTDOT;
    ";.."
  end
  else ""

let operator p =
  match p.token with
  | DOTOP op ->
    advance p;
    let bracket opening closer right =
      let index = delimited p ~opening closer index_mod in
      let assign = if accept p LESSMINUS then "<-" else "" in
      String.concat "" ["."; op; opening; index; right; assign]
    in
    begin match p.token with
    | LPAREN -> bracket "(" RPAREN ")"
    | LBRACKET -> bracket "[" RBRACKET "]"
    | LBRACE -> bracket "{" RBRACE "}"
    | _ ->
      unexpected p [sym LPAREN; sym LBRACKET; sym LBRACE];
      "." ^ op
    end
  | _ -> string_token p an_operator simple_operator

let val_extra_ident p =
  match p.token with
  | LPAREN ->
    delimited p ~opening:"(" RPAREN (fun p ->
        if starts_operator p.token then operator p
        else begin
          unexpected p [an_operator];
          hole_name
        end)
  | _ ->
    unexpected p [an_identifier];
    hole_name

let val_ident p =
  match p.token with
  | LPAREN -> val_extra_ident p
  | _ -> lident p an_identifier

(* [constr_extra_ident]: [(::)] *)
let constr_extra_ident p =
  match p.token with
  | LPAREN ->
    delimited p ~opening:"(" RPAREN (fun p -> expect p COLONCOLON);
    "::"
  | _ ->
    unexpected p [a_constructor];
    hole_name

let constr_extra_nonprefix_ident p =
  match p.token with
  | LBRACKET ->
    advance p;
    expect p RBRACKET;
    "[]"
  | LPAREN ->
    advance p;
    expect p RPAREN;
    "()"
  | FALSE ->
    advance p;
    "false"
  | TRUE ->
    advance p;
    "true"
  | _ ->
    unexpected p [a_constructor];
    hole_name

let constr_ident p =
  match p.token with
  | UIDENT s ->
    advance p;
    s
  | LPAREN when peek p 1 == COLONCOLON -> constr_extra_ident p
  | _ -> constr_extra_nonprefix_ident p

(* Module paths.

   [mod_longident_prefix] parses [A.B.C]: it consumes a [.] only if a [UIDENT]
   follows, so that it stops before [M.x], [M.(e)], [M.[e]]... The [_ext]
   version also parses functor applications [F(X).M]. The callers that must
   parse what follows a [.] (local opens, value paths in expressions...) use
   them, then [dot_longident]. *)

(* After a complete module path, a [.] can only be followed by a module name. *)
let reject_dot_after_path p =
  if p.token == DOT then begin
    advance p;
    unexpected p [a_module_name]
  end

let rec mod_ext_longident p =
  let lid = mod_path p ~ext:true in
  reject_dot_after_path p;
  lid

and mod_path p ~ext =
  let startp = p.startp in
  let module_name p = uident p a_module_name in
  let rec loop lid =
    match p.token with
    | DOT when is_uident (peek p 1) ->
      loop (dot_longident p ~startp lid module_name)
    | LPAREN when ext -> loop (mod_apply p ~startp lid)
    | _ -> lid
  in
  loop (Lident (module_name p))

(* [F(X)]: the current token is the [(]. *)
and mod_apply p ~startp lid =
  let functor_loc = span p startp in
  let arg =
    delimited p ~opening:"(" RPAREN (fun p ->
        if is_uident p.token then begin
          let arg_startp = p.startp in
          let arg = mod_ext_longident p in
          Some (arg, span p arg_startp)
        end
        else begin
          unexpected p [a_module_path];
          None
        end)
  in
  match arg with
  | None -> lid
  | Some (arg, arg_loc) ->
    let loc = span p startp in
    protect p
      ~default:(fun () -> Lapply (mkrhs lid functor_loc, mkrhs arg arg_loc))
      (fun () -> lapply ~loc lid functor_loc arg arg_loc)

let mod_longident_prefix p = mod_path p ~ext:false

let mod_ext_longident_prefix p = mod_path p ~ext:true

let mod_longident p =
  let lid = mod_longident_prefix p in
  reject_dot_after_path p;
  lid

(* Long identifiers *)

(* [mk_longident(mod_longident or mod_ext_longident, last)] where [last] is
   lowercase or parenthesized, so that the prefix is not optional before
   a [UIDENT]. *)
(* [prefix._] after an error: a module path, functor applications included,
   can't stand for the name of a value, type, class... *)
let missing_last_component p ~startp prefix =
  Ldot (mkrhs prefix (span p startp), name_hole p)

let qualified_longident p ~ext ~last ~expected =
  match p.token with
  | UIDENT _ ->
    let startp = p.startp in
    let prefix = mod_path p ~ext in
    if p.token == DOT then dot_longident p ~startp prefix last
    else begin
      unexpected p [sym DOT];
      missing_last_component p ~startp prefix
    end
  | LIDENT _ | LPAREN -> Lident (last p)
  | _ ->
    unexpected p [expected];
    Lident hole_name

let val_longident p =
  qualified_longident p ~ext:false ~last:val_ident ~expected:an_identifier

let label_longident p =
  qualified_longident p ~ext:false
    ~last:(fun p -> lident p a_label)
    ~expected:a_label

let class_longident p =
  qualified_longident p ~ext:false
    ~last:(fun p -> lident p a_class_name)
    ~expected:a_class_name

let clty_longident p =
  qualified_longident p ~ext:true
    ~last:(fun p -> lident p a_class_name)
    ~expected:a_class_name

let type_longident p =
  qualified_longident p ~ext:true
    ~last:(fun p -> lident p a_type_name)
    ~expected:a_type_name

(* [type_longident] or [type_unboxed_longident], for [atomic_type], where both
   are possible and build the same tree. *)
let type_longident_maybe_unboxed p =
  qualified_longident p ~ext:true
    ~last:(fun p ->
        let name = lident p a_type_name in
        if accept p HASH_SUFFIX then name ^ "#" else name)
    ~expected:a_type_name

(* [mk_longident(mod_ext_longident, last)] where [last] can also be a
   [UIDENT], which the module path already includes. A functor application
   can't be last. The current token is a [UIDENT]. *)
let path_or_qualified_longident p ~last =
  let startp = p.startp in
  let path = mod_ext_longident_prefix p in
  if p.token == DOT then dot_longident p ~startp path last
  else
    match path with
    | Lapply _ ->
      unexpected p [sym DOT];
      missing_last_component p ~startp path
    | Lident _ | Ldot _ -> path

let mty_longident p =
  match p.token with
  | UIDENT _ ->
    path_or_qualified_longident p ~last:(fun p ->
        lident p a_module_type_name)
  | LIDENT s ->
    advance p;
    Lident s
  | _ ->
    unexpected p [a_module_type_name];
    Lident hole_name

let constr_longident p =
  match p.token with
  | UIDENT _ ->
    let startp = p.startp in
    let prefix = mod_longident_prefix p in
    if p.token == DOT then dot_longident p ~startp prefix constr_extra_ident
    else prefix
  | LPAREN when peek p 1 == COLONCOLON -> Lident (constr_extra_ident p)
  | LPAREN | LBRACKET | FALSE | TRUE ->
    Lident (constr_extra_nonprefix_ident p)
  | _ ->
    unexpected p [a_constructor];
    Lident hole_name

(* The last component of [any_longident] after a [.] *)
let any_longident_last p =
  match p.token with
  | LPAREN when peek p 1 == COLONCOLON -> constr_extra_ident p
  | LPAREN -> val_extra_ident p
  | _ -> lident p an_identifier

let any_longident p =
  match p.token with
  | UIDENT _ -> path_or_qualified_longident p ~last:any_longident_last
  | LIDENT s ->
    advance p;
    Lident s
  | LPAREN -> begin
      match peek p 1 with
      | COLONCOLON -> Lident (constr_extra_ident p)
      | RPAREN -> Lident (constr_extra_nonprefix_ident p)
      | _ -> Lident (val_extra_ident p)
    end
  | LBRACKET | FALSE | TRUE -> Lident (constr_extra_nonprefix_ident p)
  | _ ->
    unexpected p [an_identifier];
    Lident hole_name

(* Toplevel directives *)

let toplevel_directive_argument p =
  let startp = p.startp in
  let desc =
    match p.token with
    | STRING (s, _, _) ->
      advance p;
      Pdir_string s
    | INT (n, m) ->
      advance p;
      Pdir_int (n, m)
    | FALSE ->
      advance p;
      Pdir_bool false
    | TRUE ->
      advance p;
      Pdir_bool true
    | UIDENT _ ->
      let path = mod_longident_prefix p in
      if p.token == DOT then Pdir_ident (dot_longident p ~startp path val_ident)
      else Pdir_ident path
    | _ -> Pdir_ident (Lident (val_ident p))
  in
  mk_directive_arg ~loc:(sloc p startp) desc

let toplevel_directive p =
  let startp = p.startp in
  (match p.token with
   | HASH | HASH_SUFFIX -> advance p
   | _ -> unexpected p [sym HASH]);
  let name = name_rhs p ident in
  let arg =
    if starts_toplevel_directive_argument p.token
    then Some (toplevel_directive_argument p)
    else None
  in
  mk_directive ~loc:(sloc p startp) name arg

(* Flags *)

let name_tag p =
  expect p BACKQUOTE;
  ident p

let rec_flag p = if accept p REC then Recursive else Nonrecursive

let nonrec_flag p = if accept p NONREC then Nonrecursive else Recursive

let direction_flag p =
  match p.token with
  | TO ->
    advance p;
    Upto
  | DOWNTO ->
    advance p;
    Downto
  | _ ->
    unexpected p [sym TO; sym DOWNTO];
    Upto

let private_flag p = if accept p PRIVATE then Private else Public

let mutable_flag p = if accept p MUTABLE then Mutable else Immutable

let virtual_flag p = if accept p VIRTUAL then Virtual else Concrete

let poly_flag p = accept p POLY

let mutable_virtual_flags p =
  match p.token with
  | MUTABLE ->
    advance p;
    if accept p VIRTUAL then Mutable, Virtual else Mutable, Concrete
  | VIRTUAL ->
    advance p;
    if accept p MUTABLE then Mutable, Virtual else Immutable, Virtual
  | _ -> Immutable, Concrete

let private_virtual_flags p =
  match p.token with
  | PRIVATE ->
    advance p;
    if accept p VIRTUAL then Private, Virtual else Private, Concrete
  | VIRTUAL ->
    advance p;
    if accept p PRIVATE then Private, Virtual else Public, Virtual
  | _ -> Public, Concrete

let override_flag p = if accept p BANG then Override else Fresh

let optlabel p =
  match p.token with
  | OPTLABEL s ->
    advance p;
    s
  | QUESTION ->
    advance p;
    let s = lident p a_label in
    expect p COLON;
    s
  | _ ->
    unexpected p [a_label];
    hole_name

(* Attribute and extension names *)

let attr_id p =
  let startp = p.startp in
  match single_attr_id p.token with
  | Some first ->
    advance p;
    let rec loop acc =
      if accept p DOT then
        match single_attr_id p.token with
        | Some s ->
          advance p;
          loop (acc ^ "." ^ s)
        | None ->
          unexpected p [an_attribute_name];
          acc
      else acc
    in
    let txt = loop first in
    mkloc txt (loc_of p startp)
  | None ->
    unexpected p [an_attribute_name];
    name_hole p

let ext p = if accept p PERCENT then Some (attr_id p) else None

let no_ext p =
  let startp = p.startp in
  if accept p PERCENT then begin
    ignore (attr_id p : string Location.loc);
    report_semantic_error p (Not_expecting (loc_of p startp, "extension"))
  end;
  None

(* Compilation units: [A[P:B[Q:C]]]. [follow] is the token that must follow
   ([EOF], or [\]] for an argument): as Menhir, the unit is only built once it
   is known to be followed by it, since [Compilation_unit.create_instance] can
   fail on duplicate parameters. Duplicates are reported as syntax errors
   (and dropped in recovering mode) instead. *)

let rec compilation_unit p ~follow =
  let module CU = Compilation_unit in
  let head = uident p a_module_name in
  let args = repeat p ~starts:(is_token LBRACKET) compilation_unit_arg in
  if p.token != follow then begin
    let follower =
      if follow == EOF then the_end_of_the_input
      else sym follow
    in
    unexpected p [sym LBRACKET; follower]
  end;
  let rec unique seen = function
    | [] -> []
    | ((arg : CU.argument), loc) :: args ->
      let param = CU.Name.to_string arg.param in
      if List.mem param seen then begin
        report_semantic_error p
          (Unexpected
             { loc;
               found = Found { category = "argument"; text = param };
               expected = [];
               notes =
                 [ note "The parameter %s already has an argument." param ]
             });
        unique seen args
      end
      else arg :: unique (param :: seen) args
  in
  let args = unique [] args in
  CU.create_instance (CU.create CU.Prefix.empty (CU.Name.of_string head)) args

(* An argument [[P:A]], and the location of [P] *)
and compilation_unit_arg p =
  let module CU = Compilation_unit in
  delimited p ~opening:"[" RBRACKET (fun p ->
      let param_loc = current_loc p in
      let param = uident p a_module_name in
      expect p COLON;
      let value = compilation_unit p ~follow:RBRACKET in
      (({ param = CU.Name.of_string param; value } : CU.argument), param_loc))

let unprefixed_compilation_unit p = compilation_unit p ~follow:EOF



let is_strictly_poly_type ty =
  match ty.ptyp_desc with
  | Ptyp_poly _ | Ptyp_repr _ | Ptyp_newlayout _ -> true
  | _ -> false

let jkind_hole p = { pjka_loc = hole_loc p; pjka_desc = Pjk_default }

(* A [tuple_type] before it is built: its first component, the other ones
   (none if it is just an [atomic_type]), and its extent. *)
type tuple_parts =
  { tuple_start : position;
    tuple_first : core_type;
    tuple_rest : (string option * core_type) list;
    tuple_end : position }

let tuple_type_of_parts t =
  match t.tuple_rest with
  | [] -> t.tuple_first
  | rest ->
    mktyp ~loc:(t.tuple_start, t.tuple_end)
      (Ptyp_tuple ((None, t.tuple_first) :: rest))

(* What precedes [->] in a function type ([param_type]), or is the whole
   function type if there is no arrow. *)
type type_param =
  | Param_poly of core_type * position
      (** [('a. t)], only allowed before [->], and its end *)
  | Param_tuple of tuple_parts

(* What is between parentheses in a type *)
type paren_type_contents =
  | Paren_type of core_type  (** [(t)] *)
  | Paren_params of core_type list  (** [(t1, t2)], applied to a constructor *)
  | Paren_package of
      (string Location.loc option * attributes) * module_type * Location.t
      (** [(module S)], converted once the [)] is checked, like Menhir *)
  | Paren_var of string * jkind_annotation  (** [('a : k)] *)
  | Paren_any of jkind_annotation  (** [(_ : k)] *)
  | Paren_of_kind of jkind_annotation  (** [(type : k)] *)
  | Paren_poly of core_type_desc  (** [('a. t)], only in a [param_type] *)

(* The beginning of a polymorphic type, up to its [.] *)
type poly_prefix =
  | Prefix_vars of (string Location.loc * jkind_annotation option) list
      (** ['a 'b.] *)
  | Prefix_repr of string Location.loc list  (** [(repr_ 'a).] *)
  | Prefix_layouts of string Location.loc list  (** [layout_ l.] *)
  | Not_poly of core_type option
      (** Not a polymorphic type, which starts with this [('a : k)] if it
          had to be parsed to find out *)

(* Whether the current token continues a [typevar_list] after a [typevar]:
   ['a] or [('a : k)]. (No type can be followed by ['] or [(].) *)
let starts_typevar p = p.token == QUOTE || p.token == LPAREN

(* Whether the current token starts a [typevar_list] followed by [.], rather
   than a type: ['a] followed by [.], ['] or [(]. A first [('a : k)] can't be
   decided before its end. *)
let at_typevar_list p =
  p.token == QUOTE
  && (match peek p 2 with DOT | QUOTE | LPAREN -> true | _ -> false)

(* [('a : k)], which is a [typevar] or an [atomic_type] *)
let at_jkind_typevar p =
  p.token == LPAREN && peek p 1 == QUOTE && peek p 3 == COLON



(* The start of the arguments of a GADT constructor: a bound type variable
   that can also start a type, or a type. *)
type gadt_head =
  | Gadt_typevar of (string Location.loc * jkind_annotation option) * core_type
  | Gadt_type of core_type

(* The result of a [type] item, which is only known once its name is
   parsed. *)
type type_item_contents =
  | Type_declarations of
      ((rec_flag * string Location.loc option) * type_declaration list)
  | Type_substitutions of
      ((rec_flag * string Location.loc option) * type_declaration list)
  | Type_extension of (type_extension * string Location.loc option)

(* Whether the current token starts a [constr_ident], where a type could start
   too: [M.t], [F(M).t], [(t)] and [[`A]] are types, [M], [()], [(::)] and
   [[]] are constructors. *)
let at_constr_ident p =
  match p.token with
  | UIDENT _ -> (match peek p 1 with DOT | LPAREN -> false | _ -> true)
  | TRUE | FALSE -> true
  | LPAREN -> (match peek p 1 with RPAREN | COLONCOLON -> true | _ -> false)
  | LBRACKET -> peek p 1 == RBRACKET
  | _ -> false

(* Whether the current token starts the representation of a type: its
   constructors, its fields, or [..]. [~ambiguous] when it could also be a
   type. *)
let at_type_representation ~ambiguous p =
  match p.token with
  | BAR | DOTDOT | LBRACE | HASHLBRACE -> true
  | token ->
    if ambiguous then at_constr_ident p else starts_constr_ident token

(* In a GADT constructor, [C : 'a 'b. ...] or [C : ('a : k). ...]: a type
   variable that can start the list of bound variables, but also the argument
   or result type. *)
let at_gadt_typevar p =
  match p.token with
  | QUOTE -> true
  | LPAREN ->
    peek p 1 == QUOTE && is_ident (peek p 2) && peek p 3 == COLON
  | _ -> false

let report_nonrec_flag p = function
  | None -> ()
  | Some loc ->
    report_semantic_error p (Syntaxerr.Not_expecting (loc, "nonrec flag"))

(* At the [=] of a rebinding in a signature. *)
let report_rebind_in_signature p =
  let notes =
    [ note "Constructors can only be rebound in structures, not in \
            signatures." ]
  in
  unexpected ~notes p []

(* Where the arguments of a constructor are expected. *)
let check_constructor_arguments p =
  if not (starts_core_type p.token) then begin
    let notes =
      match p.token with
      | HASHLBRACE ->
        [ note "Constructors can't have inline unboxed records as arguments." ]
      | _ -> []
    in
    unexpected ~notes p [a_type; sym LBRACE]
  end

(* Whether the token can follow a constructor declaration whose arguments or
   result were parsed. *)
let may_follow_constructor_declaration p =
  match p.token with
  | BAR | LBRACKETAT | IN -> true
  | token -> may_follow_type_kind token || wanted p



(* Parses a definition with [f]. While it runs, the start of the next
   definition is never skipped, and [p.item_column] is the column of this
   one. *)
let in_item p ~starts f =
  let column = Parser_state.column p.startp in
  let frames = push p (Items { starts; column }) in
  let saved_column = p.item_column in
  set_item_column p column;
  let x = f p in
  pop p frames;
  set_item_column p saved_column;
  x

(* [module_name_modal(modes)]: a module name, optionally in parentheses with
   modes ([at_mode_expr]) or modalities ([atat_modalities_expr]). *)
let module_name_modal_with p ~name ~modes =
  match p.token with
  | LPAREN ->
    delimited p ~opening:"(" RPAREN (fun p ->
      let name = name p in
      let modes = modes p in
      name, modes)
  | _ -> name p, []

(* Whether a structure element that begins at the current token is a
   standalone expression, or a definition that begins with [let]. *)
type structure_head =
  | Head_expr of structure_item
  | Head_item of structure_item

type module_type_declaration_kind =
  | Module_type_declaration
  | Module_type_substitution

(* The closer of a structure or signature, as an expected token *)
let expected_closer = function
  | EOF -> []
  | closer -> [ sym closer ]

(* In recovering mode, a list of definitions between brackets ends before a
   definition keyword that starts a line and is not indented more than the
   definition that contains the brackets, if the closing bracket is not ahead:
   it was probably forgotten. [list_ends p ~closer] returns the test, to be
   made at a token that starts a definition. *)
let list_ends p ~closer =
  let outer_column = p.item_column in
  let closer_ahead = lazy (balanced_closer_ahead p closer) in
  fun () ->
    p.recovering && closer != EOF && starts_line p
    && Parser_state.column p.startp <= outer_column
    && not (Lazy.force closer_ahead)

(* The skeleton of the lists of definitions (structures, signatures, toplevel
   phrases, files read by [#use]). [definition] parses an element that starts
   with a token that satisfies [starts], [semisemi] an element that starts
   with [;;] (if it is not given, [;;] ends the list). Both return the items
   of the element, in order. The list ends at a token that an enclosing
   construct wants, or when [ends ()]. Another token is reported with
   [report p items] (the items so far, last first) and skipped. *)
let definition_list p ~starts ?semisemi ?(ends = fun () -> false) ~definition
    ~report () =
  let rec loop acc =
    match p.token, semisemi with
    | SEMISEMI, Some semisemi -> loop (List.rev_append (semisemi p) acc)
    | token, _ when starts token ->
      if ends () then List.rev acc
      else loop (List.rev_append (definition p) acc)
    | EOF, _ -> List.rev acc
    | _ when wanted p -> List.rev acc
    | _ ->
      report p acc;
      resync p ~until:(fun token -> token == SEMISEMI || starts token);
      loop acc
  in
  loop []

(* Whether the current [(] starts a functor parameter rather than a module type
   in parentheses. *)
let module_type_at_functor_arg p =
  match peek p 1 with
  | RPAREN | UNDERSCORE -> true
  | UIDENT _ -> peek p 2 == COLON
  | _ -> false

(* Whether the current token starts a standalone expression, or a [let]
   definition which might turn out to be a [let ... in] expression. *)
let structure_head_is_expr p =
  match p.token with
  | LET -> true
  | token -> starts_expr token && not (starts_structure_item token)



(* Classes and class types (lines 2337-2709 of parser.mly). *)


let starts_class_expr token =
  match token with
  | LPAREN | LBRACKET | LIDENT _ | UIDENT _ | OBJECT | FUN | LET -> true
  | _ -> starts_extension token

let starts_class_sig_field token =
  (match token with
   | INHERIT | VAL | METHOD | CONSTRAINT -> true
   | _ -> false)
  || starts_item_extension token
  || starts_floating_attribute token

let starts_class_field token =
  token == INITIALIZER || starts_class_sig_field token

(* What stands for a missing class expression or class type: an empty
   [object end], with a ghost location. *)
let class_expr_hole p =
  Cl.mk ~loc:(hole_loc p) (Pcl_structure (Cstr.mk (pat_hole p) []))

let class_type_hole p =
  Cty.mk ~loc:(hole_loc p) (Pcty_signature (Csig.mk (typ_hole p) []))

(* [class_items p ~starts ~text item] parses the fields of a class structure
   or signature, up to the [end], with the floating docstrings that precede
   each field ([text_cstr] or [text_csig]), and the extra docstrings
   ([extra_cstr] or [extra_csig]). In recovering mode, the fields end early
   where the [end] was probably forgotten (see [list_ends]). *)
let class_items p ~starts ~text ~extra item =
  let startp = p.startp in
  let ends = list_ends p ~closer:END in
  let rec loop acc =
    if starts p.token && ends () then List.rev acc
    else if starts p.token then begin
      let item_startp = p.startp in
      let x = item p in
      let acc = List.rev_append (text item_startp @ [x]) acc in
      loop acc
    end
    else if p.token == END || wanted p then List.rev acc
    else begin
      let notes =
        match p.token with
        | LET ->
          [hint "Instance variables are defined with %a."
             code "val"]
        | _ -> []
      in
      unexpected ~notes p [a_class_field; sym END];
      resync p ~until:starts;
      loop acc
    end
  in
  let items = expecting p starts (fun _ -> loop []) in
  extra startp p.prev_endp items

(* [class_declaration_list p decl] parses [decl] once, then each [and decl]
   ([xlist] in parser.mly). *)
let class_declaration_list p decl =
  let ext, first = decl p ~first:true in
  let rest =
    repeat p ~starts:(is_token AND) (fun p -> snd (decl p ~first:false))
  in
  ext, first :: rest

(* Builds a class declaration, description or class type declaration, which
   started at [startp] (with [class] or [and]), once its last attribute is
   parsed. *)
let mk_class_info p ~first ~startp (ext, attrs1, virt, params, id) body attrs2 =
  let attrs = attrs1 @ attrs2 in
  let loc, docs = item_loc_docs p startp in
  let text = if first then None else Some (symbol_text startp) in
  ext, Ci.mk id body ~virt ~params ~attrs ~loc ~docs ?text



(* [pattern_(self)] of [parser.mly] is parsed by precedence climbing. From the
   loosest to the tightest, the operators are:
   - [p as x], postfix;
   - [p | q], left associative;
   - [p, q, ...], tuples (n-ary, possibly labeled, possibly open: [p, ..]);
   - [p [@attr]], postfix;
   - [p :: q], right associative;
   - the applications of constructors and variants and the [exception]
     patterns, whose argument is reduced before any operator.
   The operand on the right of [|] and [::], and the argument of a
   constructor, is a full [pattern]: it may begin with [exception] even in a
   [pattern_no_exn], whose restriction applies to the leftmost pattern and to
   the elements of the tuple at its top level only.

   A tuple element that starts with a label ([~x], [~x:p], [~(x : t)]) is not
   a [pattern] by itself: it does not take the operators that follow it, which
   then apply to the whole tuple. So in [a, ~x:p :: l], [::] applies to the
   tuple, whereas in [a, p :: l] it applies to [p]. *)

(* Binding powers, for [pattern_ops] *)
let pattern_level_as = 0
let pattern_level_bar = 1
let pattern_level_comma = 2
let pattern_level_attribute = 3
let pattern_level_cons = 4
let pattern_level_app = 5

(* The pattern [mkpat(Ppat_var name)] of a variable, with the location of the
   name: a label [~x], [?x]..., or a [val_ident]. A name missing after an error
   gives a ghost hole. *)
let pattern_of_variable_name (name : string Location.loc) =
  if String.equal name.txt hole_name then Pat.any ~loc:name.loc ()
  else Pat.mk ~loc:name.loc (Ppat_var name)

(* The start of a pattern, before any operator. Constructors and variants are
   left unapplied, for the caller to decide whether they take an argument. *)
type pattern_head =
  | Pattern_complete of pattern
  | Pattern_constructor of Longident.t Location.loc
  | Pattern_variant of string

(* What a parenthesized pattern contains after the pattern. *)
type pattern_parenthesized_contents =
  | Pattern_in_parens of pattern  (** [(p)] *)
  | Pattern_with_type of pattern * core_type  (** [(p : t)] *)
  | Pattern_with_modes_or_poly of pattern
      (** [(p : t @ m)], [(p @ m)] or [(p : 'a. t)]: the
          [pattern_with_modes_or_poly] of [parser.mly], whose location excludes
          the parentheses *)

(* The pattern of a let binding, as distinguished by [let_binding_body] *)
type let_binding_pattern =
  | Let_ident of string Location.loc * modes
      (** [let_ident_with_modes]: [x], [( op )], [(x @ m)], [(( op ) @ m)]: the
          [val_ident] (with the location of [mkrhs]) and the modes. A name
          missing after an error is [hole_name], with a ghost location. *)
  | Let_simple of pattern
      (** A [simple_pattern_not_ident], which a type or modes may follow *)
  | Let_pattern of pattern  (** Any other [pattern_no_exn] *)

let pattern_exn_note () =
  note "Exception and effect patterns are not allowed in let bindings."



(* Expressions are parsed by precedence climbing. These are the levels of the
   precedence declarations of parser.mly (lines 1185-1236) that matter for
   expressions, from low to high; only their order is significant.

   A construct whose last part is an expression has the precedence of its last
   token (or of its %prec annotation): [e1 + e2] has the precedence of [+], [if
   e then e1 else e2] that of [else], [- e] that of [prec_unary_minus]. When
   that last expression could be continued by an operator, Menhir shifts the
   operator (which extends the last expression) if its precedence is higher
   than the construct's, or the same and the operator is right-associative;
   otherwise the construct ends there. The last expression of a construct is
   therefore parsed with the construct's precedence as the minimum, see
   [expr_prec]. *)
let prec_lowest = 0 (* No construct: every operator continues *)
let prec_below_semi = 2
let prec_with = 6
let prec_then = 8
let prec_else = 9
let prec_lessminus = 10
let prec_colonequal = 11
let prec_comma = 15
let prec_barbar = 19
let prec_amperamper = 21
let prec_infixop0 = 23
let prec_infixop1 = 24
let prec_lbracketat = 26
let prec_coloncolon = 27
let prec_infixop2 = 28
let prec_infixop3 = 29
let prec_infixop4 = 30
let prec_unary_minus = 33

type operator_assoc = Left_assoc | Right_assoc

(* The binary operators of [fun_expr]: [infix_operator] (the name of the
   function it applies), and [::] (which builds a constructor). *)
let expr_binary_operator = function
  | COLONEQUAL -> Some (":=", prec_colonequal, Right_assoc)
  | OR -> Some ("or", prec_barbar, Right_assoc)
  | BARBAR -> Some ("||", prec_barbar, Right_assoc)
  | AMPERSAND -> Some ("&", prec_amperamper, Right_assoc)
  | AMPERAMPER -> Some ("&&", prec_amperamper, Right_assoc)
  | INFIXOP0 op -> Some (op, prec_infixop0, Left_assoc)
  | EQUAL -> Some ("=", prec_infixop0, Left_assoc)
  | LESS -> Some ("<", prec_infixop0, Left_assoc)
  | GREATER -> Some (">", prec_infixop0, Left_assoc)
  | INFIXOP1 op -> Some (op, prec_infixop1, Right_assoc)
  | AT -> Some ("@", prec_infixop1, Right_assoc)
  | ATAT -> Some ("@@", prec_infixop1, Right_assoc)
  | COLONCOLON -> Some ("::", prec_coloncolon, Right_assoc)
  | INFIXOP2 op -> Some (op, prec_infixop2, Left_assoc)
  | PLUS -> Some ("+", prec_infixop2, Left_assoc)
  | PLUSDOT -> Some ("+.", prec_infixop2, Left_assoc)
  | PLUSEQ -> Some ("+=", prec_infixop2, Left_assoc)
  | MINUS -> Some ("-", prec_infixop2, Left_assoc)
  | MINUSDOT -> Some ("-.", prec_infixop2, Left_assoc)
  | INFIXOP3 op -> Some (op, prec_infixop3, Left_assoc)
  | MOD -> Some ("mod", prec_infixop3, Left_assoc)
  | PERCENT -> Some ("%", prec_infixop3, Left_assoc)
  | STAR -> Some ("*", prec_infixop3, Left_assoc)
  | INFIXOP4 op -> Some (op, prec_infixop4, Right_assoc)
  | _ -> None

(* Whether an operator of the given precedence and associativity extends the
   last expression of a construct of precedence [min]. *)
let continues_construct ~min prec assoc =
  prec > min || (prec = min && assoc = Right_assoc)

(* Like [expect p token], but [expected] lists what was possible instead of
   [token]. *)
let expect_among p token expected =
  if p.token == token then advance p
  else begin
    unexpected p expected;
    if not (wanted p) && peek p 1 == token then begin
      advance p;
      advance p
    end
  end

(* Consumes [token]. If it is missing, reports it (with [expected] as what
   was possible) and skips the tokens up to it, unless an enclosing construct
   wants one of them. Unlike [expect], which skips at most one token, this
   keeps what follows a garbled pattern or parameter list: in [| x + 1 -> e],
   the case still gets its body [e]. *)
let expect_after_error ?expected p token =
  if p.token == token then advance p
  else begin
    unexpected p (Option.value expected ~default:[sym token]);
    resync p ~until:(is_token token);
    ignore (accept p token : bool)
  end

(* What may follow the parameters of a function, before [token] ([=] or
   [->]) *)
let after_parameters token = [a_parameter; sym COLON; sym token]

(* [function] (and [stack_ function]) starts the second case of
   [or_function]. *)
let starts_function p =
  match p.token with
  | FUNCTION -> true
  | STACK -> peek p 1 == FUNCTION
  | _ -> false



(* Simple expressions: [simple_expr] and [labeled_simple_expr] in [parser.mly].

   A simple expression is an atom (an identifier, a constant, a bracketed
   form...) followed by postfix forms: field accesses, indexing operators,
   method calls and [##] operators. Postfix forms bind tighter than anything
   else, so [simple_expr] takes all of them, except where the grammar's
   precedences stop earlier:
   - the operand of a prefix operator ([!], [PREFIXOP], [.~]) is an atom, so
     [!r.x] is [(!r).x];
   - the right operand of a [HASHOP] takes field accesses and indexing
     operators, but no method call nor [HASHOP] ([a ## b ## c] is
     [(a ## b) ## c]). *)

(* What a simple expression is, as far as what can follow it in [fun_expr] is
   concerned. *)
type simple_expr_kind =
  | Simple_other
  | Simple_variable of (expression -> expression)
      (** A lowercase identifier [x], and how to build [x <- rhs] *)
  | Simple_assignable of (expression -> expression)
      (** A field access or an indexing operator, and how to build the
          assignment [... <- rhs] *)
  | Simple_value_path  (** [M.x], which is also a field label *)
  | Simple_constructor
      (** A constructor ([C], [M.C], [()], [[]], [true], [(::)]...) alone,
          which can be applied: [C e] *)
  | Simple_variant  (** A polymorphic variant tag alone: [`A] *)

let an_index_bracket = List.map sym [LPAREN; LBRACKET; LBRACE]

(* Whether the token at offset [n] is the [(] of an operator name such as
   [( + )], rather than of a parenthesized expression *)
let paren_names_operator p n = paren_operator_at p n ~starts_inner:starts_expr

(* The rest of a [semi_list] after its first element, from the [;] that may
   follow it *)
let semi_list_after_first p ~starts f =
  if accept p SEMI && starts p.token then semi_list p ~starts f else []

(* The brackets of indexing operators *)
let index_bracket : token -> paren_kind * string * token = function
  | LPAREN -> Paren, "(", RPAREN
  | LBRACE -> Brace, "{", RBRACE
  | _ -> Bracket, "[", RBRACKET

let is_index_bracket = function
  | LPAREN | LBRACE | LBRACKET -> true
  | _ -> false

(* What is between the brackets of a list or an array *)
type bracket_contents =
  | Bracket_elements of expression list * position option
      (** The elements, and where the closing bracket starts, unless it is
          missing *)
  | Bracket_comprehension of comprehension

let starts_comprehension_clause = function
  | FOR | WHEN -> true
  | _ -> false

let simple_constructor_expr ~loc lid =
  mkexp ~loc (Pexp_construct (mkrhs lid loc, None)), Simple_constructor

(* [M.e], with [path] the module path [M] *)
let expr_local_open ~loc path path_loc e =
  let od =
    let loc = make_loc path_loc in
    Opn.mk ~loc (Mod.ident ~loc (mkrhs path path_loc))
  in
  mkexp ~loc (Pexp_open (od, e)), Simple_other

let rec bracketed_attribute p ~opener ~opening =
  let startp = p.startp in
  if p.token == opener then begin
    let name, payload =
      delimited p ~opening RBRACKET (fun p ->
          let name = attr_id p in
          name, attr_payload p)
    in
    mk_attr ~loc:(loc_of p startp) name payload
  end
  else begin
    unexpected p [sym opener];
    Attr.mk ~loc:(hole_loc p) (name_hole p) (PStr [])
  end

and attribute p = bracketed_attribute p ~opener:LBRACKETAT ~opening:"[@"

and post_item_attribute p =
  bracketed_attribute p ~opener:LBRACKETATAT ~opening:"[@@"

and floating_attribute p =
  let startp = p.startp in
  let attr = bracketed_attribute p ~opener:LBRACKETATATAT ~opening:"[@@@" in
  mark_symbol_docs (sloc p startp);
  attr

and attributes p = repeat p ~starts:starts_attribute attribute

and post_item_attributes p =
  repeat p ~starts:starts_post_item_attribute post_item_attribute

and ext_attributes p =
  let ext = ext p in
  let attrs = attributes p in
  ext, attrs

(* [opener attr_id payload ]] or a quoted extension *)
and bracketed_extension p ~opener ~opening =
  let startp = p.startp in
  match p.token with
  | QUOTED_STRING_EXPR quoted when opener == LBRACKETPERCENT ->
    advance p;
    mk_quotedext ~loc:(sloc p startp) quoted
  | QUOTED_STRING_ITEM quoted when opener == LBRACKETPERCENTPERCENT ->
    advance p;
    mk_quotedext ~loc:(sloc p startp) quoted
  | token when token == opener ->
    delimited p ~opening RBRACKET (fun p ->
        let name = attr_id p in
        name, payload p)
  | _ ->
    unexpected p [sym opener];
    name_hole p, PStr []

and extension p = bracketed_extension p ~opener:LBRACKETPERCENT ~opening:"[%"

and item_extension p =
  bracketed_extension p ~opener:LBRACKETPERCENTPERCENT ~opening:"[%%"

and payload p =
  match p.token with
  | COLON ->
    advance p;
    (* A signature can be empty, start with modalities, [;;] or an item; a
       type can't. *)
    let starts_signature = function
      | RBRACKET | ATAT | SEMISEMI -> true
      | token -> starts_signature_item token
    in
    if starts_signature p.token
    then PSig (signature_until p ~closer:RBRACKET)
    else PTyp (core_type p)
  | QUESTION ->
    advance p;
    let pat = expecting p (is_token WHEN) pattern in
    if accept p WHEN then PPat (pat, Some (seq_expr p)) else PPat (pat, None)
  | _ -> PStr (structure_until p ~closer:RBRACKET)

and attr_payload p =
  let payload = payload p in
  Builtin_attributes.mark_payload_attrs_used payload;
  payload


(* Polymorphic types *)

(* [typevar]: ['a] or [('a : k)] *)
and typevar p =
  match p.token with
  | LPAREN ->
    delimited p ~opening:"(" RPAREN (fun p ->
        expect p QUOTE;
        let name = with_rhs p ident in
        expect p COLON;
        let jkind = jkind_annotation p in
        name, Some jkind)
  | _ ->
    expect p QUOTE;
    let name = with_rhs p ident in
    name, None

and typevar_list p = typevars_from p [typevar p]

(* The rest of a [typevar_list] whose first elements, in reverse order, are
   [rev_vars]. *)
and typevars_from p rev_vars =
  if starts_typevar p then typevars_from p (typevar p :: rev_vars)
  else List.rev rev_vars

(* [typevar_repr]: [(repr_ 'a)] *)
and typevar_repr p =
  delimited p ~opening:"(" RPAREN (fun p ->
      expect p REPR;
      expect p QUOTE;
      with_rhs p ident)

and typevar_repr_list p =
  let first = typevar_repr p in
  let rec loop acc =
    if p.token == LPAREN && peek p 1 == REPR then loop (typevar_repr p :: acc)
    else List.rev acc
  in
  loop [first]

and newlayouts p =
  let first = with_rhs p ident in
  let rec loop acc =
    match p.token with
    | LIDENT _ | UIDENT _ -> loop (with_rhs p ident :: acc)
    | _ -> List.rev acc
  in
  loop [first]

(* The variables of a polymorphic type and its [.]: [typevar_list] and, with
   [~all_forms], [typevar_repr_list] or [LAYOUT newlayouts]. *)
and poly_prefix p ~all_forms =
  let startp = p.startp in
  let dot vars =
    expect p DOT;
    vars
  in
  if at_typevar_list p then Prefix_vars (dot (typevar_list p))
  else if at_jkind_typevar p then begin
    let var = typevar p in
    if p.token == DOT || starts_typevar p then
      Prefix_vars (dot (typevars_from p [var]))
    else begin
      let name, jkind = var in
      Not_poly (Some (mktyp ~loc:(sloc p startp) (Ptyp_var (name.txt, jkind))))
    end
  end
  else if all_forms && p.token == LPAREN && peek p 1 == REPR then
    Prefix_repr (dot (typevar_repr_list p))
  else if all_forms && p.token == LAYOUT then begin
    advance p;
    Prefix_layouts (dot (newlayouts p))
  end
  else Not_poly None

(* [possibly_poly(X)], where [X] is [core_type] (with [~attrs]) or
   [core_type_no_attr], and, with [~modes_ok], [tuple_type at_mode_expr].
   With [~all_forms:false], only [poly(X)] or [X] (in [lpoly]). Returns the
   type, its modes, and the end of the type before the modes. *)
and possibly_poly p ~all_forms ~attrs ~modes_ok =
  let startp = p.startp in
  let poly desc (ty, modes, ty_end) =
    mktyp ~loc:(startp, ty_end) (desc ty), modes, ty_end
  in
  match poly_prefix p ~all_forms with
  | Prefix_vars vars ->
    poly (fun ty -> Ptyp_poly (vars, ty)) (core_type_gen p ~attrs ~modes_ok)
  | Prefix_repr vars ->
    poly (fun ty -> Ptyp_repr (vars, ty)) (core_type_gen p ~attrs ~modes_ok)
  | Prefix_layouts names ->
    poly
      (fun ty -> Ptyp_newlayout (names, ty))
      (possibly_poly p ~all_forms:false ~attrs ~modes_ok)
  | Not_poly (Some head) -> core_type_from_atomic p startp head ~attrs ~modes_ok
  | Not_poly None -> core_type_gen p ~attrs ~modes_ok

and poly_type p =
  let ty, _, _ = possibly_poly p ~all_forms:true ~attrs:true ~modes_ok:false in
  ty

and poly_type_no_attr p =
  let ty, _, _ =
    possibly_poly p ~all_forms:true ~attrs:false ~modes_ok:false
  in
  ty

and poly_type_with_optional_modes p =
  let ty, modes, _ =
    possibly_poly p ~all_forms:true ~attrs:true ~modes_ok:true
  in
  ty, modes

(* Core types *)

and core_type p =
  let ty, _, _ = core_type_gen p ~attrs:true ~modes_ok:false in
  ty

and core_type_no_attr p =
  let ty, _, _ = core_type_gen p ~attrs:false ~modes_ok:false in
  ty

and core_type_with_optional_modes p =
  let ty, modes, _ = core_type_gen p ~attrs:true ~modes_ok:true in
  ty, modes

and core_type_with_optional_modes_endpos p =
  let ty, modes, ty_end = core_type_gen p ~attrs:true ~modes_ok:true in
  ty, ty_end, modes

(* [core_type] (or [core_type_no_attr] without [~attrs]) and, with
   [~modes_ok], [tuple_type at_mode_expr]. Returns the type, its modes and the
   end of the type before the modes. *)
and core_type_gen p ~attrs ~modes_ok =
  let startp = p.startp in
  let label = arg_label p in
  let param = param_type p in
  core_type_rest p startp label param ~attrs ~modes_ok

(* The same, when its first component, an [atomic_type] that started at
   [startp], is already parsed. *)
and core_type_from_atomic p startp head ~attrs ~modes_ok =
  let param = Param_tuple (tuple_parts_from_atomic p startp head) in
  core_type_rest p startp Nolabel param ~attrs ~modes_ok

and core_type_rest p startp label param ~attrs ~modes_ok =
  match function_type_rest p startp label param ~modes_ok with
  | (_, _ :: _, _) as with_modes -> with_modes
  | ty, [], _ ->
    let ty = alias_type_rest p startp ty in
    let ty = if attrs then core_type_attributes_rest p ty else ty in
    ty, [], p.prev_endp

(* [core_type attribute] *)
and core_type_attributes_rest p ty =
  if p.token == LBRACKETAT then
    core_type_attributes_rest p (Typ.attr ty (attribute p))
  else ty

(* [alias_type AS ...] *)
and alias_type_rest p startp ty =
  if p.token == AS then begin
    advance p;
    let ty =
      match p.token with
      | QUOTE ->
        advance p;
        let tyvar = with_rhs p ident in
        mktyp ~loc:(sloc p startp) (Ptyp_alias (ty, Some tyvar, None))
      | LPAREN ->
        let name, jkind =
          delimited p ~opening:"(" RPAREN (fun p ->
              let name_startp = p.startp in
              let name =
                match p.token with
                | QUOTE ->
                  advance p;
                  Some (ident p)
                | UNDERSCORE ->
                  advance p;
                  None
                | _ ->
                  unexpected p [a_type_variable; sym UNDERSCORE];
                  None
              in
              let name_loc = loc_of p name_startp in
              expect p COLON;
              let jkind = jkind_annotation p in
              Option.map (fun x -> mkloc x name_loc) name, jkind)
        in
        mktyp ~loc:(sloc p startp) (Ptyp_alias (ty, name, Some jkind))
      | _ ->
        unexpected p [a_type_variable; sym LPAREN];
        ty
    in
    alias_type_rest p startp ty
  end
  else ty

(* Function types *)

(* [arg_label]: [?l:], [l:] or nothing *)
and arg_label p =
  match p.token with
  | OPTLABEL _ | QUESTION -> Optional (optlabel p)
  | LIDENT l when peek p 1 == COLON ->
    advance p;
    advance p;
    Labelled l
  | _ -> Nolabel

(* [param_type] or [tuple_type]. A [->] that follows is never skipped. *)
and param_type p = expecting p (is_token MINUSGREATER) param_type_inner

and param_type_inner p =
  let startp = p.startp in
  match p.token with
  | LPAREN -> begin
      match paren_type p ~param:true with
      | Paren_poly desc ->
        Param_poly (mktyp ~loc:(sloc p startp) desc, p.prev_endp)
      | contents ->
        let head = paren_type_head p startp contents in
        Param_tuple (tuple_parts_from_atomic p startp head)
    end
  | _ -> Param_tuple (tuple_parts p)

(* The rest of a function type (or of a labeled tuple type, or with
   [~modes_ok] of a [tuple_type at_mode_expr]) that started at [startp] with
   [label] and [param]. *)
and function_type_rest p startp label param ~modes_ok =
  let modes = optional_at_mode_expr p in
  if p.token == MINUSGREATER then
    arrow_type p startp label param modes, [], p.prev_endp
  else
    match function_type_last p startp label param modes with
    | ty, (_ :: _ as modes), ty_end when modes_ok -> ty, modes, ty_end
    | ty, _ :: _, ty_end ->
      unexpected p [sym MINUSGREATER];
      ty, [], ty_end
    | result -> result

(* A [label param modes] that isn't followed by [->]: the [tuple_type] with
   its modes, or a labeled tuple. Returns the type, its modes, and its end. *)
and function_type_last p startp label param modes =
  match label, param with
  | Nolabel, Param_tuple parts ->
    tuple_type_of_parts parts, modes, parts.tuple_end
  | Labelled l, Param_tuple ({ tuple_rest = _ :: _; _ } as parts)
    when modes = [] ->
    let ty =
      mktyp ~loc:(sloc p startp)
        (Ptyp_tuple ((Some l, parts.tuple_first) :: parts.tuple_rest))
    in
    ty, [], p.prev_endp
  | _ ->
    (match label, param with
     | Labelled _, Param_tuple { tuple_rest = []; _ } when modes = [] ->
       (* [l:t] alone, which would be a labeled tuple with one component *)
       let notes =
         [hint "a labeled tuple type needs at least two components."]
       in
       unexpected ~notes p [sym MINUSGREATER; sym STAR]
     | _ -> unexpected p [sym MINUSGREATER]);
    let domain = type_of_param param in
    ( mktyp ~loc:(sloc p startp)
        (Ptyp_arrow (label, domain, typ_hole p, modes, [])),
      [],
      p.prev_endp )

and type_of_param = function
  | Param_poly (ty, _) -> ty
  | Param_tuple parts -> tuple_type_of_parts parts

(* [label param arg_modes -> codomain]; the current token is [->]. *)
and arrow_type p startp label param arg_modes =
  advance p;
  let codomain_startp = p.startp in
  let codomain_label = arg_label p in
  let codomain_param = param_type p in
  let codomain_modes = optional_at_mode_expr p in
  let codomain, ret_modes =
    if p.token == MINUSGREATER then
      ( arrow_type p codomain_startp codomain_label codomain_param
          codomain_modes,
        [] )
    else
      let ty, ret_modes, ty_end =
        function_type_last p codomain_startp codomain_label
          codomain_param codomain_modes
      in
      maybe_curry_typ ty (codomain_startp, ty_end), ret_modes
  in
  let domain =
    match param with
    | Param_poly (ty, endp) -> extra_rhs_core_type ty ~pos:endp
    | Param_tuple parts ->
      extra_rhs_core_type (tuple_type_of_parts parts) ~pos:parts.tuple_end
  in
  mktyp ~loc:(sloc p startp)
    (Ptyp_arrow (label, domain, codomain, arg_modes, ret_modes))

(* Tuple types *)

and tuple_type p = tuple_type_of_parts (tuple_parts p)

and tuple_type_from_atomic p startp head =
  tuple_type_of_parts (tuple_parts_from_atomic p startp head)

and tuple_parts p =
  let startp = p.startp in
  let first = atomic_type p in
  tuple_parts_rest p startp first

and tuple_parts_from_atomic p startp head =
  let first = atomic_type_suffix p startp head in
  tuple_parts_rest p startp first

and tuple_parts_rest p startp first =
  let rec loop acc =
    if accept p STAR then loop (labeled_tuple_typ_element p :: acc)
    else List.rev acc
  in
  let rest = loop [] in
  { tuple_start = startp;
    tuple_first = first;
    tuple_rest = rest;
    tuple_end = p.prev_endp }

(* [labeled_tuple_typ_element] *)
and labeled_tuple_typ_element p =
  match p.token with
  | LIDENT l when peek p 1 == COLON ->
    advance p;
    advance p;
    Some l, atomic_type p
  | _ -> None, atomic_type p

(* Atomic types *)

and atomic_type p =
  let startp = p.startp in
  atomic_type_suffix p startp (atomic_type_head p)

(* [atomic_type tconstr], [atomic_type #clty] *)
and atomic_type_suffix p startp ty =
  match p.token with
  | LIDENT _ | UIDENT _ ->
    let tid = with_rhs p type_longident_maybe_unboxed in
    atomic_type_suffix p startp
      (mktyp ~loc:(sloc p startp) (Ptyp_constr (tid, [ty])))
  | HASH ->
    advance p;
    let cid = with_rhs p clty_longident in
    atomic_type_suffix p startp
      (mktyp ~loc:(sloc p startp) (Ptyp_class (cid, [ty])))
  | _ -> ty

(* An [atomic_type] without its postfix applications *)
and atomic_type_head p =
  required p [a_type] ~starts:starts_atomic_type ~hole:typ_hole (fun p ->
      let startp = p.startp in
      let mk desc = mktyp ~loc:(sloc p startp) desc in
      match p.token with
      | LPAREN -> paren_type_head p startp (paren_type p ~param:false)
      | LESS -> object_type p
      | token when starts_extension token -> extension_type p
      | LIDENT _ ->
        let tid = with_rhs p type_longident_maybe_unboxed in
        mk (Ptyp_constr (tid, []))
      | UIDENT _ ->
        let path = mod_ext_longident_prefix p in
        let path_loc = sloc p startp in
        if p.token == DOT && starts_local_open_type (peek p 1) then begin
          advance p;
          let ty = delimited_type_supporting_local_open p in
          mk (Ptyp_open (mkrhs path path_loc, ty))
        end
        else begin
          let lid =
            if p.token == DOT then
              dot_longident p ~startp path type_trailing_name
            else begin
              (* A module path can't be a type constructor: complete it as
                 if the [.] had been followed by a hole. *)
              unexpected p [sym DOT];
              Ldot (mkrhs path path_loc, name_hole p)
            end
          in
          mk (Ptyp_constr (mkrhs lid (sloc p startp), []))
        end
      | HASH ->
        advance p;
        let cid = with_rhs p clty_longident in
        mk (Ptyp_class (cid, []))
      | QUOTE ->
        advance p;
        let name = ident p in
        mk (Ptyp_var (name, None))
      | UNDERSCORE ->
        advance p;
        mk (Ptyp_any None)
      | DOLLAR ->
        advance p;
        let ty = spliceable_type p in
        mk (Ptyp_splice ty)
      | _ -> delimited_type_supporting_local_open p)

(* The last component of a [type_longident] or [type_unboxed_longident]:
   [t] or [t#] *)
and type_trailing_name p =
  match p.token with
  | LIDENT s ->
    advance p;
    if accept p HASH_SUFFIX then s ^ "#" else s
  | _ ->
    unexpected p [a_type_constructor; sym LPAREN];
    hole_name

(* [spliceable_type] *)
and spliceable_type p =
  let startp = p.startp in
  match p.token with
  | LIDENT _ | UIDENT _ ->
    let tid = with_rhs p type_longident in
    mktyp ~loc:(sloc p startp) (Ptyp_constr (tid, []))
  | QUOTE ->
    advance p;
    let name = ident p in
    mktyp ~loc:(sloc p startp) (Ptyp_var (name, None))
  | token when starts_local_open_type token ->
    delimited_type_supporting_local_open p
  | _ ->
    unexpected p [a_type];
    typ_hole p

(* Parenthesized types. The current token is [(]. With [~param], the
   polymorphic types of [param_type] are allowed. *)
and paren_type p ~param =
  delimited p ~opening:"(" RPAREN (fun p ->
      expecting p (is_token COMMA) @@ fun p ->
      match p.token with
      | MODULE -> paren_package p
      | TYPE ->
        advance p;
        expect p COLON;
        Paren_of_kind (jkind_annotation p)
      | UNDERSCORE when peek p 1 == COLON ->
        let startp = p.startp in
        advance p;
        advance p;
        let jkind = jkind_annotation p in
        if p.token == COMMA then
          paren_type_params p
            (mktyp ~loc:(sloc p startp) (Ptyp_any (Some jkind)))
        else Paren_any jkind
      | QUOTE when peek p 2 == COLON ->
        let startp = p.startp in
        advance p;
        let name = ident p in
        expect p COLON;
        let jkind = jkind_annotation p in
        if p.token == COMMA then
          paren_type_params p
            (mktyp ~loc:(sloc p startp) (Ptyp_var (name, Some jkind)))
        else Paren_var (name, jkind)
      | _ when param -> begin
          let startp = p.startp in
          match poly_prefix p ~all_forms:true with
          | Prefix_vars vars -> Paren_poly (Ptyp_poly (vars, core_type p))
          | Prefix_repr vars -> Paren_poly (Ptyp_repr (vars, core_type p))
          | Prefix_layouts names ->
            Paren_poly (Ptyp_newlayout (names, core_type p))
          | Not_poly (Some head) ->
            let ty, _, _ =
              core_type_from_atomic p startp head ~attrs:true ~modes_ok:false
            in
            paren_type_end p ty
          | Not_poly None -> paren_type_end p (core_type p)
        end
      | _ -> paren_type_end p (core_type p))

(* [(module ext_attributes package_type_)]: the current token is [module] *)
and paren_package p =
  advance p;
  let ext_attrs = ext_attributes p in
  let mty_startp = p.startp in
  let mty = module_type p in
  Paren_package (ext_attrs, mty, loc_of p mty_startp)

and paren_type_end p ty =
  if p.token == COMMA then paren_type_params p ty else Paren_type ty

and paren_type_params p first =
  Paren_params (type_parameters_of_several_from p first)

(* [(t1, t2, ...)]: the current token is the first [,], and [t1] is parsed.
   Returns [t1; t2; ...]. *)
and type_parameters_of_several_from p first =
  let rec loop acc =
    if accept p COMMA then loop (one_type_parameter_of_several p :: acc)
    else List.rev acc
  in
  loop [first]

and one_type_parameter_of_several p =
  let startp = p.startp in
  match p.token with
  | QUOTE when peek p 2 == COLON ->
    advance p;
    let name = ident p in
    expect p COLON;
    let jkind = jkind_annotation p in
    mktyp ~loc:(sloc p startp) (Ptyp_var (name, Some jkind))
  | UNDERSCORE when peek p 1 == COLON ->
    advance p;
    advance p;
    let jkind = jkind_annotation p in
    mktyp ~loc:(sloc p startp) (Ptyp_any (Some jkind))
  | _ -> core_type p

(* The atomic type of parenthesized [contents] that started at [startp] *)
and paren_type_head p startp contents =
  let mk desc = mktyp ~loc:(sloc p startp) desc in
  match contents with
  | Paren_type ty -> ty
  | Paren_package (ext_attrs, mty, loc) ->
    let package = package_of_module_type p mty ~loc in
    mktyp_attrs ~loc:(sloc p startp) (Ptyp_package package) ext_attrs
  | Paren_var (name, jkind) -> mk (Ptyp_var (name, Some jkind))
  | Paren_any jkind -> mk (Ptyp_any (Some jkind))
  | Paren_of_kind jkind -> mk (Ptyp_of_kind jkind)
  | Paren_poly desc ->
    (* Only [param_type] asks for these, and it handles them itself. *)
    mk desc
  | Paren_params tys -> type_application p startp tys

(* [(t1, ..., tn) tconstr] or [(t1, ..., tn) #clty]: the parameters, which
   started at [startp], are parsed. *)
and type_application p startp tys =
  let mk desc = mktyp ~loc:(sloc p startp) desc in
  match p.token with
  | LIDENT _ | UIDENT _ ->
    let tid = with_rhs p type_longident_maybe_unboxed in
    mk (Ptyp_constr (tid, tys))
  | HASH ->
    advance p;
    let cid = with_rhs p clty_longident in
    mk (Ptyp_class (cid, tys))
  | _ ->
    unexpected p [a_type_constructor];
    (match tys with ty :: _ -> ty | [] -> typ_hole p)

(* Delimited types *)

(* [delimited_type_supporting_local_open] *)
and delimited_type_supporting_local_open p =
  let startp = p.startp in
  let mk desc = mktyp ~loc:(sloc p startp) desc in
  match p.token with
  | LPAREN ->
    let contents =
      delimited p ~opening:"(" RPAREN (fun p ->
          match p.token with
          | MODULE -> paren_package p
          | _ -> Paren_type (core_type p))
    in
    paren_type_head p startp contents
  | LBRACKET ->
    let fields =
      delimited p ~opening:"[" RBRACKET (fun p ->
          if accept p BAR then row_field_list p
          else
            let first, is_tag =
              expecting p (is_token BAR) row_field_gen
            in
            if accept p BAR then first :: row_field_list p
            else begin
              if not is_tag then unexpected p [sym BAR];
              [first]
            end)
    in
    mk (Ptyp_variant (fields, Closed, None))
  | LBRACKETGREATER ->
    let fields =
      delimited p ~opening:"[>" RBRACKET (fun p ->
          if p.token == RBRACKET then []
          else begin
            ignore (accept p BAR : bool);
            row_field_list p
          end)
    in
    mk (Ptyp_variant (fields, Open, None))
  | LBRACKETLESS ->
    let fields, tags =
      delimited p ~opening:"[<" RBRACKET (fun p ->
          ignore (accept p BAR : bool);
          let fields = row_field_list p in
          let tags = if accept p GREATER then name_tag_list p else [] in
          fields, tags)
    in
    mk (Ptyp_variant (fields, Closed, Some tags))
  | HASHLPAREN ->
    let tys = delimited p ~opening:"#(" RPAREN unboxed_tuple_type_body in
    mk (Ptyp_unboxed_tuple tys)
  | LESSLBRACKET ->
    let ty = delimited p ~opening:"<[" RBRACKETGREATER core_type in
    mk (Ptyp_quote ty)
  | _ ->
    unexpected p [a_type];
    typ_hole p

and unboxed_tuple_type_body p =
  let label =
    match p.token with
    | LIDENT l when peek p 1 == COLON ->
      advance p;
      advance p;
      Some l
    | _ -> None
  in
  let first = atomic_type p in
  if p.token == STAR then begin
    advance p;
    (label, first) :: separated p ~sep:STAR labeled_tuple_typ_element
  end
  else begin
    unexpected p [sym STAR];
    [label, first]
  end

and name_tag_list p =
  if p.token != BACKQUOTE then begin
    unexpected p [a_variant_tag];
    []
  end
  else repeat p ~starts:(is_token BACKQUOTE) name_tag

and object_type p =
  let startp = p.startp in
  let fields, closed =
    delimited p ~opening:"<" GREATER (fun p ->
        if p.token == GREATER then [], Closed else meth_list p)
  in
  mktyp ~loc:(sloc p startp) (Ptyp_object (fields, closed))

and extension_type p =
  let startp = p.startp in
  let ext = extension p in
  mktyp ~loc:(sloc p startp) (Ptyp_extension ext)

(* First-class module types *)

(* [package_type_]: a module type, as a package type *)
and package_type_ p =
  let startp = p.startp in
  let mty = module_type p in
  package_of_module_type p mty ~loc:(loc_of p startp)

(* [package_type_of_module_type], the module type being at [loc] *)
and package_of_module_type p mty ~loc =
  protect p
    ~default:(fun () -> Typ.package_type ~loc (lid_hole p) [])
    (fun () ->
      let lid, cstrs, attrs = package_type_of_module_type mty in
      Typ.package_type ~loc ~attrs lid cstrs)

and package_type p =
  let startp = p.startp in
  let package = package_type_ p in
  mktyp ~loc:(sloc p startp) (Ptyp_package package)

(* Polymorphic variants *)

and row_field_list p =
  separated p ~sep:BAR (fun p -> expecting p (is_token BAR) row_field)

and row_field p = fst (row_field_gen p)

(* A [row_field], and whether it is a [tag_field] *)
and row_field_gen p =
  match p.token with
  | BACKQUOTE -> tag_field p, true
  | token ->
    if not (starts_core_type token) then
      unexpected p [a_variant_tag; a_type];
    let startp = p.startp in
    let ty = core_type p in
    Rf.inherit_ ~loc:(loc_of p startp) ty, false

and tag_field p =
  let startp = p.startp in
  let tag = with_rhs p name_tag in
  let constant, tys =
    if accept p OF then begin
      let ampersand = accept p AMPERSAND in
      ampersand, separated p ~sep:AMPERSAND core_type_no_attr
    end
    else true, []
  in
  let attrs = attributes p in
  let info = symbol_info p.prev_endp in
  Rf.tag ~loc:(loc_of p startp) ~attrs:(add_info_attrs info attrs) tag constant
    tys

(* Object types *)

and meth_list p =
  match p.token with
  | DOTDOT ->
    advance p;
    [], Open
  | LIDENT name when peek p 1 == COLON ->
    let startp = p.startp in
    advance p;
    let label = mkrhs name (sloc p startp) in
    advance p;
    let ty = expecting p (is_token SEMI) poly_type_no_attr in
    let attrs = attributes p in
    if p.token == SEMI then begin
      let attrs_end = p.prev_endp in
      advance p;
      let attrs' = attributes p in
      let info =
        match rhs_info attrs_end with
        | Some _ as info_before_semi -> info_before_semi
        | None -> symbol_info p.prev_endp
      in
      let field =
        Of.tag ~loc:(loc_of p startp)
          ~attrs:(add_info_attrs info (attrs @ attrs'))
          label ty
      in
      meth_list_tail p field
    end
    else begin
      let info = symbol_info p.prev_endp in
      let field =
        Of.tag ~loc:(loc_of p startp)
          ~attrs:(add_info_attrs info attrs)
          label ty
      in
      [field], Closed
    end
  | _ ->
    let startp = p.startp in
    let ty = expecting p (is_token SEMI) atomic_type in
    let field = Of.inherit_ ~loc:(loc_of p startp) ty in
    if accept p SEMI then meth_list_tail p field else [field], Closed

(* After [field ;] *)
and meth_list_tail p field =
  if p.token == GREATER then [field], Closed
  else
    let fields, closed = meth_list p in
    field :: fields, closed

(* Modes *)

and mode_var p =
  let startp = p.startp in
  advance p;
  let name = ident p in
  mkloc name (loc_of p startp)

and mode p =
  let startp = p.startp in
  match p.token with
  | LIDENT s ->
    advance p;
    mkloc (Pmode s) (loc_of p startp)
  | QUOTE ->
    let var = mode_var p in
    mkloc (Pmode_var var.txt) var.loc
  | _ ->
    let bounded = mode_bounded p in
    mkloc (Pmode_bounded bounded) (loc_of p startp)

and mode_expr p =
  if starts_mode p.token then repeat p ~starts:starts_mode mode
  else begin
    unexpected p [a_mode];
    []
  end

and at_mode_expr p =
  expect p AT;
  mode_expr p

and optional_at_mode_expr p = if p.token == AT then at_mode_expr p else []

(* [mode_bounded]: [[< upper > lower]], [[> lower < upper]] *)
and mode_bounded p =
  match p.token with
  | LBRACKETLESS ->
    delimited p ~opening:"[<" RBRACKET (fun p ->
        let pmode_upper = mode_bound p ~sep:AMPERSAND in
        let pmode_lower =
          if accept p GREATER then mode_bound p ~sep:BAR else []
        in
        { pmode_upper; pmode_lower })
  | _ ->
    delimited p ~opening:"[>" RBRACKET (fun p ->
        let pmode_lower = mode_bound p ~sep:BAR in
        let pmode_upper =
          if accept p LESS then mode_bound p ~sep:AMPERSAND else []
        in
        { pmode_upper; pmode_lower })

and mode_bound p ~sep = separated p ~sep mode_bound_elem

and mode_bound_elem p =
  match p.token with
  | QUOTE ->
    let pbound_var = mode_var p in
    let pbound_mod = mode_bound_mod p in
    Pbound_var { pbound_morph = None; pbound_var; pbound_mod }
  | LIDENT s when peek p 1 == LPAREN ->
    let startp = p.startp in
    advance p;
    let pbound_morph = Some (mkloc s (loc_of p startp)) in
    let pbound_var =
      delimited p ~opening:"(" RPAREN (fun p ->
          if p.token == QUOTE then mode_var p
          else begin
            unexpected p [a_type_variable];
            name_hole p
          end)
    in
    let pbound_mod = mode_bound_mod p in
    Pbound_var { pbound_morph; pbound_var; pbound_mod }
  | LIDENT _ -> Pbound_const (mode_consts p)
  | _ ->
    unexpected p [a_mode];
    Pbound_const []

and mode_bound_mod p =
  if accept p MOD then mode_consts p else []

and mode_consts p =
  let const p = lident_loc p a_mode in
  let first = const p in
  first :: repeat p ~starts:is_lident const

(* Modalities *)

and modalities p =
  let modality p =
    let { txt; loc } = lident_loc p a_modality in
    { txt = Modality txt; loc }
  in
  if is_lident p.token then repeat p ~starts:is_lident modality
  else begin
    unexpected p [a_modality];
    []
  end

and atat_modalities_expr p =
  expect p ATAT;
  modalities p

and optional_atat_modalities_expr p =
  if p.token == ATAT then atat_modalities_expr p else []

(* Jkinds *)

and jkind_annotation p = jkind_gen p ~with_kinds:true

and jkind_annotation_no_with_kinds p = jkind_gen p ~with_kinds:false

and jkind_constraint p =
  expect p COLON;
  jkind_annotation p

(* [jkind_desc] (with [~with_kinds]) or [jkind_desc_no_with_kinds], as an
   annotation. The binding strengths, from the loosest: [k with t], [k mod m],
   [k1 & k2], [k inherit]. *)
and jkind_gen p ~with_kinds =
  let startp = p.startp in
  let first = jkind_primary p ~with_kinds in
  jkind_rest p ~with_kinds startp first

and jkind_rest p ~with_kinds startp left =
  let mk desc = { pjka_loc = loc_of p startp; pjka_desc = desc } in
  match p.token with
  | AMPERSAND ->
    let rec loop acc =
      if accept p AMPERSAND then loop (jkind_primary p ~with_kinds :: acc)
      else List.rev acc
    in
    let product = Pjk_product (loop [left]) in
    jkind_rest p ~with_kinds startp (mk product)
  | MOD ->
    advance p;
    let modes =
      List.map (fun { txt; loc } -> { txt = Pmode txt; loc }) (mode_consts p)
    in
    let jkind = Pjk_mod (left, modes) in
    jkind_rest p ~with_kinds startp (mk jkind)
  | INHERIT ->
    jkind_rest p ~with_kinds startp (jkind_inherit p startp left)
  | WITH when with_kinds ->
    advance p;
    let ty = core_type p in
    let modalities = optional_atat_modalities_expr p in
    let jkind = Pjk_with (left, ty, modalities) in
    jkind_rest p ~with_kinds startp (mk jkind)
  | _ -> left

(* An atomic jkind, with [inherit]s *)
and jkind_primary p ~with_kinds =
  let startp = p.startp in
  let rec loop jkind =
    if p.token == INHERIT then loop (jkind_inherit p startp jkind)
    else jkind
  in
  loop (jkind_atom p ~with_kinds)

(* [k inherit axes]: the current token is [inherit] *)
and jkind_inherit p startp inner =
  advance p;
  let inherit_endp = p.prev_endp in
  let desc =
    match jkind_axes p with
    | [] -> Pjk_inherit inner
    | axes ->
      Pjk_operator
        ( { pjka_loc = make_loc (startp, inherit_endp);
            pjka_desc = Pjk_inherit inner },
          axes )
  in
  { pjka_loc = loc_of p startp; pjka_desc = desc }

(* [mkrhs(LIDENT)*] *)
and jkind_axes p = repeat p ~starts:is_lident (fun p -> lident_loc p a_kind)

and jkind_atom p ~with_kinds =
  required p [a_kind] ~starts:starts_jkind ~hole:jkind_hole (fun p ->
      let startp = p.startp in
      let mk desc = { pjka_loc = loc_of p startp; pjka_desc = desc } in
      match p.token with
      | KIND_OF ->
        advance p;
        mk (Pjk_kind_of (core_type p))
      | UNDERSCORE ->
        advance p;
        mk Pjk_default
      | LPAREN -> begin
          let inner =
            delimited p ~opening:"(" RPAREN (fun p -> jkind_gen p ~with_kinds)
          in
          match jkind_axes p with
          | [] -> { inner with pjka_loc = loc_of p startp }
          | axes -> mk (Pjk_operator (inner, axes))
        end
      | _ -> begin
          let name = with_rhs p type_longident in
          match jkind_axes p with
          | [] -> mk (Pjk_abbreviation name)
          | axes ->
            let abbreviation =
              { pjka_loc = name.loc; pjka_desc = Pjk_abbreviation name }
            in
            mk (Pjk_operator (abbreviation, axes))
        end)

(* Newtypes *)

and newtypes p =
  let first = newtype p in
  first :: repeat p ~starts:starts_newtype newtype

and newtype p =
  match p.token with
  | LPAREN ->
    delimited p ~opening:"(" RPAREN (fun p ->
        let name = lident_loc p a_type_name in
        expect p COLON;
        let jkind = jkind_annotation p in
        name, Some jkind)
  | _ -> lident_loc p a_type_name, None

(* [(type a b)] or [(type a : k)]: the current token is [(]. *)
and paren_newtypes p =
  delimited p ~opening:"(" RPAREN (fun p ->
      expect p TYPE;
      match p.token, peek p 1 with
      | LIDENT _, COLON ->
        let name = lident_loc p a_type_name in
        advance p;
        [name, Some (jkind_annotation p)]
      | _ -> newtypes p)


(* [mkrhs(constr_ident)] *)
and constr_name p =
  if starts_constr_ident p.token then name_rhs p constr_ident
  else begin
    unexpected p [a_constructor];
    name_hole p
  end

(* Value descriptions *)

and value_description p =
  let startp = p.startp in
  advance p;
  let ext = ext p in
  let attrs1 = attributes p in
  let poly = accept p POLY in
  let id = expecting p (is_token COLON) (fun p -> name_rhs p val_ident) in
  expect p COLON;
  let ty = poly_type p in
  let modalities = optional_atat_modalities_expr p in
  let attrs2 = post_item_attributes p in
  let attrs = attrs1 @ attrs2 in
  let loc, docs = item_loc_docs p startp in
  Val.mk id ty ~poly ~attrs ~modalities ~loc ~docs, ext

and primitive_declaration p =
  let startp = p.startp in
  advance p;
  let ext = ext p in
  let attrs1 = attributes p in
  let id = expecting p (is_token COLON) (fun p -> name_rhs p val_ident) in
  expect p COLON;
  let ty = expecting p (is_token EQUAL) poly_type in
  let modalities =
    expecting p (is_token EQUAL) optional_atat_modalities_expr
  in
  expect p EQUAL;
  let rec strings acc =
    match p.token with
    | STRING (s, _, _) ->
      advance p;
      strings (s :: acc)
    | _ -> List.rev acc
  in
  let prim =
    match strings [] with
    | [] ->
      unexpected p [a_string];
      []
    | prim -> prim
  in
  let attrs2 = post_item_attributes p in
  let attrs = attrs1 @ attrs2 in
  let loc, docs = item_loc_docs p startp in
  Val.mk id ty ~prim ~attrs ~modalities ~loc ~docs, ext

(* Type parameters *)

and type_parameters p =
  match p.token with
  | LPAREN ->
    delimited p ~opening:"(" RPAREN (fun p ->
      separated p ~sep:COMMA parenthesized_type_parameter)
  | token when starts_type_parameter token -> [type_parameter p]
  | _ -> []

and type_variance p =
  match p.token with
  | PLUS ->
    advance p;
    if accept p BANG then Covariant, Injective else Covariant, NoInjectivity
  | MINUS ->
    advance p;
    if accept p BANG then Contravariant, Injective
    else Contravariant, NoInjectivity
  | BANG ->
    advance p;
    if accept p PLUS then Covariant, Injective
    else if accept p MINUS then Contravariant, Injective
    else NoVariance, Injective
  | INFIXOP2 op | PREFIXOP op ->
    let variance =
      match op with
      | "+!" | "!+" -> Covariant, Injective
      | "-!" | "!-" -> Contravariant, Injective
      | "+-" | "-+" -> Bivariant, NoInjectivity
      | "+-!" | "-+!" | "!+-" | "!-+" -> Bivariant, Injective
      | _ ->
        unexpected p [a_type_variance];
        NoVariance, NoInjectivity
    in
    advance p;
    variance
  | _ -> NoVariance, NoInjectivity

(* The type variable of a type parameter: ['name] or [_]. If it is missing,
   reports it and returns a hole. *)
and type_variable p expected =
  let startp = p.startp in
  match p.token with
  | QUOTE ->
    advance p;
    let name = ident p in
    mktyp ~loc:(sloc p startp) (Ptyp_var (name, None))
  | UNDERSCORE ->
    advance p;
    mktyp ~loc:(sloc p startp) (Ptyp_any None)
  | _ ->
    unexpected p [expected];
    typ_hole p

(* [type_variance type_variable attributes]: the variance, the variable, where
   it starts, and the attributes. *)
and type_parameter_start p =
  let index = p.index in
  let variance = type_variance p in
  let expected =
    if p.index = index then a_type_parameter else a_type_variable
  in
  let startp = p.startp in
  let var = type_variable p expected in
  let attrs = attributes p in
  variance, startp, var, attrs

and type_parameter p =
  let variance, _, var, attrs = type_parameter_start p in
  { var with ptyp_attributes = attrs }, variance

and parenthesized_type_parameter p =
  let variance, startp, var, attrs = type_parameter_start p in
  if p.token == COLON then begin
    (* [type_param_with_jkind]: the attributes are before the kind, but the
       location of the type includes it. *)
    advance p;
    let jkind = jkind_annotation p in
    let desc =
      match var.ptyp_desc with
      | Ptyp_var (name, _) -> Ptyp_var (name, Some jkind)
      | _ -> Ptyp_any (Some jkind)
    in
    mktyp ~loc:(sloc p startp) ~attrs desc, variance
  end
  else { var with ptyp_attributes = attrs }, variance

(* Type declarations *)

(* [constraints] *)
and constraints p =
  repeat p ~starts:(is_token CONSTRAINT) (fun p ->
    advance p;
    let startp = p.startp in
    let ty1 = expecting p (is_token EQUAL) core_type in
    expect p EQUAL;
    let ty2 = core_type p in
    ty1, ty2, loc_of p startp)

(* [type_kind], or [type_subst_kind] if [subst] *)
and type_kind ~in_sig ~subst p =
  if subst then begin
    expect p COLONEQUAL;
    nonempty_type_kind p
  end
  else
    match p.token with
    | EQUAL ->
      advance p;
      nonempty_type_kind p
    | COLONEQUAL ->
      let notes =
        if in_sig then
          [ note "The declarations of a group must all be definitions (=) \
                  or all substitutions (:=)." ]
        else [ note "Type substitutions are only allowed in signatures." ]
      in
      unexpected ~notes p [sym EQUAL];
      advance p;
      nonempty_type_kind p
    | token ->
      if not (may_follow_type_kind token || wanted p) then
        unexpected p (if in_sig then [sym EQUAL; sym COLONEQUAL]
                      else [sym EQUAL]);
      Ptype_abstract, Public, None

and nonempty_type_kind p =
  match p.token with
  | PRIVATE ->
    advance p;
    if at_type_representation ~ambiguous:true p then
      type_representation p None Private
    else Ptype_abstract, Private, Some (core_type p)
  | _ when at_type_representation ~ambiguous:true p ->
    type_representation p None Public
  | token when starts_core_type token ->
    let ty = expecting p (is_token EQUAL) core_type in
    if accept p EQUAL then begin
      let priv = if accept p PRIVATE then Private else Public in
      if at_type_representation ~ambiguous:false p then
        type_representation p (Some ty) priv
      else begin
        unexpected p [a_constructor; sym LBRACE; sym DOTDOT];
        Ptype_abstract, priv, Some ty
      end
    end
    else Ptype_abstract, Public, Some ty
  | _ ->
    unexpected p [a_type; a_constructor; sym LBRACE; sym DOTDOT];
    Ptype_abstract, Public, Some (typ_hole p)

(* The constructors, the fields, or [..]. *)
and type_representation p manifest priv =
  match p.token with
  | DOTDOT ->
    advance p;
    Ptype_open, priv, manifest
  | LBRACE ->
    let ls = delimited p ~opening:"{" RBRACE label_declarations in
    Ptype_record ls, priv, manifest
  | HASHLBRACE ->
    let ls = delimited p ~opening:"#{" RBRACE label_declarations in
    Ptype_record_unboxed_product ls, priv, manifest
  | _ -> Ptype_variant (constructor_declarations p), priv, manifest

(* The parts of a type declaration after its name, which are the same in
   the first declaration and the following [and] ones. [subst] tells whether
   it is a substitution ([:=]); if [None], it is one if its kind starts with
   [:=]. Returns the declaration and whether it is a substitution. *)
and type_declaration_body ~in_sig ~subst ~first p ~startp ~attrs1 ~params
    ~id =
  let jkind_annotation =
    if p.token == COLON then Some (jkind_constraint p) else None
  in
  let subst =
    match subst with Some subst -> subst | None -> p.token == COLONEQUAL
  in
  let kind, priv, manifest = type_kind ~in_sig ~subst p in
  let cstrs = constraints p in
  let attrs2 = post_item_attributes p in
  let loc, docs = item_loc_docs p startp in
  let text = if first then None else Some (symbol_text startp) in
  let attrs = attrs1 @ attrs2 in
  ( Type.mk id ~params ~cstrs ~kind ~priv ?manifest ~attrs
      ~loc ~docs ?text ?jkind_annotation,
    subst )

(* [generic_and_type_declaration] *)
and generic_and_type_declaration ~in_sig ~subst p =
  let startp = p.startp in
  advance p;
  let attrs1 = attributes p in
  let params = type_parameters p in
  let id = lident_loc p a_type_name in
  fst
    (type_declaration_body ~in_sig ~subst:(Some subst) ~first:false p
       ~startp ~attrs1 ~params ~id)

(* A [type] item: type declarations, substitutions if [in_sig], or a type
   extension. *)
and type_item ~in_sig p =
  let startp = p.startp in
  advance p;
  let ext = ext p in
  let attrs1 = attributes p in
  let nonrec_loc =
    match p.token with NONREC -> Some (current_loc p) | _ -> None
  in
  let flag = nonrec_flag p in
  let params = type_parameters p in
  let type_extension tid =
    type_extension_body ~in_sig p ~startp ~ext ~attrs1 ~nonrec_loc
      ~params tid
  in
  match p.token with
  | UIDENT _ -> type_extension (with_rhs p type_longident)
  | LIDENT _ when peek p 1 == PLUSEQ ->
    type_extension (with_rhs p type_longident)
  | _ ->
    let id = lident_loc p a_type_name in
    let subst = if in_sig then None else Some false in
    let first, subst =
      type_declaration_body ~in_sig ~subst ~first:true p ~startp ~attrs1
        ~params ~id
    in
    if subst then report_nonrec_flag p nonrec_loc;
    let rest =
      repeat p ~starts:(is_token AND)
        (generic_and_type_declaration ~in_sig ~subst)
    in
    if subst then Type_substitutions ((flag, ext), first :: rest)
    else Type_declarations ((flag, ext), first :: rest)

and str_type_item p =
  match type_item ~in_sig:false p with
  | Type_declarations decls | Type_substitutions decls -> pstr_type decls
  | Type_extension te -> pstr_typext te

and sig_type_item p =
  match type_item ~in_sig:true p with
  | Type_declarations decls -> psig_type decls
  | Type_substitutions decls -> psig_typesubst decls
  | Type_extension te -> psig_typext te

(* Constructors *)

and constructor_declarations p =
  match p.token with
  | BAR when not (starts_constr_ident (peek p 1)) ->
    advance p;
    if not (may_follow_type_kind p.token || wanted p) then
      unexpected p [a_constructor];
    []
  | _ ->
    expecting p (is_token BAR) (fun p ->
      let first = constructor_declaration p in
      first :: repeat p ~starts:(is_token BAR) constructor_declaration)

(* [generic_constructor_declaration(opening)]: the opening [BAR], if any, is
   the current token. *)
and generic_constructor_declaration p =
  let startp = p.startp in
  ignore (accept p BAR : bool);
  let cid = constr_name p in
  let vars, args, res = generalized_constructor_arguments p in
  let attrs = attributes p in
  let info = symbol_info p.prev_endp in
  let loc = loc_of p startp in
  cid, vars, args, res, attrs, loc, info

and constructor_declaration p =
  let cid, vars, args, res, attrs, loc, info =
    generic_constructor_declaration p
  in
  Type.constructor cid ~vars ~args ?res ~attrs ~loc ~info

and generalized_constructor_arguments p =
  match p.token with
  | OF ->
    advance p;
    [], constructor_arguments p, None
  | COLON ->
    advance p;
    gadt_constructor_arguments p
  | _ -> [], Pcstr_tuple [], None

and constructor_arguments p =
  match p.token with
  | LBRACE ->
    Pcstr_record (delimited p ~opening:"{" RBRACE label_declarations)
  | _ ->
    check_constructor_arguments p;
    let first = constructor_argument p in
    Pcstr_tuple (constructor_arguments_after p first)

(* [constructor_argument] *)
and constructor_argument p =
  let startp = p.startp in
  constructor_argument_after p startp (atomic_type p)

(* The end of a [constructor_argument] whose type, which started at
   [startp], was parsed. *)
and constructor_argument_after p startp cty =
  let modalities = optional_atat_modalities_expr p in
  Type.constructor_arg cty ~modalities ~loc:(loc_of p startp)

and constructor_arguments_after p first =
  first
  :: repeat p ~starts:(is_token STAR) (fun p ->
       advance p;
       constructor_argument p)

(* A type variable in [C : 'a 'b. ...]: ['a] or [('a : k)], which can also
   start the argument or result type. Returns the bound variable and the same
   as a type. If [params], [('a : k, ...)] can also be the parameters of a type
   constructor, and then the application is returned. *)
and gadt_typevar p ~params =
  let startp = p.startp in
  match p.token with
  | QUOTE ->
    advance p;
    let name = name_rhs p ident in
    let ty = mktyp ~loc:(sloc p startp) (Ptyp_var (name.txt, None)) in
    Gadt_typevar ((name, None), ty)
  | _ ->
    let contents =
      delimited p ~opening:"(" RPAREN (fun p ->
        let quote_startp = p.startp in
        expect p QUOTE;
        let name = expecting p (is_token COLON) (fun p -> name_rhs p ident) in
        expect p COLON;
        let jkind = jkind_annotation p in
        if params && p.token == COMMA then
          let first =
            mktyp ~loc:(sloc p quote_startp) (Ptyp_var (name.txt, Some jkind))
          in
          `Params (type_parameters_of_several_from p first)
        else `Typevar (name, jkind))
    in
    match contents with
    | `Typevar (name, jkind) ->
      let ty = mktyp ~loc:(sloc p startp) (Ptyp_var (name.txt, Some jkind)) in
      Gadt_typevar ((name, Some jkind), ty)
    | `Params tys -> Gadt_type (type_application p startp tys)

(* After [C :] *)
and gadt_constructor_arguments p =
  if at_gadt_typevar p then begin
    let startp = p.startp in
    let from_type ty =
      let ty = atomic_type_suffix p startp ty in
      let args, res = gadt_arguments_and_result_after p startp ty in
      [], args, res
    in
    match gadt_typevar p ~params:true with
    | Gadt_type ty -> from_type ty
    | Gadt_typevar (var, ty) ->
      match p.token with
      | DOT | QUOTE | LPAREN ->
        let rec vars acc =
          match p.token with
          | QUOTE | LPAREN ->
            begin match gadt_typevar p ~params:false with
            | Gadt_typevar (var, _) -> vars (var :: acc)
            | Gadt_type _ -> (* Not without [~params] *) vars acc
            end
          | _ -> List.rev acc
        in
        let vars = vars [var] in
        expect p DOT;
        let args, res = gadt_arguments_and_result p in
        vars, args, res
      | _ -> from_type ty
  end
  else begin
    let args, res = gadt_arguments_and_result p in
    [], args, res
  end

(* [constructor_arguments MINUSGREATER atomic_type] or [atomic_type] *)
and gadt_arguments_and_result p =
  match p.token with
  | LBRACE ->
    let args =
      Pcstr_record (delimited p ~opening:"{" RBRACE label_declarations)
    in
    expect p MINUSGREATER;
    args, Some (atomic_type p)
  | _ ->
    check_constructor_arguments p;
    let startp = p.startp in
    let ty = atomic_type p in
    gadt_arguments_and_result_after p startp ty

(* The same, once its first atomic type was parsed. *)
and gadt_arguments_and_result_after p startp ty =
  let first = constructor_argument_after p startp ty in
  match p.token, first.pca_modalities with
  | (STAR | MINUSGREATER), _ | _, _ :: _ ->
    let args = constructor_arguments_after p first in
    expect ~expected:[sym MINUSGREATER; sym STAR] p MINUSGREATER;
    Pcstr_tuple args, Some (atomic_type p)
  | _, [] ->
    if not (may_follow_constructor_declaration p) then
      unexpected p [sym MINUSGREATER; sym STAR];
    Pcstr_tuple [], Some ty

(* Labels *)

(* [field] parses a field declaration, [next] what follows a field (and its
   [;] if [semi]), and [resync_field] resumes after an error. *)
and label_declarations p =
  let rec field acc =
    let ld, semi = label_declaration p in
    let acc = ld :: acc in
    if (not semi) && starts_label_declaration p.token then
      unexpected p [sym SEMI; sym RBRACE];
    next acc ~semi
  and next acc ~semi =
    if starts_label_declaration p.token then field acc
    else if p.token == RBRACE || p.token == EOF then
      (* At the end of the input, [delimited] reports the unclosed brace. *)
      List.rev acc
    else begin
      unexpected p
        (if semi then [a_field_declaration; sym RBRACE]
         else [sym SEMI; sym RBRACE]);
      resync_field acc
    end
  and resync_field acc =
    resync p ~until:(is_token SEMI);
    if accept p SEMI then next acc ~semi:true else List.rev acc
  in
  expecting p (is_token SEMI) (fun p ->
    if starts_label_declaration p.token then field []
    else begin
      unexpected p [a_field_declaration];
      resync_field []
    end)

(* [label_declaration] or [label_declaration_semi], and whether it is the
   latter. *)
and label_declaration p =
  let startp = p.startp in
  let inherit_ = if accept p INHERIT then Inherited else Not_inherited in
  let mut = mutable_flag p in
  let name = lident_loc p a_label in
  expect p COLON;
  let ty = poly_type_no_attr p in
  let modalities = optional_atat_modalities_expr p in
  let attrs0 = attributes p in
  if p.token == SEMI then begin
    let attrs0_endp = p.prev_endp in
    advance p;
    let attrs1 = attributes p in
    let info =
      match rhs_info attrs0_endp with
      | Some _ as info_before_semi -> info_before_semi
      | None -> symbol_info p.prev_endp
    in
    Type.field name ty ~inherit_ ~mut ~modalities ~attrs:(attrs0 @ attrs1)
      ~loc:(loc_of p startp) ~info,
    true
  end
  else begin
    let info = symbol_info p.prev_endp in
    Type.field name ty ~inherit_ ~mut ~modalities ~attrs:attrs0
      ~loc:(loc_of p startp) ~info,
    false
  end

(* Exceptions *)

and exception_declaration ~rebind p =
  let startp = p.startp in
  advance p;
  let ext = ext p in
  let attrs1 = attributes p in
  let id = constr_name p in
  let constructor =
    if p.token == EQUAL then begin
      if not rebind then report_rebind_in_signature p;
      advance p;
      let lid = with_rhs p constr_longident in
      fun ~attrs ~loc ~docs -> Te.rebind id lid ~attrs ~loc ~docs
    end
    else begin
      let vars, args, res = generalized_constructor_arguments p in
      fun ~attrs ~loc ~docs -> Te.decl id ~vars ~args ?res ~attrs ~loc ~docs
    end
  in
  let attrs2 = attributes p in
  let attrs = post_item_attributes p in
  let loc, docs = item_loc_docs p startp in
  ( Te.mk_exception ~attrs ~loc
      (constructor ~attrs:(attrs1 @ attrs2) ~loc ~docs),
    ext )

and str_exception_declaration p = exception_declaration ~rebind:true p

and sig_exception_declaration p = exception_declaration ~rebind:false p

and let_exception_declaration p =
  let startp = p.startp in
  let id = constr_name p in
  let vars, args, res = generalized_constructor_arguments p in
  let attrs = attributes p in
  Te.decl id ~vars ~args ?res ~attrs ~loc:(loc_of p startp)

(* Type extensions *)

(* The rest of a type extension, after its name. *)
and type_extension_body ~in_sig p ~startp ~ext ~attrs1 ~nonrec_loc
    ~params tid =
  expect p PLUSEQ;
  let priv = private_flag p in
  let constructor = extension_constructor ~in_sig in
  let cs =
    if p.token == BAR || starts_constr_ident p.token then
      expecting p (is_token BAR) (fun p ->
        let first = constructor p in
        first :: repeat p ~starts:(is_token BAR) constructor)
    else begin
      unexpected p [a_constructor];
      []
    end
  in
  let attrs2 = post_item_attributes p in
  report_nonrec_flag p nonrec_loc;
  let loc, docs = item_loc_docs p startp in
  let attrs = attrs1 @ attrs2 in
  Type_extension
    (Te.mk tid cs ~params ~priv ~attrs ~docs ~loc, ext)

(* [extension_constructor(opening)]: a declaration or, unless [in_sig], a
   rebinding. *)
and extension_constructor ~in_sig p =
  let startp = p.startp in
  ignore (accept p BAR : bool);
  let cid = constr_name p in
  let constructor =
    if p.token == EQUAL then begin
      if in_sig then report_rebind_in_signature p;
      advance p;
      let lid = with_rhs p constr_longident in
      fun ~attrs ~loc ~info -> Te.rebind cid lid ~attrs ~loc ~info
    end
    else begin
      let vars, args, res = generalized_constructor_arguments p in
      fun ~attrs ~loc ~info -> Te.decl cid ~vars ~args ?res ~attrs ~loc ~info
    end
  in
  let attrs = attributes p in
  let info = symbol_info p.prev_endp in
  constructor ~attrs ~loc:(loc_of p startp) ~info

(* [with] constraints *)

(* [=] or [:=]: whether it is the latter. *)
and with_constraint_binder p =
  match p.token with
  | EQUAL ->
    advance p;
    false
  | COLONEQUAL ->
    advance p;
    true
  | _ ->
    unexpected p [sym EQUAL; sym COLONEQUAL];
    false

and with_constraint p =
  let startp = p.startp in
  match p.token with
  | TYPE ->
    advance p;
    let params = type_parameters p in
    let lid =
      if is_ident p.token then with_rhs p label_longident
      else begin
        unexpected p [a_type_name];
        lid_hole p
      end
    in
    let lident = loc_last lid in
    let lident = if lident.txt = hole_name then make_ghost lident else lident in
    (* After an error in the name, ignore one token before [=] or [:=]. *)
    begin match p.token, peek p 1 with
    | (EQUAL | COLONEQUAL), _ -> ()
    | _, (EQUAL | COLONEQUAL) ->
      unexpected p [sym EQUAL; sym COLONEQUAL];
      advance p
    | _ -> ()
    end;
    if accept p COLONEQUAL then begin
      let manifest = core_type_no_attr p in
      Pwith_typesubst
        (lid, Type.mk lident ~params ~manifest ~loc:(loc_of p startp))
    end
    else begin
      expect ~expected:[sym EQUAL; sym COLONEQUAL] p EQUAL;
      let priv = if accept p PRIVATE then Private else Public in
      let manifest = core_type_no_attr p in
      let cstrs = constraints p in
      Pwith_type
        (lid, Type.mk lident ~params ~cstrs ~manifest ~priv
                ~loc:(loc_of p startp))
    end
  | MODULE ->
    advance p;
    if accept p TYPE then begin
      let lid = with_rhs p mty_longident in
      let subst = with_constraint_binder p in
      let rhs = module_type_in_constraint p ~subst in
      if subst then Pwith_modtypesubst (lid, rhs) else Pwith_modtype (lid, rhs)
    end
    else begin
      let lid = with_rhs p mod_longident in
      let subst = with_constraint_binder p in
      let rhs = with_rhs p mod_ext_longident in
      if subst then Pwith_modsubst (lid, rhs) else Pwith_module (lid, rhs)
    end
  | KIND ->
    advance p;
    let lid = with_rhs p label_longident in
    let subst = with_constraint_binder p in
    let jka = jkind_annotation_no_with_kinds p in
    let decl =
      { pjkind_name = loc_last lid;
        pjkind_manifest = Some jka;
        pjkind_attributes = [];
        pjkind_loc = loc_of p startp }
    in
    if subst then Pwith_jkindsubst (lid, decl) else Pwith_jkind (lid, decl)
  | _ ->
    unexpected p [sym TYPE; sym MODULE; sym KIND];
    let lid = lid_hole p in
    Pwith_type
      (lid, Type.mk (loc_last lid) ~manifest:(typ_hole p) ~loc:(hole_loc p))

(* Jkind declarations *)

and jkind_decl p =
  let startp = p.startp in
  advance p;
  let attrs1 = attributes p in
  let pjkind_name = lident_loc p a_kind_name in
  let pjkind_manifest =
    if accept p EQUAL then Some (jkind_annotation p) else None
  in
  let attrs2 = post_item_attributes p in
  let pjkind_loc, docs = item_loc_docs p startp in
  let pjkind_attributes = add_docs_attrs docs (attrs1 @ attrs2) in
  { pjkind_name; pjkind_manifest; pjkind_attributes; pjkind_loc }

(* Laws *)

and law_declaration p =
  let startp = p.startp in
  advance p;
  begin match p.token with
  | OPTLABEL name ->
    let notes =
      [ hint "%a is read as an optional label: write %a."
          code ("?" ^ name ^ ":")
          code ("law_? " ^ name ^ " :") ]
    in
    unexpected ~notes p [sym QUESTION];
    advance p
  | _ -> expect p QUESTION
  end;
  let attrs1 = attributes p in
  let plaw_name = lident_loc p a_law_name in
  let plaw_params =
    repeat p
      ~starts:(function LIDENT _ | LPAREN -> true | _ -> false)
      law_param
  in
  expect ~expected:[a_parameter; sym COLON] p COLON;
  let plaw_assumptions, plaw_conclusion = law_body p in
  let attrs2 = post_item_attributes p in
  let plaw_loc, docs = item_loc_docs p startp in
  let plaw_attributes = add_docs_attrs docs (attrs1 @ attrs2) in
  { plaw_name; plaw_params; plaw_assumptions; plaw_conclusion;
    plaw_attributes; plaw_loc }

(* [law_param] *)
and law_param p =
  match p.token with
  | LPAREN ->
    delimited p ~opening:"(" RPAREN (fun p ->
      let name =
        expecting p (is_token COLON) (fun p -> lident_loc p an_identifier)
      in
      expect p COLON;
      name, Some (core_type p))
  | _ -> lident_loc p an_identifier, None

(* [law_body]: the assumptions and the conclusion. *)
and law_body p =
  let rec loop assumptions =
    let e = expecting p (is_token IMPLIES) expr in
    if p.token == SEMI then begin
      let notes =
        [ note "The clauses of a law are expressions, not sequences: \
                parenthesize the sequence." ]
      in
      unexpected ~notes p [sym IMPLIES]
    end;
    if accept p IMPLIES then loop (e :: assumptions)
    else List.rev assumptions, e
  in
  loop []


(* Entry points *)

and implementation p = at_eof ~expected:[a_structure_item] structure p

and interface p = at_eof ~expected:[a_signature_item] signature p

(* A toplevel phrase is ended by [;;], which is not consumed: reading the
   token that follows would make the toplevel wait for more input. *)
and toplevel_phrase p =
  match p.token with
  | EOF when p.recovering && has_errors p ->
    (* The phrase was only a lexer error: return it before the end. *)
    Ptop_def []
  | EOF -> raise End_of_file
  | _ ->
    let phrase =
      expecting p (is_token SEMISEMI) (fun p ->
        match p.token with
        | HASH | HASH_SUFFIX -> toplevel_directive p
        | _ -> Ptop_def (toplevel_definitions p))
    in
    if p.token != SEMISEMI then begin
      unexpected p [sym SEMISEMI];
      resync p ~until:(is_token SEMISEMI)
    end;
    phrase

(* An expression, or definitions, up to the [;;] *)
and toplevel_definitions p =
  let startp = p.startp in
  let definitions p =
    definition_list p ~starts:starts_structure_item
      ~definition:structure_definition
      ~report:(fun p _ -> unexpected p [a_structure_item; sym SEMISEMI])
      ()
  in
  let defs =
    if structure_head_is_expr p then begin
      let head_startp = p.startp in
      match in_item p ~starts:starts_structure_element structure_head with
      | Head_expr item -> text_str head_startp @ [ item ]
      | Head_item item ->
        let first = text_str head_startp @ [ item ] in
        let rest = definitions p in
        first @ rest
    end
    else definitions p
  in
  let startp, endp = sloc p startp in
  extra_str startp endp defs

and use_file p =
  let startp = p.startp in
  (* [optional_use_file_standalone_expression] *)
  let standalone p =
    if structure_head_is_expr p then begin
      let startp = p.startp in
      let (Head_expr item | Head_item item) =
        in_item p ~starts:starts_structure_element structure_head
      in
      text_def startp @ [ Ptop_def [ item ] ]
    end
    else []
  in
  let first = standalone p in
  let rest =
    definition_list p
      ~starts:(fun token ->
        starts_structure_item token || starts_directive token)
      ~semisemi:(fun p ->
        advance p;
        standalone p)
      ~definition:use_file_definition
      ~report:(fun p _ -> unexpected p [a_structure_item; sym SEMISEMI])
      ()
  in
  let startp, endp = sloc p startp in
  extra_def startp endp (first @ rest)

(* A structure item or a directive, with the text before it *)
and use_file_definition p =
  let startp = p.startp in
  let starts = starts_structure_element in
  match p.token with
  | HASH | HASH_SUFFIX ->
    let dir = in_item p ~starts toplevel_directive in
    mark_rhs_docs startp p.prev_endp;
    text_def startp @ [ dir ]
  | _ ->
    let item = in_item p ~starts structure_item in
    text_def startp @ [ Ptop_def [ item ] ]

(* Functor arguments *)

and functor_arg p =
  let startp = p.startp in
  let arg =
    delimited p ~opening:"(" RPAREN (fun p ->
      match p.token with
      | RPAREN -> Unit
      | _ ->
        let name = module_name_rhs p in
        expect p COLON;
        let mty, modes = module_type_with_optional_modes p in
        Named (name, mty, modes))
  in
  startp, arg

(* [functor_args], in reverse order *)
and functor_args p =
  match p.token with
  | LPAREN ->
    List.rev (repeat p ~starts:(is_token LPAREN) functor_arg)
  | _ ->
    unexpected p [sym LPAREN];
    []

and module_name p =
  match p.token with
  | UIDENT name ->
    advance p;
    Some name
  | UNDERSCORE ->
    advance p;
    None
  | _ ->
    unexpected p [a_module_name];
    None

(* [mkrhs(module_name)] *)
and module_name_rhs p =
  match p.token with
  | UIDENT _ | UNDERSCORE -> with_rhs p module_name
  | _ ->
    unexpected p [a_module_name];
    let hole = mkloc None (hole_loc p) in
    (* A lowercase name is probably the intended one: skip it. *)
    (match p.token with
     | LIDENT _ when not (wanted p) -> advance p
     | _ -> ());
    hole

and module_name_modal p =
  module_name_modal_with p ~name:module_name_rhs ~modes:at_mode_expr

and module_name_modal_atat p =
  module_name_modal_with p ~name:module_name_rhs ~modes:atat_modalities_expr

(* Module expressions *)

and module_expr p =
  match p.token with
  | SIG ->
    report p (Expecting (current_loc p, "struct"));
    skip p;
    mod_hole p
  | _ ->
    required p [a_module_expression] ~starts:starts_module_expr
      ~hole:mod_hole (fun p ->
        let startp = p.startp in
        let me = module_expr_head p in
        module_expr_postfix p startp me)

(* A module expression without the applications and attributes that may
   follow it. *)
and module_expr_head p =
  let startp = p.startp in
  match p.token with
  | STRUCT ->
    let attrs, s =
      delimited p ~opening:"struct" END (fun p ->
        let attrs = attributes p in
        let s = structure_until p ~closer:END in
        attrs, s)
    in
    mkmod ~loc:(sloc p startp) ~attrs (Pmod_structure s)
  | FUNCTOR ->
    advance p;
    let attrs = attributes p in
    let args = functor_args p in
    expect p MINUSGREATER;
    let body = module_expr p in
    let endp = p.prev_endp in
    wrap_mod_attrs ~loc:(sloc p startp) attrs
      (List.fold_left
         (fun acc (startpos, arg) ->
           mkmod ~loc:(startpos, endp) (Pmod_functor (arg, acc)))
         body args)
  | LPAREN -> paren_module_expr p
  | UIDENT _ ->
    let lid = with_rhs p mod_longident in
    mkmod ~loc:(sloc p startp) (Pmod_ident lid)
  | UNDERSCORE ->
    advance p;
    mkmod ~loc:(sloc p startp) Pmod_hole
  | _ ->
    let ext = extension p in
    mkmod ~loc:(sloc p startp) (Pmod_extension ext)

(* Functor applications and attributes *)
and module_expr_postfix p startp me =
  match p.token with
  | LPAREN when peek p 1 == RPAREN ->
    advance p;
    advance p;
    module_expr_postfix p startp
      (mkmod ~loc:(sloc p startp) (Pmod_apply_unit me))
  | LPAREN ->
    let arg = paren_module_expr p in
    module_expr_postfix p startp
      (mkmod ~loc:(sloc p startp) (Pmod_apply (me, arg)))
  | LBRACKETAT ->
    let attr = attribute p in
    let me =
      match attr with
      | { attr_name = { txt = "jane.non_erasable.instances"; loc = _ };
          attr_payload = PStr [];
          _ } ->
        protect p
          ~default:(fun () -> me)
          (fun () -> mkmod ~loc:(sloc p startp) (pmod_instance me))
      | attr -> Mod.attr me attr
    in
    module_expr_postfix p startp me
  | _ -> me

and paren_module_expr p =
  let startp = p.startp in
  match peek p 1 with
  | VAL ->
    let attrs, e =
      delimited p ~opening:"(" RPAREN (fun p ->
        advance p;
        let attrs = attributes p in
        let e = expr_colon_package_type p in
        attrs, e)
    in
    mkmod ~loc:(sloc p startp) ~attrs (Pmod_unpack e)
  | _ ->
    let me, constr =
      delimited p ~opening:"(" RPAREN (fun p ->
        let me =
          expecting p
            (fun token -> token == COLON || token == AT)
            module_expr
        in
        match p.token with
        | COLON | AT -> me, Some (module_constraint p)
        | _ -> me, None)
    in
    match constr with
    | None -> me
    | Some (mty, modes) ->
      mkmod ~loc:(sloc p startp) (Pmod_constraint (me, mty, modes))

(* [expr_colon_package_type], in [(val ...)] *)
and expr_colon_package_type p =
  let startp = p.startp in
  let e =
    expecting p (fun token -> token == COLON || token == COLONGREATER) expr
  in
  match p.token with
  | COLON ->
    advance p;
    let ty =
      expecting p (is_token COLONGREATER) package_type
    in
    if accept p COLONGREATER then begin
      let ty' = package_type p in
      ghexp ~loc:(sloc p startp) (Pexp_coerce (e, Some ty, ty'))
    end
    else ghexp_constraint ~loc:(sloc p startp) ~exp:e ~cty:(Some ty) ~modes:[]
  | COLONGREATER ->
    advance p;
    let ty = package_type p in
    ghexp ~loc:(sloc p startp) (Pexp_coerce (e, None, ty))
  | _ -> e

(* [module_constraint], at [:] or [@] *)
and module_constraint p =
  match p.token with
  | COLON ->
    advance p;
    let mty, modes = module_type_with_optional_modes p in
    Some mty, modes
  | _ -> None, at_mode_expr p

(* Module types *)

and module_type p =
  module_type_without_modes p
    (module_type_levels p ~with_allowed:true ~arrow_allowed:true)

and module_type_with_optional_modes p =
  module_type_levels p ~with_allowed:true ~arrow_allowed:true

(* The module type of a [with module type M = ...] constraint (or [:=] if
   [subst]). Since [=] has a higher precedence than [with] and [->], the
   constraint ends before them, unless they belong to a nested functor type.
   [:=] has a precedence between [with] and [->]. *)
and module_type_in_constraint p ~subst =
  module_type_without_modes p
    (module_type_levels p ~with_allowed:false ~arrow_allowed:subst)

(* A module type with modes must be the parameter of a functor type. *)
and module_type_without_modes p (mty, modes) =
  (match modes with
   | [] -> ()
   | _ :: _ -> unexpected p [sym MINUSGREATER]);
  mty

(* [module_type_with_optional_modes]. At its top level (outside of the
   results of functor types), [with] constraints are parsed only if
   [with_allowed], and a functor type [S -> T] only if [arrow_allowed] or [S]
   has modes. *)
and module_type_levels p ~with_allowed ~arrow_allowed =
  let startp = p.startp in
  let operand = module_type_operand p ~with_allowed in
  module_type_arrows p startp operand ~with_allowed ~arrow_allowed

and module_type_arrows p startp (mty, modes) ~with_allowed ~arrow_allowed =
  match p.token with
  | MINUSGREATER when arrow_allowed || modes <> [] ->
    advance p;
    let result, result_modes = module_type_with_optional_modes p in
    let functor_type =
      mkmty ~loc:(sloc p startp)
        (Pmty_functor (Named (mknoloc None, mty, modes), result, result_modes))
    in
    module_type_arrows p startp
      (module_type_after_functor p startp functor_type result_modes
         ~with_allowed)
      ~with_allowed ~arrow_allowed
  | _ -> mty, modes

(* A functor type whose result has modes is complete: attributes and [with]
   constraints that follow apply to it. *)
and module_type_after_functor p startp functor_type result_modes
    ~with_allowed =
  match result_modes with
  | [] -> functor_type, []
  | _ :: _ -> module_type_postfix p startp functor_type ~with_allowed

(* A module type that can be the parameter of an anonymous functor type: no
   [->] at the top, except in the result of a functor. If it is atomic, it can
   be followed by modes. *)
and module_type_operand p ~with_allowed =
  let startp = p.startp in
  match p.token with
  | FUNCTOR ->
    advance p;
    let attrs = attributes p in
    let args = functor_args p in
    expect p MINUSGREATER;
    let (_, result_modes) as result = module_type_with_optional_modes p in
    let functor_type =
      wrap_mty_attrs ~loc:(sloc p startp) attrs (mk_functor_typ args result)
    in
    module_type_after_functor p startp functor_type result_modes ~with_allowed
  | LPAREN when module_type_at_functor_arg p ->
    let args = functor_args p in
    expect p MINUSGREATER;
    let (_, result_modes) as result = module_type_with_optional_modes p in
    module_type_after_functor p startp (mk_functor_typ args result)
      result_modes ~with_allowed
  | MODULE ->
    advance p;
    expect p TYPE;
    expect p OF;
    let attrs = attributes p in
    let me = module_expr p in
    module_type_postfix p startp ~with_allowed
      (mkmty ~loc:(sloc p startp) ~attrs (Pmty_typeof me))
  | token when starts_extension token ->
    let ext = extension p in
    module_type_postfix p startp ~with_allowed
      (mkmty ~loc:(sloc p startp) (Pmty_extension ext))
  | token when starts_module_type_atomic token -> begin
      let mty = module_type_atomic p in
      match p.token with
      | AT -> mty, at_mode_expr p
      | _ -> module_type_postfix p startp mty ~with_allowed
    end
  | STRUCT ->
    report p (Expecting (current_loc p, "sig"));
    skip p;
    mty_hole p, []
  | _ ->
    required p [a_module_type] ~starts:starts_module_type
      ~hole:(fun p -> mty_hole p, [])
      (module_type_operand ~with_allowed)

(* Attributes and [with] constraints *)
and module_type_postfix p startp mty ~with_allowed =
  match p.token with
  | LBRACKETAT ->
    let attr = attribute p in
    module_type_postfix p startp (Mty.attr mty attr) ~with_allowed
  | WITH when with_allowed -> begin
      advance p;
      match p.token with
      | UIDENT _ ->
        let lid = with_rhs p mod_ext_longident in
        module_type_postfix p startp ~with_allowed
          (mkmty ~loc:(sloc p startp) (Pmty_strengthen (mty, lid)))
      | TYPE | MODULE | KIND ->
        let constraints =
          expecting p (is_token AND) (fun p ->
            separated p ~sep:AND with_constraint)
        in
        module_type_postfix p startp ~with_allowed
          (mkmty ~loc:(sloc p startp) (Pmty_with (mty, constraints)))
      | _ ->
        unexpected p [sym TYPE; sym MODULE; sym KIND; a_module_path];
        mty, []
    end
  | _ -> mty, []

(* At a token that satisfies [starts_module_type_atomic] *)
and module_type_atomic p =
  let startp = p.startp in
  match p.token with
  | SIG ->
    let attrs, s =
      delimited p ~opening:"sig" END (fun p ->
        let attrs = attributes p in
        let s = signature_until p ~closer:END in
        attrs, s)
    in
    mkmty ~loc:(sloc p startp) ~attrs (Pmty_signature s)
  | LPAREN -> delimited p ~opening:"(" RPAREN module_type
  | _ ->
    let lid = with_rhs p mty_longident in
    mkmty ~loc:(sloc p startp) (Pmty_ident lid)

(* Shared by structures and signatures *)

(* [item_extension post_item_attributes], with the docstrings *)
and item_extension_with_attributes p =
  let startp = p.startp in
  let ext = item_extension p in
  let attrs = post_item_attributes p in
  let docs = symbol_docs (sloc p startp) in
  ext, add_docs_attrs docs attrs

(* [include_statement(thing)] *)
and include_statement :
      'a. t -> (t -> 'a) -> 'a include_infos * string Location.loc option =
  fun p thing ->
  let startp = p.startp in
  advance p;
  let kind = if accept p FUNCTOR then Functor else Structure in
  let ext = ext p in
  let attrs1 = attributes p in
  let thing = thing p in
  let attrs2 = post_item_attributes p in
  let loc, docs = item_loc_docs p startp in
  Incl.mk ~kind thing ~attrs:(attrs1 @ attrs2) ~loc ~docs, ext

(* Structures *)

(* An expression with attributes, as a structure item ([str_exp]) *)
and str_exp p =
  let e = seq_expr p in
  str_exp_attributes p e

and str_exp_attributes p e =
  let attrs = post_item_attributes p in
  mkstrexp e attrs

(* Where a standalone expression is allowed, a [let] is either the beginning
   of a [let ... in] expression or a definition. *)
and structure_head p =
  let is_let_definition =
    match p.token with
    | LET -> (
        match peek p 1 with
        | MODULE | OPEN | EXCEPTION -> false
        | _ -> true)
    | _ -> false
  in
  if not is_let_definition then Head_expr (str_exp p)
  else begin
    let startp = p.startp in
    let lbs = let_bindings ~ext:true p in
    if accept p IN then
      Head_expr (str_exp_attributes p (seq_expr_after_let_in p startp lbs))
    else Head_item (structure_item_of_let_bindings p startp lbs)
  end

(* [optional_structure_standalone_expression], or a [let] definition, with the
   text before it *)
and structure_standalone p ~ends =
  if structure_head_is_expr p && not (p.token == LET && ends ()) then begin
    let startp = p.startp in
    match in_item p ~starts:starts_structure_element structure_head with
    | Head_expr item ->
      let items = text_str startp @ [ item ] in
      mark_rhs_docs startp p.prev_endp;
      items
    | Head_item item -> text_str startp @ [ item ]
  end
  else []

(* A structure item, with the text before it *)
and structure_definition p =
  let startp = p.startp in
  let item = in_item p ~starts:starts_structure_element structure_item in
  text_str startp @ [ item ]

and structure p = structure_until p ~closer:EOF

(* A structure that is followed by [closer] (for error messages). *)
and structure_until p ~closer =
  let startp = p.startp in
  let ends = list_ends p ~closer in
  let first = structure_standalone p ~ends in
  let rest =
    definition_list p ~starts:starts_structure_item
      ~semisemi:(fun p ->
        let text = text_str p.startp in
        advance p;
        let items = structure_standalone p ~ends in
        text @ items)
      ~ends ~definition:structure_definition
      ~report:(fun p items ->
        let notes =
          match p.token, items with
          | IN, { pstr_desc = Pstr_value _; _ } :: _ ->
            [ hint
                "A definition has no %a. An expression can only be at the \
                 beginning of a structure or after %a."
                code "in" code ";;" ]
          | _ -> []
        in
        unexpected ~notes p (a_structure_item :: expected_closer closer))
      ()
  in
  let startp, endp = sloc p startp in
  extra_str startp endp (first @ rest)

and structure_item_of_let_bindings p startp lbs =
  let loc = sloc p startp in
  protect p
    ~default:(fun () ->
      val_of_let_bindings ~loc { lbs with lbs_mutable = Immutable })
    (fun () -> val_of_let_bindings ~loc lbs)

and structure_item p =
  let startp = p.startp in
  let wrap item_ext = wrap_mkstr_ext ~loc:(sloc p startp) item_ext in
  match p.token with
  | LET ->
    let lbs = let_bindings ~ext:true p in
    structure_item_of_let_bindings p startp lbs
  | LBRACKETATATAT ->
    let attr = floating_attribute p in
    mkstr ~loc:(sloc p startp) (Pstr_attribute attr)
  | KIND ->
    let decl = jkind_decl p in
    mkstr ~loc:(sloc p startp) (Pstr_jkind decl)
  | LAW ->
    let decl = law_declaration p in
    mkstr ~loc:(sloc p startp) (Pstr_law decl)
  | EXTERNAL -> wrap (pstr_primitive (primitive_declaration p))
  | VAL -> wrap (pstr_primitive (value_description p))
  | TYPE -> wrap (str_type_item p)
  | EXCEPTION -> wrap (pstr_exception (str_exception_declaration p))
  | MODULE -> wrap (str_module_item p)
  | OPEN ->
    let body, ext = open_declaration p in
    wrap (Pstr_open body, ext)
  | CLASS when peek p 1 == TYPE ->
    let ext, decls = class_type_declarations p in
    wrap (Pstr_class_type decls, ext)
  | CLASS ->
    let ext, decls = class_declarations p in
    wrap (Pstr_class decls, ext)
  | INCLUDE ->
    let incl, ext = include_statement p module_expr in
    wrap (Pstr_include incl, ext)
  | token when starts_item_extension token ->
    let ext, attrs = item_extension_with_attributes p in
    mkstr ~loc:(sloc p startp) (Pstr_extension (ext, attrs))
  | _ ->
    unexpected p [a_structure_item];
    mkstr ~loc:(sloc p startp) (Pstr_eval (expr_hole p, []))

(* At [module]: a module binding, recursive module bindings or a module type
   declaration. *)
and str_module_item p =
  match peek p 1 with
  | TYPE ->
    let body, ext = module_type_declaration p in
    Pstr_modtype body, ext
  | _ ->
    let startp = p.startp in
    advance p;
    let ext = ext p in
    let attrs1 = attributes p in
    match p.token with
    | REC ->
      advance p;
      let first = module_binding_rest p startp ~attrs1 in
      let rest = repeat p ~starts:(is_token AND) and_module_binding in
      pstr_recmodule (ext, first :: rest)
    | _ -> Pstr_module (module_binding_rest p startp ~attrs1), ext

(* A module binding, from its name. [and_startp] is the position of the [and]
   that introduces it, if any. *)
and module_binding_rest ?and_startp p startp ~attrs1 =
  let name, modes = module_name_modal p in
  let body = module_binding_body p in
  let attrs2 = post_item_attributes p in
  let loc, docs = item_loc_docs p startp in
  let text = Option.map symbol_text and_startp in
  let body = maybe_pmod_constraint modes body in
  Mb.mk name body ~attrs:(attrs1 @ attrs2) ~loc ?text ~docs

and and_module_binding p =
  let startp = p.startp in
  advance p;
  let attrs1 = attributes p in
  module_binding_rest p startp ~attrs1 ~and_startp:startp

and module_binding_body p =
  let startp = p.startp in
  match p.token with
  | EQUAL ->
    advance p;
    module_expr p
  | COLON | AT ->
    let mty, modes = expecting p (is_token EQUAL) module_constraint in
    expect p EQUAL;
    let me = module_expr p in
    mkmod ~loc:(sloc p startp) (Pmod_constraint (me, mty, modes))
  | LPAREN ->
    let _, arg = functor_arg p in
    let body = module_binding_body p in
    mkmod ~loc:(sloc p startp) (Pmod_functor (arg, body))
  | _ ->
    unexpected p [sym EQUAL; sym COLON];
    (* Go on as if [=] was missing. *)
    if starts_module_expr p.token then module_expr p else mod_hole p

and module_type_declaration p =
  snd (module_type_declaration_or_subst p ~subst:false)

(* At [module type]. A substitution ([:=]) is accepted only if [subst]. *)
and module_type_declaration_or_subst p ~subst =
  let startp = p.startp in
  advance p;
  advance p;
  let ext = ext p in
  let attrs1 = attributes p in
  let id = with_rhs p ident in
  let kind, typ =
    match p.token with
    | COLONEQUAL when subst ->
      advance p;
      Module_type_substitution, Some (module_type p)
    | EQUAL ->
      advance p;
      Module_type_declaration, Some (module_type p)
    | _ -> Module_type_declaration, None
  in
  let attrs2 = post_item_attributes p in
  (* An abstract module type: what follows must end it. *)
  if Option.is_none typ then begin
    let starts_element, expected =
      if subst then
        ( starts_signature_element,
          [sym EQUAL; sym COLONEQUAL; a_signature_item] )
      else starts_structure_element, [sym EQUAL; a_structure_item]
    in
    if not (starts_element p.token || wanted p) then unexpected p expected
  end;
  let loc, docs = item_loc_docs p startp in
  ( kind,
    (Mtd.mk id ?typ ~attrs:(attrs1 @ attrs2) ~loc ~docs, ext) )

and open_declaration p =
  let startp = p.startp in
  advance p;
  let override = override_flag p in
  let ext = ext p in
  let attrs1 = attributes p in
  let me = module_expr p in
  let attrs2 = post_item_attributes p in
  let loc, docs = item_loc_docs p startp in
  Opn.mk me ~override ~attrs:(attrs1 @ attrs2) ~loc ~docs, ext

and open_description p =
  let startp = p.startp in
  advance p;
  let override = override_flag p in
  let ext = ext p in
  let attrs1 = attributes p in
  let id = module_path p in
  let attrs2 = post_item_attributes p in
  let loc, docs = item_loc_docs p startp in
  Opn.mk id ~override ~attrs:(attrs1 @ attrs2) ~loc ~docs, ext

(* [mkrhs(mod_ext_longident)] *)
and module_path p =
  required p [a_module_path] ~starts:is_uident ~hole:lid_hole
    (fun p -> with_rhs p mod_ext_longident)

(* Signatures *)

and signature p = signature_until p ~closer:EOF

and signature_until p ~closer =
  let startp = p.startp in
  let modalities = optional_atat_modalities_expr p in
  let items_startp = p.startp in
  let items =
    definition_list p ~starts:starts_signature_item
      ~semisemi:(fun p ->
        let text = text_sig p.startp in
        advance p;
        text)
      ~ends:(list_ends p ~closer) ~definition:signature_definition
      ~report:(fun p _ ->
        unexpected p (a_signature_item :: expected_closer closer))
      ()
  in
  let items_startp, items_endp = sloc p items_startp in
  let items = extra_sig items_startp items_endp items in
  { psg_modalities = modalities;
    psg_items = items;
    psg_loc = loc_of p startp }

(* A signature item, with the text before it *)
and signature_definition p =
  let startp = p.startp in
  let item = in_item p ~starts:starts_signature_element signature_item in
  text_sig startp @ [ item ]

and signature_item p =
  let startp = p.startp in
  let wrap item_ext = wrap_mksig_ext ~loc:(sloc p startp) item_ext in
  match p.token with
  | LBRACKETATATAT ->
    let attr = floating_attribute p in
    mksig ~loc:(sloc p startp) (Psig_attribute attr)
  | KIND ->
    let decl = jkind_decl p in
    mksig ~loc:(sloc p startp) (Psig_jkind decl)
  | LAW ->
    let decl = law_declaration p in
    mksig ~loc:(sloc p startp) (Psig_law decl)
  | VAL -> wrap (psig_value (value_description p))
  | EXTERNAL -> wrap (psig_value (primitive_declaration p))
  | TYPE -> wrap (sig_type_item p)
  | EXCEPTION -> wrap (psig_exception (sig_exception_declaration p))
  | MODULE -> wrap (sig_module_item p)
  | OPEN ->
    let body, ext = open_description p in
    wrap (Psig_open body, ext)
  | CLASS when peek p 1 == TYPE ->
    let ext, decls = class_type_declarations p in
    wrap (Psig_class_type decls, ext)
  | CLASS ->
    let ext, decls = class_descriptions p in
    wrap (Psig_class decls, ext)
  | INCLUDE ->
    let incl, ext = include_statement p module_type in
    let modalities = optional_atat_modalities_expr p in
    wrap (Psig_include (incl, modalities), ext)
  | token when starts_item_extension token ->
    let ext, attrs = item_extension_with_attributes p in
    mksig ~loc:(sloc p startp) (Psig_extension (ext, attrs))
  | _ ->
    unexpected p [a_signature_item];
    mksig ~loc:(sloc p startp)
      (Psig_extension ((name_hole p, PStr []), []))

(* At [module]: a module declaration, alias or substitution, recursive module
   declarations, or a module type declaration or substitution. *)
and sig_module_item p =
  match peek p 1 with
  | TYPE -> begin
      match module_type_declaration_or_subst p ~subst:true with
      | Module_type_declaration, (body, ext) -> Psig_modtype body, ext
      | Module_type_substitution, (body, ext) -> Psig_modtypesubst body, ext
    end
  | _ ->
    let startp = p.startp in
    advance p;
    let ext = ext p in
    let attrs1 = attributes p in
    match p.token with
    | REC ->
      advance p;
      let first = module_declaration_rec_rest p startp ~attrs1 in
      let rest = repeat p ~starts:(is_token AND) and_module_declaration in
      Psig_recmodule (first :: rest), ext
    | UIDENT name when peek p 1 == COLONEQUAL ->
      Psig_modsubst (module_subst_rest p startp ~attrs1 name), ext
    | _ -> Psig_module (module_declaration_rest p startp ~attrs1), ext

(* A module substitution, from its name *)
and module_subst_rest p startp ~attrs1 name =
  let name_startp = p.startp in
  advance p;
  let uid = mkrhs name (sloc p name_startp) in
  advance p;
  let body = module_path p in
  let attrs2 = post_item_attributes p in
  let loc, docs = item_loc_docs p startp in
  Ms.mk uid body ~attrs:(attrs1 @ attrs2) ~loc ~docs

(* A module declaration or alias, from its name *)
and module_declaration_rest p startp ~attrs1 =
  let name, name_modalities = module_name_modal_atat p in
  let mty, modalities =
    match p.token, peek p 1 with
    | EQUAL, UIDENT _ -> module_alias_body p
    | _ -> module_declaration_body p
  in
  let attrs2 = post_item_attributes p in
  let loc, docs = item_loc_docs p startp in
  Md.mk name mty ~attrs:(attrs1 @ attrs2) ~loc ~docs
    ~modalities:(name_modalities @ modalities)

(* [= module_expr_alias optional_atat_modalities_expr] *)
and module_alias_body p =
  advance p;
  let startp = p.startp in
  let id = with_rhs p mod_longident in
  let id_loc = sloc p startp in
  let attrs = attributes p in
  let body = Mty.alias ~loc:(make_loc id_loc) ~attrs id in
  let modalities = optional_atat_modalities_expr p in
  body, modalities

(* [module_declaration_body(module_type optional_atat_modalities_expr)] *)
and module_declaration_body p =
  match p.token with
  | COLON ->
    advance p;
    let mty = module_type p in
    let modalities = optional_atat_modalities_expr p in
    mty, modalities
  | LPAREN -> module_declaration_functor p, []
  | EQUAL ->
    (* Not followed by a module path, which would make it an alias *)
    advance p;
    unexpected p [a_module_path];
    let mty = module_type p in
    let modalities = optional_atat_modalities_expr p in
    mty, modalities
  | _ ->
    unexpected p [sym COLON; sym EQUAL; sym LPAREN];
    mty_hole p, []

(* [module_declaration_body(module_type_with_optional_modes)] *)
and module_declaration_body_with_modes p =
  match p.token with
  | COLON ->
    advance p;
    module_type_with_optional_modes p
  | LPAREN -> module_declaration_functor p, []
  | EQUAL ->
    unexpected p [sym COLON];
    advance p;
    module_type_with_optional_modes p
  | _ ->
    unexpected p [sym COLON; sym LPAREN];
    mty_hole p, []

and module_declaration_functor p =
  let startp = p.startp in
  let _, arg = functor_arg p in
  let result, result_modes = module_declaration_body_with_modes p in
  mkmty ~loc:(sloc p startp) (Pmty_functor (arg, result, result_modes))

(* A recursive module declaration, from its name. [and_startp] is the position
   of the [and] that introduces it, if any. *)
and module_declaration_rec_rest ?and_startp p startp ~attrs1 =
  let name = module_name_rhs p in
  expect p COLON;
  let mty = module_type p in
  let modalities = optional_atat_modalities_expr p in
  let attrs2 = post_item_attributes p in
  let loc, docs = item_loc_docs p startp in
  let text = Option.map symbol_text and_startp in
  Md.mk name mty ~attrs:(attrs1 @ attrs2) ~loc ?text ~docs
    ~modalities

and and_module_declaration p =
  let startp = p.startp in
  advance p;
  let attrs1 = attributes p in
  module_declaration_rec_rest p startp ~attrs1 ~and_startp:startp


(* Class declarations *)

and class_declarations p = class_declaration_list p class_declaration

(* [class] (or [and] if not [first]) ... [class_fun_binding] *)
and class_declaration p ~first =
  let startp = p.startp in
  advance p;
  let header = class_info_header p ~first in
  let body = class_fun_binding p in
  let attrs2 = post_item_attributes p in
  mk_class_info p ~first ~startp header body attrs2

(* What follows [class] (or [and]) up to the name of the class. *)
and class_info_header p ~first =
  let ext = if first then ext p else None in
  let attrs1 = attributes p in
  let virt = virtual_flag p in
  let params = formal_class_parameters p in
  let id = lident_loc p a_class_name in
  ext, attrs1, virt, params, id


and formal_class_parameters p =
  match p.token with
  | LBRACKET ->
    delimited p ~opening:"[" RBRACKET (fun p ->
        separated p ~sep:COMMA type_parameter)
  | _ -> []

and class_fun_binding p =
  let startp = p.startp in
  match p.token with
  | EQUAL ->
    advance p;
    class_expr p
  | COLON ->
    advance p;
    let cty = expecting p (is_token EQUAL) class_type in
    expect p EQUAL;
    let cexp = class_expr p in
    mkclass ~loc:(sloc p startp) (Pcl_constraint (cexp, cty))
  | token when starts_labeled_simple_pattern token ->
    let l, o, pat = labeled_simple_pattern p in
    let body = class_fun_binding p in
    mkclass ~loc:(sloc p startp) (Pcl_fun (l, o, pat, body))
  | _ ->
    unexpected p [sym EQUAL; sym COLON; a_parameter];
    if starts_class_expr p.token then class_expr p else class_expr_hole p

(* Class expressions *)

and class_expr p =
  let startp = p.startp in
  match p.token with
  | FUN ->
    advance p;
    let attrs = attributes p in
    let body = class_fun_def p in
    wrap_class_attrs ~loc:(sloc p startp) body attrs
  | LET when peek p 1 == OPEN ->
    advance p;
    let od, attrs = expecting p (is_token IN) class_let_open in
    expect p IN;
    let body = class_expr p in
    mkclass ~loc:(sloc p startp) ~attrs (Pcl_open (od, body))
  | LET ->
    let lbs = expecting p (is_token IN) (let_bindings ~ext:false) in
    expect p IN;
    let body = class_expr p in
    let loc = sloc p startp in
    protect p
      ~default:(fun () ->
        class_of_let_bindings ~loc { lbs with lbs_mutable = Immutable } body)
      (fun () -> class_of_let_bindings ~loc lbs body)
  | LBRACKETPERCENT | QUOTED_STRING_EXPR _ ->
    let ext = extension p in
    class_expr_attributes p (mkclass ~loc:(sloc p startp) (Pcl_extension ext))
  | LPAREN | LBRACKET | LIDENT _ | UIDENT _ | OBJECT ->
    let cexp = class_simple_expr p in
    let cexp =
      if starts_labeled_simple_expr p.token then begin
        let args =
          repeat p ~starts:starts_labeled_simple_expr labeled_simple_expr
        in
        mkclass ~loc:(sloc p startp) (Pcl_apply (cexp, args))
      end
      else cexp
    in
    class_expr_attributes p cexp
  | _ ->
    unexpected p [a_class_expression];
    class_expr_hole p

(* [OPEN override_flag attributes mod_longident] in [let open ... in]: the
   [open] and the attributes. *)
and class_let_open p =
  let open_startp = p.startp in
  expect p OPEN;
  let override = override_flag p in
  let attrs = attributes p in
  let lid = with_rhs p mod_longident in
  let od = Opn.mk ~override ~loc:(loc_of p open_startp) lid in
  od, attrs

and class_expr_attributes p cexp =
  match p.token with
  | LBRACKETAT -> class_expr_attributes p (Cl.attr cexp (attribute p))
  | _ -> cexp

and class_simple_expr p =
  let startp = p.startp in
  match p.token with
  | LPAREN ->
    let cexp, cty =
      delimited p ~opening:"(" RPAREN (fun p ->
          let cexp = expecting p (is_token COLON) class_expr in
          if accept p COLON then cexp, Some (class_type p) else cexp, None)
    in
    (match cty with
     | None -> cexp
     | Some cty -> mkclass ~loc:(sloc p startp) (Pcl_constraint (cexp, cty)))
  | OBJECT ->
    let attrs, cstr =
      delimited p ~opening:"object" END (fun p ->
          let attrs = attributes p in
          attrs, class_structure p)
    in
    mkclass ~loc:(sloc p startp) ~attrs (Pcl_structure cstr)
  | _ ->
    (* [LBRACKET], [LIDENT] or [UIDENT] *)
    let tys = actual_class_parameters p in
    let cid = with_rhs p class_longident in
    mkclass ~loc:(sloc p startp) (Pcl_constr (cid, tys))

and actual_class_parameters p =
  match p.token with
  | LBRACKET ->
    delimited p ~opening:"[" RBRACKET (fun p ->
        separated p ~sep:COMMA core_type)
  | _ -> []

(* The parameters and body of [fun], at least one parameter. *)
and class_fun_def p =
  let startp = p.startp in
  let l, o, pat =
    if starts_labeled_simple_pattern p.token then labeled_simple_pattern p
    else begin
      unexpected p [a_pattern];
      Nolabel, None, pat_hole p
    end
  in
  let body =
    match p.token with
    | MINUSGREATER ->
      advance p;
      class_expr p
    | token when starts_labeled_simple_pattern token -> class_fun_def p
    | _ ->
      unexpected p [sym MINUSGREATER; a_parameter];
      class_expr p
  in
  mkclass ~loc:(sloc p startp) (Pcl_fun (l, o, pat, body))

(* Class structures *)

and class_structure p =
  let self = class_self_pattern p in
  let fields =
    class_items p ~starts:starts_class_field ~text:text_cstr ~extra:extra_cstr
      class_field
  in
  Cstr.mk self fields

and class_self_pattern p =
  let startp = p.startp in
  match p.token with
  | LPAREN ->
    let pat, cty =
      delimited p ~opening:"(" RPAREN (fun p ->
          let pat = expecting p (is_token COLON) pattern in
          if accept p COLON then pat, Some (core_type p) else pat, None)
    in
    let loc = sloc p startp in
    (match cty with
     | None -> reloc_pat ~loc pat
     | Some _ -> mkpat_with_modes ~loc ~pat ~cty ~modes:[])
  | _ -> ghpat ~loc:(empty_span p) Ppat_any

and class_field p =
  let startp = p.startp in
  let field desc ~attrs =
    let loc, docs = item_loc_docs p startp in
    Cf.mk ~loc desc ~attrs ~docs
  in
  match p.token with
  | INHERIT ->
    advance p;
    let override = override_flag p in
    let attrs1 = attributes p in
    let cexp = class_expr p in
    let self =
      if accept p AS then Some (lident_loc p an_identifier) else None
    in
    let attrs2 = post_item_attributes p in
    field (Pcf_inherit (override, cexp, self)) ~attrs:(attrs1 @ attrs2)
  | VAL ->
    advance p;
    let v, attrs1 = class_value p in
    let attrs2 = post_item_attributes p in
    field (Pcf_val v) ~attrs:(attrs1 @ attrs2)
  | METHOD ->
    advance p;
    let meth, attrs1 = class_method p in
    let attrs2 = post_item_attributes p in
    field (Pcf_method meth) ~attrs:(attrs1 @ attrs2)
  | CONSTRAINT ->
    advance p;
    let attrs1 = attributes p in
    let cstr = constrain_field p in
    let attrs2 = post_item_attributes p in
    field (Pcf_constraint cstr) ~attrs:(attrs1 @ attrs2)
  | INITIALIZER ->
    advance p;
    let attrs1 = attributes p in
    let exp = seq_expr p in
    let attrs2 = post_item_attributes p in
    field (Pcf_initializer exp) ~attrs:(attrs1 @ attrs2)
  | LBRACKETPERCENTPERCENT | QUOTED_STRING_ITEM _ ->
    let ext = item_extension p in
    let attrs = post_item_attributes p in
    field (Pcf_extension ext) ~attrs
  | _ ->
    let attr = floating_attribute p in
    mkcf ~loc:(sloc p startp) (Pcf_attribute attr)


(* [value] in parser.mly: what follows [val] in a class structure. *)
and class_value p =
  let startp = p.startp in
  let override = override_flag p in
  let attrs = attributes p in
  (* At [virtual], which can't follow [!], and which is consumed. *)
  let virtual_ mutable_ =
    (match override with
     | Override ->
       unexpected p
         (match mutable_ with
          | Mutable -> [an_identifier]
          | Immutable -> [sym MUTABLE; an_identifier])
     | Fresh -> ());
    advance p;
    let mutable_ =
      match mutable_ with
      | Mutable -> Mutable
      | Immutable -> if accept p MUTABLE then Mutable else Immutable
    in
    let label = lident_loc p an_identifier in
    expect p COLON;
    let ty = core_type p in
    (label, mutable_, Cfk_virtual ty), attrs
  in
  let concrete mutable_ =
    let label = lident_loc p an_identifier in
    let exp =
      match p.token with
      | EQUAL ->
        advance p;
        seq_expr p
      | COLON | COLONGREATER ->
        let c = expecting p (is_token EQUAL) type_constraint in
        expect p EQUAL;
        let exp = seq_expr p in
        mkexp_type_constraint_with_modes ~loc:(sloc p startp) ~modes:[] exp c
      | _ ->
        unexpected p [sym EQUAL; sym COLON];
        seq_expr p
    in
    (label, mutable_, Cfk_concrete (override, exp)), attrs
  in
  match p.token with
  | VIRTUAL -> virtual_ Immutable
  | MUTABLE ->
    advance p;
    if p.token == VIRTUAL then virtual_ Mutable else concrete Mutable
  | _ -> concrete Immutable

(* [method_] in parser.mly: what follows [method] in a class structure. *)
and class_method p =
  let startp = p.startp in
  let override = override_flag p in
  let attrs = attributes p in
  (* At [virtual], which can't follow [!], and which is consumed. *)
  let virtual_ private_ =
    (match override with
     | Override ->
       unexpected p
         (match private_ with
          | Private -> [an_identifier]
          | Public -> [sym PRIVATE; an_identifier])
     | Fresh -> ());
    advance p;
    let private_ =
      match private_ with
      | Private -> Private
      | Public -> if accept p PRIVATE then Private else Public
    in
    let label = lident_loc p an_identifier in
    expect p COLON;
    let ty = poly_type p in
    (label, private_, Cfk_virtual ty), attrs
  in
  let concrete private_ =
    let label = lident_loc p an_identifier in
    let exp =
      match p.token with
      | COLON when peek p 1 == TYPE ->
        advance p;
        advance p;
        let newtypes_startp = p.startp in
        let newtypes = expecting p (is_token DOT) newtypes in
        expect p DOT;
        let ty = expecting p (is_token EQUAL) core_type in
        expect p EQUAL;
        let body = seq_expr p in
        let exp, poly =
          wrap_type_annotation ~loc:(sloc p startp) ~modes:[] newtypes ty body
        in
        ghexp ~loc:(sloc p newtypes_startp) (Pexp_poly (exp, Some poly))
      | COLON ->
        advance p;
        let ty_startp = p.startp in
        let ty = expecting p (is_token EQUAL) poly_type in
        expect p EQUAL;
        let body = seq_expr p in
        ghexp ~loc:(sloc p ty_startp) (Pexp_poly (body, Some ty))
      | _ ->
        let exp = strict_binding p in
        let loc = exp.pexp_loc.loc_start, exp.pexp_loc.loc_end in
        ghexp ~loc (Pexp_poly (exp, None))
    in
    (label, private_, Cfk_concrete (override, exp)), attrs
  in
  match p.token with
  | VIRTUAL -> virtual_ Public
  | PRIVATE ->
    advance p;
    if p.token == VIRTUAL then virtual_ Private else concrete Private
  | _ -> concrete Public

and constrain_field p =
  let ty1 = expecting p (is_token EQUAL) core_type in
  expect p EQUAL;
  let ty2 = core_type p in
  ty1, ty2

(* Class types *)

and class_type p =
  let startp = p.startp in
  match p.token with
  | OPTLABEL _ | QUESTION ->
    let label = optlabel p in
    class_type_arrow p ~startp (Optional label)
  | LIDENT label when peek p 1 == COLON ->
    advance p;
    advance p;
    class_type_arrow p ~startp (Labelled label)
  | OBJECT | LET -> class_signature p
  | LIDENT _ | UIDENT _ | LBRACKETPERCENT | QUOTED_STRING_EXPR _ ->
    (* A class path or an extension, or the start of the domain of an arrow,
       which tells them apart. *)
    let ty = tuple_type p in
    class_type_after_type p ~startp ty
  | LBRACKET -> (
    match peek p 1 with
    | BACKQUOTE | BAR -> class_type_arrow p ~startp Nolabel
    | _ -> class_type_bracket p)
  | token when starts_core_type token -> class_type_arrow p ~startp Nolabel
  | _ ->
    unexpected p [a_class_type];
    class_type_hole p

and class_type_arrow p ~startp label =
  let domain = expecting p (is_token MINUSGREATER) tuple_type in
  class_type_codomain p ~startp label domain

and class_type_codomain p ~startp label domain =
  expect p MINUSGREATER;
  let codomain = class_type p in
  mkcty ~loc:(sloc p startp) (Pcty_arrow (label, domain, codomain))

(* After a [tuple_type] that started a class type with a class path or an
   extension: it is either the domain of an arrow, or the class signature. *)
and class_type_after_type p ~startp ty =
  match p.token, ty.ptyp_desc with
  | MINUSGREATER, _ -> class_type_codomain p ~startp Nolabel ty
  | _,
    Ptyp_constr
      (({ txt = Lident name | Ldot (_, { txt = name; _ }); _ } as lid), [])
    when not (String.ends_with ~suffix:"#" name) ->
    (* A [type_longident] has the same syntax as a [clty_longident], but
       [tuple_type] also accepts an unboxed type name [t#] (LIDENT followed by
       HASH_SUFFIX, see [type_unboxed_longident]), which it represents as a
       [Ptyp_constr] whose last component ends with "#", and which no
       identifier can otherwise end with. Menhir rejects [t#] as a class
       path. (An [Lapply] path only comes from error recovery.) *)
    class_signature_attributes p
      (mkcty ~loc:(sloc p startp) (Pcty_constr (lid, [])))
  | _, Ptyp_extension ext ->
    class_signature_attributes p
      (mkcty ~loc:(sloc p startp) (Pcty_extension ext))
  | _ ->
    unexpected p [sym MINUSGREATER];
    class_type_hole p

(* A class type that starts with [\[]: [\[t1, t2\] c] or [\[t | ...\] -> ct]. *)
and class_type_bracket p =
  let startp = p.startp in
  let contents =
    delimited p ~opening:"[" RBRACKET (fun p ->
        let first_startp = p.startp in
        let first = core_type p in
        match p.token with
        | BAR ->
          let first = Rf.inherit_ ~loc:(loc_of p first_startp) first in
          advance p;
          let fields = separated p ~sep:BAR row_field in
          Either.Right (first :: fields)
        | _ ->
          let rec params acc =
            if accept p COMMA then params (core_type p :: acc)
            else List.rev acc
          in
          Either.Left (params [first]))
  in
  match contents with
  | Either.Left tys ->
    let cid = with_rhs p clty_longident in
    class_signature_attributes p
      (mkcty ~loc:(sloc p startp) (Pcty_constr (cid, tys)))
  | Either.Right fields ->
    let ty =
      mktyp ~loc:(sloc p startp) (Ptyp_variant (fields, Closed, None))
    in
    let ty = tuple_type_from_atomic p startp ty in
    class_type_codomain p ~startp Nolabel ty

and class_signature p =
  let startp = p.startp in
  match p.token with
  | LET ->
    advance p;
    let od, attrs = expecting p (is_token IN) class_let_open in
    expect p IN;
    let body = class_signature p in
    mkcty ~loc:(sloc p startp) ~attrs (Pcty_open (od, body))
  | _ -> class_signature_attributes p (class_signature_base p)

and class_signature_base p =
  let startp = p.startp in
  match p.token with
  | LBRACKET | LIDENT _ | UIDENT _ ->
    let tys = actual_class_parameters p in
    let cid = with_rhs p clty_longident in
    mkcty ~loc:(sloc p startp) (Pcty_constr (cid, tys))
  | LBRACKETPERCENT | QUOTED_STRING_EXPR _ ->
    let ext = extension p in
    mkcty ~loc:(sloc p startp) (Pcty_extension ext)
  | OBJECT ->
    let attrs, csig =
      delimited p ~opening:"object" END (fun p ->
          let attrs = attributes p in
          attrs, class_sig_body p)
    in
    mkcty ~loc:(sloc p startp) ~attrs (Pcty_signature csig)
  | _ ->
    unexpected p [a_class_type];
    class_type_hole p

and class_signature_attributes p cty =
  match p.token with
  | LBRACKETAT -> class_signature_attributes p (Cty.attr cty (attribute p))
  | _ -> cty

and class_sig_body p =
  let self = class_self_type p in
  let fields =
    class_items p ~starts:starts_class_sig_field ~text:text_csig
      ~extra:extra_csig class_sig_field
  in
  Csig.mk self fields

and class_self_type p =
  match p.token with
  | LPAREN -> delimited p ~opening:"(" RPAREN core_type
  | _ -> ghtyp ~loc:(empty_span p) (Ptyp_any None)

and class_sig_field p =
  let startp = p.startp in
  let field desc ~attrs =
    let loc, docs = item_loc_docs p startp in
    Ctf.mk ~loc desc ~attrs ~docs
  in
  match p.token with
  | INHERIT ->
    advance p;
    let attrs1 = attributes p in
    let cty = class_signature p in
    let attrs2 = post_item_attributes p in
    field (Pctf_inherit cty) ~attrs:(attrs1 @ attrs2)
  | VAL ->
    advance p;
    let attrs1 = attributes p in
    let mut, virt = mutable_virtual_flags p in
    let label = lident_loc p an_identifier in
    expect p COLON;
    let ty = core_type p in
    let attrs2 = post_item_attributes p in
    field (Pctf_val (label, mut, virt, ty)) ~attrs:(attrs1 @ attrs2)
  | METHOD ->
    advance p;
    let attrs1 = attributes p in
    let priv, virt = private_virtual_flags p in
    let label = lident_loc p an_identifier in
    expect p COLON;
    let ty = poly_type p in
    let attrs2 = post_item_attributes p in
    field (Pctf_method (label, priv, virt, ty)) ~attrs:(attrs1 @ attrs2)
  | CONSTRAINT ->
    advance p;
    let attrs1 = attributes p in
    let cstr = constrain_field p in
    let attrs2 = post_item_attributes p in
    field (Pctf_constraint cstr) ~attrs:(attrs1 @ attrs2)
  | LBRACKETPERCENTPERCENT | QUOTED_STRING_ITEM _ ->
    let ext = item_extension p in
    let attrs = post_item_attributes p in
    field (Pctf_extension ext) ~attrs
  | _ ->
    let attr = floating_attribute p in
    mkctf ~loc:(sloc p startp) (Pctf_attribute attr)

(* Class descriptions and class type declarations *)

and class_descriptions p = class_declaration_list p class_description

and class_description p ~first =
  let startp = p.startp in
  advance p;
  let header = class_info_header p ~first in
  expect p COLON;
  let cty = class_type p in
  let attrs2 = post_item_attributes p in
  mk_class_info p ~first ~startp header cty attrs2

and class_type_declarations p = class_declaration_list p class_type_declaration

and class_type_declaration p ~first =
  let startp = p.startp in
  advance p;
  if first then expect p TYPE;
  let header = class_info_header p ~first in
  expect p EQUAL;
  let csig = class_signature p in
  let attrs2 = post_item_attributes p in
  mk_class_info p ~first ~startp header csig attrs2


(* [pattern]: an arbitrary pattern *)
and pattern p =
  pattern_required p ~starts:starts_pattern (fun p ->
      pattern_at p ~exn:true ~min:pattern_level_as ~tuples:true)

(* [pattern_no_exn]: a pattern that doesn't begin with [exception] (nor
   [effect]) *)
and pattern_no_exn p =
  pattern_required p ~starts:starts_pattern (fun p ->
      pattern_at p ~exn:false ~min:pattern_level_as ~tuples:true)

(* Like [required], but an operator that can continue the pattern is never
   skipped: it is better to leave a hole before it. *)
and pattern_required p ~starts f =
  if starts p.token then f p
  else begin
    unexpected p [a_pattern];
    resync p ~until:(fun token -> starts token || continues_pattern token);
    if starts p.token then f p else pat_hole p
  end

(* A pattern whose operators have a binding power of at least [min]. [exn]:
   whether its leftmost pattern (and the elements of a tuple at this level)
   may begin with [exception]. [tuples]: whether a tuple may be formed at this
   level. *)
and pattern_at p ~exn ~min ~tuples =
  let startp = p.startp in
  let left =
    if starts_labeled_tuple_pattern_element p.token then
      pattern_labeled_tuple p ~exn startp
    else pattern_primary p ~exn
  in
  pattern_ops p ~exn ~min ~tuples startp left

(* An operand: a pattern at the given level, or a hole if there is none *)
and pattern_operand p ~exn ~min =
  pattern_required p ~starts:starts_pattern (fun p ->
      pattern_at p ~exn ~min ~tuples:true)

(* A tuple that begins with a labeled element: [~x, p] *)
and pattern_labeled_tuple p ~exn startp =
  let first = pattern_labeled_tuple_element p in
  if p.token == COMMA then begin
    let closed, elements = pattern_tuple_tail p ~exn [first] in
    pattern_tuple p startp closed elements
  end
  else begin
    unexpected p [sym COMMA];
    snd first
  end

(* The operators that follow [left], which started at [startp] *)
and pattern_ops p ~exn ~min ~tuples startp left =
  let continue left = pattern_ops p ~exn ~min ~tuples startp left in
  match p.token with
  | AS when min <= pattern_level_as ->
    advance p;
    continue (pattern_alias p startp left)
  | BAR when min <= pattern_level_bar ->
    advance p;
    let right = pattern_operand p ~exn:true ~min:(pattern_level_bar + 1) in
    continue (mkpat ~loc:(sloc p startp) (Ppat_or (left, right)))
  | COMMA when tuples && min <= pattern_level_comma ->
    let closed, elements = pattern_tuple_tail p ~exn [None, left] in
    continue (pattern_tuple p startp closed elements)
  | LBRACKETAT when min <= pattern_level_attribute ->
    continue (Pat.attr left (attribute p))
  | COLONCOLON when min <= pattern_level_cons ->
    let consloc = p.startp, p.endp in
    advance p;
    let right = pattern_operand p ~exn:true ~min:pattern_level_cons in
    let loc = sloc p startp in
    let args = ghpat ~loc (Ppat_tuple ([None, left; None, right], Closed)) in
    continue (mkpat_cons ~loc consloc args)
  | _ -> left

(* After [p as] *)
and pattern_alias p startp left =
  let deref = accept p DEREF in
  let name =
    match p.token with
    | LIDENT _ | LPAREN -> name_rhs p val_ident
    | _ ->
      unexpected p [an_identifier];
      name_hole p
  in
  let desc =
    if deref then Ppat_alias_deref (left, name) else Ppat_alias (left, name)
  in
  mkpat ~loc:(sloc p startp) desc

and pattern_tuple p startp closed elements =
  mkpat ~loc:(sloc p startp) (Ppat_tuple (elements, closed))

(* [, element, ..., element] and possibly [, ..], after the elements
   [reversed] (in reverse order). The current token is the [,]. An open tuple
   can be the first element of another tuple: [(a, ..), b] can be written
   [a, .., b]. *)
and pattern_tuple_tail p ~exn reversed =
  advance p;
  if accept p DOTDOT then Open, List.rev reversed
  else begin
    let element = pattern_tuple_element p ~exn in
    let reversed = element :: reversed in
    if p.token == COMMA then pattern_tuple_tail p ~exn reversed
    else Closed, List.rev reversed
  end

and pattern_tuple_element p ~exn =
  if starts_labeled_tuple_pattern_element p.token then
    pattern_labeled_tuple_element p
  else None, pattern_operand p ~exn ~min:pattern_level_attribute

(* [~x:p], [~x] or [~(x : t)] *)
and pattern_labeled_tuple_element p =
  match p.token with
  | LABEL label ->
    advance p;
    Some label, simple_pattern p
  | _ ->
    expect p TILDE;
    begin match p.token with
    | LIDENT _ ->
      let label = lident_loc p an_identifier in
      Some label.txt, pattern_of_variable_name label
    | LPAREN ->
      let pat_startp = p.startp in
      let label, cty =
        delimited p ~opening:"(" RPAREN (fun p ->
            let label = lident_loc p an_identifier in
            expect p COLON;
            label, core_type p)
      in
      let pat = pattern_of_variable_name label in
      ( Some label.txt,
        mkpat_with_modes ~loc:(pat_startp, p.prev_endp) ~modes:[] ~pat
          ~cty:(Some cty) )
    | _ ->
      unexpected p [an_identifier; sym LPAREN];
      Some hole_name, pat_hole p
    end

(* A pattern without operators: [exception p], [effect p, k] or a
   [pattern_gen] *)
and pattern_primary p ~exn =
  let startp = p.startp in
  match p.token with
  | EXCEPTION ->
    if not exn then unexpected p [a_pattern] ~notes:[pattern_exn_note ()];
    advance p;
    let ext_attrs = ext_attributes p in
    let arg = pattern_operand p ~exn:true ~min:pattern_level_app in
    mkpat_attrs ~loc:(sloc p startp) (Ppat_exception arg) ext_attrs
  | EFFECT ->
    if not exn then unexpected p [a_pattern] ~notes:[pattern_exn_note ()];
    advance p;
    let eff =
      expecting p (is_token COMMA) (fun p ->
          pattern_required p ~starts:starts_pattern_gen pattern_gen)
    in
    expect p COMMA;
    let continuation = simple_pattern p in
    mkpat ~loc:(sloc p startp) (Ppat_effect (eff, continuation))
  | _ -> pattern_gen p

(* [pattern_gen]: a simple pattern, an application of a constructor or of a
   variant, or [lazy] and friends followed by a simple pattern *)
and pattern_gen p =
  let startp = p.startp in
  let prefixed desc_of_pat =
    advance p;
    let ext_attrs = ext_attributes p in
    let pat = simple_pattern p in
    mkpat_attrs ~loc:(sloc p startp) (desc_of_pat pat) ext_attrs
  in
  match p.token with
  | ADDR -> prefixed (fun pat -> Ppat_addr (Mutable, pat))
  | ADDR_IMM -> prefixed (fun pat -> Ppat_addr (Immutable, pat))
  | DEREF -> prefixed (fun pat -> Ppat_deref pat)
  | LAZY -> prefixed (fun pat -> Ppat_lazy pat)
  | _ -> pattern_apply p startp (pattern_head p ~modes:false)

(* Applies a constructor or a variant to the argument that follows, if any *)
and pattern_apply p startp head =
  match head with
  | Pattern_complete pat -> pat
  | Pattern_constructor constr ->
    let arg =
      if not (starts_pattern p.token) then None
      else if p.token == LPAREN && peek p 1 == TYPE then begin
        let newtypes = paren_newtypes p in
        Some (newtypes, simple_pattern p)
      end
      else Some ([], pattern_operand p ~exn:true ~min:pattern_level_app)
    in
    mkpat ~loc:(sloc p startp) (Ppat_construct (constr, arg))
  | Pattern_variant tag ->
    let arg =
      if starts_pattern p.token then
        Some (pattern_operand p ~exn:true ~min:pattern_level_app)
      else None
    in
    mkpat ~loc:(sloc p startp) (Ppat_variant (tag, arg))

(* [simple_pattern] *)
and simple_pattern p = pattern_simple p ~modes:false

(* [simple_pattern_extend_modes_or_poly]: a simple pattern, or [(p : t @ m)],
   [(p @ m)], [(p : 'a. t)] *)
and simple_pattern_extend_modes_or_poly p = pattern_simple p ~modes:true

and pattern_simple p ~modes =
  let startp = p.startp in
  pattern_required p ~starts:starts_simple_pattern (fun p ->
      match pattern_head p ~modes with
      | Pattern_complete pat -> pat
      | Pattern_constructor constr ->
        mkpat ~loc:(sloc p startp) (Ppat_construct (constr, None))
      | Pattern_variant tag ->
        mkpat ~loc:(sloc p startp) (Ppat_variant (tag, None)))

(* The simple patterns. [modes]: whether a parenthesized pattern may have
   modes or a polymorphic type. *)
and pattern_head p ~modes =
  let startp = p.startp in
  let complete desc =
    advance p;
    Pattern_complete (mkpat ~loc:(sloc p startp) desc)
  in
  let constructor name ntokens =
    for _ = 1 to ntokens do advance p done;
    Pattern_constructor (mkrhs (Lident name) (sloc p startp))
  in
  match p.token with
  | LIDENT name ->
    advance p;
    let loc = sloc p startp in
    Pattern_complete (mkpat ~loc (Ppat_var (mkrhs name loc)))
  | UNDERSCORE -> complete Ppat_any
  | HASHFALSE -> complete (Ppat_unboxed_bool false)
  | HASHTRUE -> complete (Ppat_unboxed_bool true)
  | TRUE -> constructor "true" 1
  | FALSE -> constructor "false" 1
  | UIDENT _ -> pattern_qualified p
  | LBRACKET when peek p 1 == RBRACKET -> constructor "[]" 2
  | HASHLPAREN when peek p 1 == RPAREN ->
    advance p;
    complete Ppat_unboxed_unit
  | LBRACKET | LBRACKETBAR | LBRACKETCOLON | LBRACE | HASHLBRACE | HASHLPAREN
    ->
    Pattern_complete (simple_delimited_pattern p)
  | LPAREN -> begin
      match peek p 1 with
      | RPAREN -> constructor "()" 2
      | COLONCOLON ->
        let lid = with_rhs p (fun p -> Lident (constr_extra_ident p)) in
        Pattern_constructor lid
      | MODULE -> Pattern_complete (pattern_unpack p)
      | _ when paren_operator_at p 0 ~starts_inner:starts_pattern ->
        let name = name_rhs p val_extra_ident in
        Pattern_complete (pattern_of_variable_name name)
      | _ -> Pattern_complete (pattern_parenthesized p ~modes)
    end
  | BACKQUOTE -> Pattern_variant (name_tag p)
  | HASH | HASH_SUFFIX ->
    advance p;
    let lid = with_rhs p type_longident in
    Pattern_complete (mkpat ~loc:(sloc p startp) (Ppat_type lid))
  | LBRACKETPERCENT | QUOTED_STRING_EXPR _ ->
    let ext = extension p in
    Pattern_complete (mkpat ~loc:(sloc p startp) (Ppat_extension ext))
  | _ ->
    let constant = signed_constant p in
    let desc =
      if not (accept p DOTDOT) then Ppat_constant constant
      else if starts_signed_constant p.token then
        Ppat_interval (constant, signed_constant p)
      else begin
        (* Recover as the first constant, rather than inventing the second *)
        unexpected p [a_constant];
        Ppat_constant constant
      end
    in
    Pattern_complete (mkpat ~loc:(sloc p startp) desc)

(* A constructor [A.B.C], [M.(::)], or a local open [M.(p)], [M.[p]],
   [M.{...}], [M.[||]], [M.#(...)], [M.()], [M.[]] *)
and pattern_qualified p =
  let startp = p.startp in
  let path = mod_longident_prefix p in
  let path_loc = sloc p startp in
  let local_open pat =
    Pattern_complete
      (mkpat ~loc:(sloc p startp) (Ppat_open (mkrhs path path_loc, pat)))
  in
  (* [M.()] and [M.[]], whose constructor has the location of [M.()] *)
  let open_constructor name =
    advance p;
    let name_startp = p.startp in
    advance p;
    advance p;
    let name = mkrhs (Lident name) (sloc p name_startp) in
    local_open (mkpat ~loc:(sloc p startp) (Ppat_construct (name, None)))
  in
  if p.token != DOT then Pattern_constructor (mkrhs path path_loc)
  else
    match peek p 1 with
    | LPAREN when peek p 2 == COLONCOLON ->
      let lid = dot_longident p ~startp path constr_extra_ident in
      Pattern_constructor (mkrhs lid (sloc p startp))
    | LPAREN when peek p 2 == RPAREN -> open_constructor "()"
    | LBRACKET when peek p 2 == RBRACKET -> open_constructor "[]"
    | LPAREN ->
      advance p;
      local_open (delimited p ~opening:"(" RPAREN pattern)
    | LBRACKET | LBRACKETBAR | LBRACKETCOLON | LBRACE | HASHLBRACE | HASHLPAREN
      ->
      advance p;
      local_open (simple_delimited_pattern p)
    | _ ->
      advance p;
      unexpected p [a_module_name; sym LPAREN; sym LBRACKET; sym LBRACE];
      Pattern_constructor (mkrhs path path_loc)

(* [(module M)], [(module M : S)] *)
and pattern_unpack p =
  let startp = p.startp in
  let ext_attrs, name, package =
    delimited p ~opening:"(" RPAREN (fun p ->
        expect p MODULE;
        let ext_attrs = ext_attributes p in
        let name =
          match p.token with
          | UIDENT _ | UNDERSCORE -> with_rhs p module_name
          | _ ->
            unexpected p [a_module_name];
            mkloc None (hole_loc p)
        in
        let package = if accept p COLON then Some (package_type p) else None in
        ext_attrs, name, package)
  in
  let loc = sloc p startp in
  match package with
  | None -> mkpat_attrs ~loc (Ppat_unpack name) ext_attrs
  | Some package ->
    let unpack =
      mkpat
        ~loc:(name.loc.loc_start, name.loc.loc_end)
        (Ppat_unpack name)
    in
    mkpat_attrs ~loc (Ppat_constraint (unpack, Some package, [])) ext_attrs

(* [(p)], [(p : t)], and with [modes], [pattern_with_modes_or_poly] in
   parentheses *)
and pattern_parenthesized p ~modes =
  let startp = p.startp in
  let contents =
    delimited p ~opening:"(" RPAREN (fun p ->
        if not (pattern_parenthesized_start p) then
          (* Rather than looking for a pattern further, which would find
             one that is part of something else, let the [)] be found *)
          Pattern_in_parens (pat_hole p)
        else
          let pat_startp = p.startp in
          let pat =
            expecting p
              (fun token -> token == COLON || (modes && token == AT))
              pattern
          in
          pattern_parenthesized_contents p ~modes pat_startp pat)
  in
  pattern_of_parenthesized p startp contents

(* After a [(] that doesn't start [()], [(::)], [(module ...)] or [( op )]:
   whether a pattern starts. If not, reports it, knowing that it could also
   have been [( op )]. *)
and pattern_parenthesized_start p =
  match p.token with
  | (MINUS | PLUS) when not (starts_constant (peek p 1)) ->
    advance p;
    unexpected p [a_number; sym RPAREN];
    false
  | DOLLAR ->
    unexpected p [a_pattern; an_operator; sym RPAREN]
      ~notes:
        [ note "%a is the splice operator when quotations are enabled."
            code "$" ];
    false
  | token when not (starts_pattern token) ->
    unexpected p [a_pattern; an_operator; sym RPAREN];
    false
  | _ -> true

(* What follows the pattern [pat] (which started at [pat_startp]) in
   parentheses *)
and pattern_parenthesized_contents p ~modes pat_startp pat =
  match p.token with
  | COLON when modes ->
    advance p;
    let cty, modes = poly_type_with_optional_modes p in
    if modes = [] && not (is_strictly_poly_type cty) then
      Pattern_with_type (pat, cty)
    else
      Pattern_with_modes_or_poly
        (mkpat_with_modes ~loc:(sloc p pat_startp) ~pat ~cty:(Some cty) ~modes)
  | COLON ->
    advance p;
    Pattern_with_type (pat, core_type p)
  | AT when modes ->
    let modes = at_mode_expr p in
    Pattern_with_modes_or_poly
      (mkpat_with_modes ~loc:(sloc p pat_startp) ~pat ~cty:None ~modes)
  | _ -> Pattern_in_parens pat

(* Once the [)] is consumed *)
and pattern_of_parenthesized p startp contents =
  match contents with
  | Pattern_in_parens pat -> reloc_pat ~loc:(sloc p startp) pat
  | Pattern_with_type (pat, cty) ->
    mkpat_with_modes ~loc:(sloc p startp) ~pat ~cty:(Some cty) ~modes:[]
  | Pattern_with_modes_or_poly pat -> pat

(* [simple_delimited_pattern]: records, lists, arrays and unboxed tuples. The
   current token is one of their opening brackets. *)
and simple_delimited_pattern p =
  let startp = p.startp in
  let mk desc = mkpat ~loc:(sloc p startp) desc in
  let array opening closer mut =
    let elements =
      delimited p ~opening closer (fun p ->
          if p.token == closer then []
          else semi_list p ~starts:starts_pattern pattern)
    in
    mk (Ppat_array (mut, elements))
  in
  match p.token with
  | LBRACE ->
    let fields, closed =
      delimited p ~opening:"{" RBRACE pattern_record_contents
    in
    mk (Ppat_record (fields, closed))
  | HASHLBRACE ->
    let fields, closed =
      delimited p ~opening:"#{" RBRACE pattern_record_contents
    in
    mk (Ppat_record_unboxed_product (fields, closed))
  | LBRACKET ->
    let elements, closer_startp, contents_endp =
      delimited p ~opening:"[" RBRACKET (fun p ->
          let elements = semi_list p ~starts:starts_pattern pattern in
          let closer_startp =
            if p.token == RBRACKET then Some p.startp else None
          in
          elements, closer_startp, p.prev_endp)
    in
    (* The final nil has the location of the closing bracket, or if that is
       missing, an empty location after the elements *)
    let nil_loc =
      match closer_startp with
      | Some startp -> startp, p.prev_endp
      | None -> contents_endp, contents_endp
    in
    mk (fst (mktailpat nil_loc elements))
  | LBRACKETBAR -> array "[|" BARRBRACKET Mutable
  | LBRACKETCOLON -> array "[:" COLONRBRACKET Immutable
  | _ (* HASHLPAREN *) ->
    let closed, elements =
      delimited p ~opening:"#(" RPAREN pattern_unboxed_tuple_contents
    in
    mk (Ppat_unboxed_tuple (elements, closed))

(* [record_pat_content]: fields separated or terminated by [;], possibly
   followed by [_] *)
and pattern_record_contents p =
  if not (is_ident p.token) then begin
    unexpected p [a_label];
    [], Closed
  end
  else
    let rec loop reversed =
      let field = expecting p (is_token SEMI) pattern_record_field in
      let reversed = field :: reversed in
      if accept p SEMI then
        if accept p UNDERSCORE then begin
          ignore (accept p SEMI : bool);
          List.rev reversed, Open
        end
        else if is_ident p.token then loop reversed
        else List.rev reversed, Closed
      else List.rev reversed, Closed
    in
    loop []

(* [record_pat_field]: [l], [l : t], [l = p], [l : t = p] *)
and pattern_record_field p =
  let startp = p.startp in
  let label = with_rhs p label_longident in
  let cty_startp = if p.token == COLON then p.startp else p.prev_endp in
  let cty = if accept p COLON then Some (core_type p) else None in
  if accept p EQUAL then begin
    let pat = pattern p in
    label, mkpat_with_modes ~loc:(cty_startp, p.prev_endp) ~modes:[] ~pat ~cty
  end
  else begin
    (* A pun: the label is ghost, the variable is not, unless the label is
       missing after an error *)
    let pat =
      if String.equal (Longident.last label.txt) hole_name then pat_hole p
      else pat_of_label label
    in
    make_ghost label, mkpat_with_modes ~loc:(sloc p startp) ~modes:[] ~pat ~cty
  end

(* The contents of [#( ... )]: [reversed_labeled_tuple_pattern(pattern)].

   As with Menhir, the elements are those of the last tuple at the top level,
   which must be followed by [)]. A tuple followed by an operator is an
   ordinary tuple, which is the first element of a later tuple, if any: in
   [#(a, b as c, d)], the elements are [(a, b) as c] and [d]. *)
and pattern_unboxed_tuple_contents p =
  let startp = p.startp in
  let rec loop first =
    if p.token == COMMA then begin
      let closed, elements = pattern_tuple_tail p ~exn:true [first] in
      if continues_pattern p.token then begin
        let tuple = pattern_tuple p startp closed elements in
        let left =
          pattern_ops p ~exn:true ~min:pattern_level_as ~tuples:false startp
            tuple
        in
        loop (None, left)
      end
      else closed, elements
    end
    else begin
      unexpected p [sym COMMA];
      Closed, [first]
    end
  in
  let first =
    if starts_labeled_tuple_pattern_element p.token then
      pattern_labeled_tuple_element p
    else
      ( None,
        pattern_required p ~starts:starts_pattern (fun p ->
            pattern_at p ~exn:true ~min:pattern_level_as ~tuples:false) )
  in
  loop first

(* Function parameters *)

(* [labeled_simple_pattern] *)
and labeled_simple_pattern p =
  match p.token with
  | QUESTION ->
    advance p;
    begin match p.token with
    | LPAREN ->
      let (label, pat), default =
        delimited p ~opening:"(" RPAREN (fun p ->
            let label_pat = expecting p (is_token EQUAL) label_let_pattern in
            label_pat, pattern_opt_default p)
      in
      Optional label, default, pat
    | LIDENT _ ->
      let label, pat = pattern_label_var p in
      Optional label, None, pat
    | _ ->
      unexpected p [an_identifier; sym LPAREN];
      Optional hole_name, None, pat_hole p
    end
  | OPTLABEL label ->
    advance p;
    begin match p.token with
    | LPAREN ->
      let pat, default =
        delimited p ~opening:"(" RPAREN (fun p ->
            let pat = expecting p (is_token EQUAL) let_pattern in
            pat, pattern_opt_default p)
      in
      Optional label, default, pat
    | _ -> Optional label, None, pattern_var p
    end
  | TILDE ->
    advance p;
    begin match p.token with
    | LPAREN ->
      let label, pat = delimited p ~opening:"(" RPAREN label_let_pattern in
      Labelled label, None, pat
    | LIDENT _ ->
      let label, pat = pattern_label_var p in
      Labelled label, None, pat
    | _ ->
      unexpected p [an_identifier; sym LPAREN];
      Labelled hole_name, None, pat_hole p
    end
  | LABEL label ->
    advance p;
    Labelled label, None, simple_pattern_extend_modes_or_poly p
  | _ -> Nolabel, None, simple_pattern_extend_modes_or_poly p

(* [opt_default]: [= e] *)
and pattern_opt_default p =
  if accept p EQUAL then Some (seq_expr p) else None

(* [pattern_var]: [x] or [_] *)
and pattern_var p =
  let startp = p.startp in
  match p.token with
  | LIDENT name ->
    advance p;
    let loc = sloc p startp in
    mkpat ~loc (Ppat_var (mkrhs name loc))
  | UNDERSCORE ->
    advance p;
    mkpat ~loc:(sloc p startp) Ppat_any
  | _ ->
    unexpected p [an_identifier; sym UNDERSCORE];
    pat_hole p

(* [label_var]: the label and its variable *)
and pattern_label_var p =
  let label = lident_loc p an_identifier in
  label.txt, pattern_of_variable_name label

(* [optional_poly_type_and_modes] *)
and pattern_optional_poly_type_and_modes p =
  match p.token with
  | AT -> None, at_mode_expr p
  | COLON ->
    advance p;
    let cty, modes = poly_type_with_optional_modes p in
    Some cty, modes
  | _ -> None, []

(* [label_let_pattern]: [x], [x : t], [x : t @ m], [x @ m]... *)
and label_let_pattern p =
  let startp = p.startp in
  let label, pat = pattern_label_var p in
  let cty, modes = pattern_optional_poly_type_and_modes p in
  label, mkpat_with_modes ~loc:(sloc p startp) ~pat ~cty ~modes

(* [let_pattern]: [p], [p : t], [p : t @ m], [p @ m]... *)
and let_pattern p =
  let startp = p.startp in
  let pat =
    expecting p (fun token -> token == COLON || token == AT) pattern
  in
  let cty, modes = pattern_optional_poly_type_and_modes p in
  mkpat_with_modes ~loc:(sloc p startp) ~pat ~cty ~modes

(* Let bindings *)

(* The pattern of [let_binding_body_no_punning], or the identifier of a pun:
   see [let_binding_pattern] *)
and let_binding_pattern p =
  let startp = p.startp in
  let continue_from pat =
    if continues_pattern p.token then
      Let_pattern
        (pattern_ops p ~exn:false ~min:pattern_level_as ~tuples:true startp pat)
    else Let_simple pat
  in
  match p.token with
  | LIDENT _ -> pattern_let_ident p startp
  | LPAREN when paren_operator_at p 0 ~starts_inner:starts_pattern ->
    pattern_let_ident p startp
  | LPAREN
    when is_lident (peek p 1)
         || paren_operator_at p 1 ~starts_inner:starts_pattern ->
    (* [(x @ m)], or a parenthesized pattern that begins with [x] *)
    let contents =
      delimited p ~opening:"(" RPAREN (fun p ->
          let pat_startp = p.startp in
          let name = name_rhs p val_ident in
          if p.token == AT then Either.Left (name, at_mode_expr p)
          else
            let pat =
              expecting p (is_token COLON) (fun p ->
                  pattern_ops p ~exn:true ~min:pattern_level_as ~tuples:true
                    pat_startp (pattern_of_variable_name name))
            in
            Either.Right
              (pattern_parenthesized_contents p ~modes:false pat_startp pat))
    in
    begin match contents with
    | Either.Left (name, modes) -> Let_ident (name, modes)
    | Either.Right contents ->
      continue_from (pattern_of_parenthesized p startp contents)
    end
  | EXCEPTION | EFFECT | TILDE | LABEL _ | LAZY | DEREF | ADDR | ADDR_IMM ->
    Let_pattern (pattern_no_exn p)
  | token when starts_simple_pattern token -> begin
      match pattern_head p ~modes:false with
      | Pattern_complete pat -> continue_from pat
      | head ->
        let applied = starts_pattern p.token in
        let pat = pattern_apply p startp head in
        if applied then
          Let_pattern
            (pattern_ops p ~exn:false ~min:pattern_level_as ~tuples:true
               startp pat)
        else continue_from pat
    end
  | _ ->
    unexpected p [a_pattern];
    Let_pattern (pat_hole p)

(* A [let_ident], or a pattern that begins with it *)
and pattern_let_ident p startp =
  let name = name_rhs p val_ident in
  if continues_pattern p.token then
    let var = pattern_of_variable_name name in
    Let_pattern
      (pattern_ops p ~exn:false ~min:pattern_level_as ~tuples:true startp var)
  else Let_ident (name, [])


(* Expressions *)

and seq_expr p =
  if starts_function p then begin
    let startp = p.startp in
    let e = or_function p in
    if p.token == COMMA then
      let e = function_tuple p ~startp ~tuple:true prec_below_semi e in
      fun_seq_expr_rest p ~startp e
    else e
  end
  else fun_seq_expr p

and fun_seq_expr p =
  let startp = p.startp in
  let e1 = fun_expr p in
  fun_seq_expr_rest p ~startp e1

(* The rest of a [fun_seq_expr] after its first [fun_expr], [e1]. The
   sequence [e1; e2; ...] is right-nested; it is folded without recursion, so
   that long sequences don't make the stack deep. *)
and fun_seq_expr_rest p ~startp e1 =
  (* [rev_elements]: the elements before the last one, with their start and
     the extension of the [;] after them, the last first *)
  let finish rev_elements last =
    List.fold_left
      (fun rest (startp, e, ext) ->
        let loc = sloc p startp in
        match ext with
        | None -> mkexp ~loc (Pexp_sequence (e, rest))
        | Some id -> mkexp_attrs ~loc (Pexp_sequence (e, rest)) (Some id, []))
      last rev_elements
  in
  let rec elements rev_elements ~startp e =
    if p.token != SEMI then finish rev_elements e
    else begin
      let semi_loc = current_loc p in
      advance p;
      let ext =
        if p.token == PERCENT then begin
          advance p;
          Some (attr_id p)
        end
        else None
      in
      let with_e = (startp, e, ext) :: rev_elements in
      match p.token with
      | _ when Option.is_some ext || starts_function p ->
        finish with_e (seq_expr p)
      | LET when at_item_let p ->
        (* [e;] followed by a definition: Menhir would read the definition as
           the rest of the sequence, and fail on its missing [in]. *)
        unexpected p []
          ~notes:
            [ hint ~loc:semi_loc
                "This %a may be superfluous: the %a that follows has no \
                 matching %a."
                code ";" code "let"
                code "in" ];
        finish rev_elements e
      | token when starts_expr token ->
        let startp = p.startp in
        let e' = fun_expr p in
        elements with_e ~startp e'
      | _ -> finish rev_elements e
    end
  in
  elements [] ~startp e1

and fun_expr p = expr_prec p ~allow_function:false prec_below_semi

and expr p = expr_prec p ~allow_function:true prec_lowest

(* [expr_prec p ~allow_function min] parses the last expression of a construct
   of precedence [min]: an [expr] if [allow_function], else a [fun_expr]. With
   [~tuple:false], a [,] ends the expression even if [min] is low; with
   [~strict:true], so does an operator of precedence [min]. *)
and expr_prec p ~allow_function ?(tuple = true) ?strict min =
  if starts_function p then begin
    let startp = p.startp in
    let e = or_function p in
    if (not allow_function) && p.token != COMMA then
      (* Only [stack_ function] can be there, as the head of a tuple *)
      unexpected p []
        ~notes:
          [ hint "%a must be parenthesized here." code
              "stack_ function" ];
    function_tuple p ~startp ~tuple min e
  end
  else
    let startp = p.startp in
    let left = expr_operand p in
    expr_operators p ~startp ~tuple ?strict min left

(* The operators that may follow [left], a [fun_expr] that started at
   [startp]. *)
and expr_operators p ~startp ~tuple ?(strict = false) min left =
  match p.token with
  | COMMA when tuple && prec_comma > min ->
    advance p;
    let elements = labeled_tuple_rest p [None, left] in
    let e = mkexp ~loc:(sloc p startp) (Pexp_tuple elements) in
    expr_operators p ~startp ~tuple min e
  | LBRACKETAT when prec_lbracketat > min ->
    let e = Exp.attr left (attribute p) in
    expr_operators p ~startp ~tuple min e
  | token ->
    match expr_binary_operator token with
    | Some (_, prec, assoc)
      when continues_construct ~min prec assoc && not (strict && prec = min)
      ->
      let e = expr_binary_operation p ~startp left prec assoc in
      expr_operators p ~startp ~tuple ~strict min e
    | _ -> left

(* [left op right], [op] being the current token, of precedence [prec]. A run
   of right-associative operators of the same precedence, [e1 op1 e2 op2 e3
   ...], is folded without recursion, so that long lists [e1 :: e2 :: ...]
   don't make the stack deep. *)
and expr_binary_operation p ~startp left prec assoc =
  (* The operator, as a function that builds the operation *)
  let operator () =
    let token = p.token in
    let name =
      match expr_binary_operator token with
      | Some (name, _, _) -> name
      | None -> hole_name
    in
    let op_startp = p.startp in
    advance p;
    let op_loc = sloc p op_startp in
    fun ~startp left right ->
      let loc = sloc p startp in
      match token with
      | COLONCOLON ->
        mkexp_cons ~loc op_loc
          (ghexp ~loc (Pexp_tuple [None, left; None, right]))
      | _ -> mkexp ~loc (mkinfix left (mkoperator ~loc:op_loc name) right)
  in
  match assoc with
  | Left_assoc ->
    let build = operator () in
    build ~startp left (expr_prec p ~allow_function:true prec)
  | Right_assoc ->
    (* [operands]: the left operands and operators before the current one
       ([startp], [left], [build]), the last first *)
    let rec run operands ~startp left build =
      let right_startp = p.startp in
      let is_function = starts_function p in
      let right = expr_prec p ~allow_function:true ~strict:true prec in
      if is_function then begin
        (* A [function] (whose cases end with [-> .] if an operator follows)
           is not a [fun_expr]: it can't be the left operand of the next
           operator, which applies to the current operation instead, the
           right operand of the previous one. (If the function is the head
           of a tuple, [function_tuple] already took the operators that
           apply to the tuple.) *)
        let e = build ~startp left right in
        let e = expr_operators p ~startp ~tuple:true ~strict:true prec e in
        next operands ~startp e
      end
      else next ((startp, left, build) :: operands) ~startp:right_startp right
    and next operands ~startp right =
      match expr_binary_operator p.token with
      | Some (_, prec', _) when prec' = prec ->
        let build = operator () in
        run operands ~startp right build
      | _ ->
        List.fold_left
          (fun right (startp, left, build) -> build ~startp left right)
          right operands
    in
    let build = operator () in
    run [] ~startp left build

(* A [fun_expr] that doesn't start with another [fun_expr], i.e. without the
   operators that may follow it. *)
and expr_operand p =
  let startp = p.startp in
  match p.token with
  | LET when at_item_let p ->
    (* The next definition *)
    unexpected p [an_expression];
    expr_hole p
  | LET -> (
    match peek p 1 with
    | MODULE -> expr_let_module p
    | EXCEPTION -> expr_let_exception p
    | OPEN -> expr_let_open p
    | _ -> expr_let p)
  | LETOP _ -> expr_letop p
  | MATCH -> expr_match_or_try p (fun e cases -> Pexp_match (e, cases))
  | TRY -> expr_match_or_try p (fun e cases -> Pexp_try (e, cases))
  | OVERWRITE ->
    advance p;
    let ext_attrs = ext_attributes p in
    let e1 = expecting p (is_token WITH) seq_expr in
    expect p WITH;
    let e2 = expr_prec p ~allow_function:true prec_with in
    mkexp_attrs ~loc:(sloc p startp) (Pexp_overwrite (e1, e2)) ext_attrs
  | IF -> expr_if p
  | WHILE ->
    advance p;
    let ext_attrs = ext_attributes p in
    let cond = expecting p (is_token DO) seq_expr in
    let body = do_done_expr p in
    mkexp_attrs ~loc:(sloc p startp) (Pexp_while (cond, body)) ext_attrs
  | FOR -> expr_for p
  | ASSERT ->
    advance p;
    let ext_attrs = ext_attributes p in
    let e = simple_expr p in
    mkexp_attrs ~loc:(sloc p startp) (Pexp_assert e) ext_attrs
  | LAZY ->
    advance p;
    let ext_attrs = ext_attributes p in
    let e = simple_expr p in
    mkexp_attrs ~loc:(sloc p startp) (Pexp_lazy e) ext_attrs
  | MINUS | MINUSDOT | PLUS | PLUSDOT -> expr_unary p
  | FUN -> fun_ p
  | EXCLAVE ->
    advance p;
    let kwd_loc = sloc p startp in
    let e = seq_expr p in
    mkexp_exclave ~loc:(sloc p startp) ~kwd_loc e
  | STACK ->
    advance p;
    let e =
      match p.token with
      | FUN -> fun_ p
      | _ -> expr_simple_head p ~stack:true
    in
    mkexp ~loc:(sloc p startp) (Pexp_stack e)
  | BORROW ->
    advance p;
    let e = simple_expr p in
    Exp.borrow ~loc:(loc_of p startp) e
  | LABEL _ | TILDE ->
    let elements = labeled_tuple_from_first p (labeled_tuple_element_gen p) in
    mkexp ~loc:(sloc p startp) (Pexp_tuple elements)
  | token when starts_simple_expr token -> expr_simple_head p ~stack:false
  | _ -> expr_missing p

(* Reports a missing expression, and skips tokens up to one that can start
   an expression if no enclosing construct wants them. *)
and expr_missing p =
  unexpected p [an_expression];
  resync p ~until:starts_expr;
  if starts_function p then or_function p
  else if starts_expr p.token && not (at_item_let p) then
    expr_operand p
  else expr_hole p

and expr_match_or_try p mk =
  let startp = p.startp in
  advance p;
  let ext_attrs = ext_attributes p in
  let e = expecting p (is_token WITH) seq_expr in
  expect p WITH;
  let cases = match_cases p in
  mkexp_attrs ~loc:(sloc p startp) (mk e cases) ext_attrs

(* A simple expression at the start of a [fun_expr]: it may be applied to
   arguments, assigned with [<-], or be a constructor or a variant tag applied
   to an argument. After [stack_], only the constructor application is
   possible. *)
and expr_simple_head p ~stack =
  let startp = p.startp in
  let e, kind = simple_expr_kind p in
  match kind, e.pexp_desc with
  | Simple_constructor, Pexp_construct (lid, None)
    when starts_simple_expr p.token ->
    let arg = simple_expr p in
    mkexp ~loc:(sloc p startp) (Pexp_construct (lid, Some arg))
  | _ when stack -> e
  | Simple_variant, Pexp_variant (tag, None) when starts_simple_expr p.token ->
    let arg = simple_expr p in
    mkexp ~loc:(sloc p startp) (Pexp_variant (tag, Some arg))
  | (Simple_variable build | Simple_assignable build), _
    when p.token == LESSMINUS ->
    advance p;
    build (expr_prec p ~allow_function:true prec_lessminus)
  | _ when starts_labeled_simple_expr p.token ->
    let args =
      repeat p ~starts:starts_labeled_simple_expr labeled_simple_expr
    in
    mkexp ~loc:(sloc p startp) (Pexp_apply (e, args))
  | _ -> e

and expr_unary p =
  let startp = p.startp in
  let name, mk =
    match p.token with
    | MINUS -> "-", mkuminus
    | MINUSDOT -> "-.", mkuminus
    | PLUS -> "+", mkuplus
    | _ -> "+.", mkuplus
  in
  advance p;
  let oploc = sloc p startp in
  let arg =
    if starts_function p then
      (* The production [subtractive expr %prec prec_unary_minus], with the
         function of the inlined [expr], has a precedence higher than [|]
         and [,]: a single case, not the head of a tuple. *)
      or_function p ~single_case:true
    else expr_prec p ~allow_function:true prec_unary_minus
  in
  let sloc = sloc p startp in
  let desc, attrs = mk ~sloc ~oploc name arg in
  mkexp_attrs ~loc:sloc desc (None, attrs)

and expr_if p =
  let startp = p.startp in
  advance p;
  let ext_attrs = ext_attributes p in
  let cond = expecting p (is_token THEN) seq_expr in
  expect p THEN;
  let then_ =
    expecting p (is_token ELSE) (fun p ->
        expr_prec p ~allow_function:true prec_then)
  in
  let else_ =
    if accept p ELSE then Some (expr_prec p ~allow_function:true prec_else)
    else None
  in
  mkexp_attrs ~loc:(sloc p startp)
    (Pexp_ifthenelse (cond, then_, else_))
    ext_attrs

and expr_for p =
  let startp = p.startp in
  advance p;
  let ext_attrs = ext_attributes p in
  let pat = expecting p (is_token EQUAL) pattern in
  expect p EQUAL;
  let start =
    expecting p (fun token -> token == TO || token == DOWNTO) seq_expr
  in
  let direction = direction_flag p in
  let stop = expecting p (is_token DO) seq_expr in
  let body = do_done_expr p in
  mkexp_attrs ~loc:(sloc p startp)
    (Pexp_for (pat, start, stop, direction, body))
    ext_attrs

and do_done_expr p =
  if p.token == DO then delimited p ~opening:"do" DONE seq_expr
  else begin
    unexpected p [sym DO];
    let e =
      if starts_expr p.token then expecting p (is_token DONE) seq_expr
      else expr_hole p
    in
    ignore (accept p DONE : bool);
    e
  end

(* After [e], an [or_function] expression that started at [startp]. When its
   cases end with [-> .], a [,] may follow: the function is then the first
   element of a tuple, whatever [min] is ([,] has a higher precedence than
   [function]), which may be followed by operators. *)
and function_tuple p ~startp ~tuple min e =
  if tuple && p.token == COMMA then begin
    advance p;
    let elements = labeled_tuple_rest p [None, e] in
    let e = mkexp ~loc:(sloc p startp) (Pexp_tuple elements) in
    expr_operators p ~startp ~tuple min e
  end
  else e

(* [or_function]'s second case: [function] cases, maybe with [stack_]. With
   [~single_case], they stop before a [|]. *)
and or_function ?(single_case = false) p =
  match p.token with
  | STACK ->
    let startp = p.startp in
    advance p;
    let e = function_cases_expr p ~single_case in
    mkexp ~loc:(sloc p startp) (Pexp_stack e)
  | _ -> function_cases_expr p ~single_case

and function_cases_expr p ~single_case =
  let startp = p.startp in
  advance p;
  let ext_attrs = ext_attributes p in
  let cases = match_cases_gen p ~single_case in
  function_cases_expr_of ~loc:(sloc p startp) ext_attrs cases

and function_cases_expr_of ~loc ext_attrs cases =
  (* The attributes go on the Pexp_function node, see parser.mly. *)
  let desc =
    mkfunction [] empty_body_constraint
      (Pfunction_cases (cases, make_loc loc, []))
  in
  mkexp_attrs ~loc desc ext_attrs

(* Labeled tuples *)

and labeled_tuple p =
  let startp = p.startp in
  let first =
    match p.token with
    | LABEL _ | TILDE -> labeled_tuple_element_gen p
    | _ ->
      let e = expr_prec p ~allow_function:true ~tuple:false prec_lowest in
      None, fun _ -> e
  in
  let rec from_first first =
    let elements = labeled_tuple_from_first p first in
    match p.token with
    | token when expr_binary_operator token <> None || token == LBRACKETAT ->
      (* The elements so far are a tuple, which is the left operand of an
         operator in the first element: in [#(a, ~x * b, c)], the first
         element is [(a, ~x) * b]. *)
      let e = mkexp ~loc:(sloc p startp) (Pexp_tuple elements) in
      let e = expr_operators p ~startp ~tuple:false prec_lowest e in
      from_first (None, fun _ -> e)
    | _ -> elements
  in
  from_first first

(* The elements of a tuple, after its first one. That one is given as a
   function of the end of its location: in the base cases of
   [reversed_labeled_tuple_body], [~(x : t)] ends with the second element. *)
and labeled_tuple_from_first p (label, first) =
  if accept p COMMA then begin
    let second = labeled_tuple_element p in
    let first = label, first p.prev_endp in
    if accept p COMMA then labeled_tuple_rest p [second; first]
    else [first; second]
  end
  else begin
    unexpected p [sym COMMA];
    [label, first p.prev_endp]
  end

(* The elements after a [,], given the previous ones in reverse order. *)
and labeled_tuple_rest p rev_elements =
  let rev_elements = labeled_tuple_element p :: rev_elements in
  if accept p COMMA then labeled_tuple_rest p rev_elements
  else List.rev rev_elements

and labeled_tuple_element p =
  let label, element = labeled_tuple_element_gen p in
  label, element p.prev_endp

(* A labeled tuple element, as a function of the end of its location (see
   [labeled_tuple_from_first]). *)
and labeled_tuple_element_gen p =
  let return label e = label, fun _ -> e in
  match p.token with
  | LABEL label ->
    advance p;
    return (Some label) (simple_expr p)
  | TILDE -> (
    advance p;
    match p.token with
    | LIDENT label ->
      let loc = p.startp, p.endp in
      advance p;
      return (Some label) (mkexpvar ~loc label)
    | LPAREN ->
      let startp = p.startp in
      let label, constr = paren_label_constraint p in
      ( Some label.txt,
        fun endp ->
          mkexp_type_constraint_with_modes ~loc:(startp, endp) ~modes:[]
            (label_variable label) constr )
    | _ ->
      unexpected p [a_label; sym LPAREN];
      return (Some hole_name) (expr_hole p))
  | _ -> return None (expr_prec p ~allow_function:true prec_comma)

(* [( x : t )] after a [~], at the [(]: the label and its constraint *)
and paren_label_constraint p =
  delimited p ~opening:"(" RPAREN (fun p ->
      let label = lident_loc p a_label in
      label, type_constraint p)

(* The variable of a punned label (a ghost hole after an error) *)
and label_variable label =
  let loc = label.loc.loc_start, label.loc.loc_end in
  if label.loc.loc_ghost then ghexpvar ~loc label.txt
  else mkexpvar ~loc label.txt

(* [let] and its variants *)

and expr_let p =
  let startp = p.startp in
  let lbs = expecting p (is_token IN) (let_bindings ~ext:true) in
  expect p IN;
  expr_let_body p ~startp lbs

(* After [let_bindings IN], [lbs] being the bindings of the [let] at
   [startp]. *)
and expr_let_body p ~startp lbs =
  let body = seq_expr p in
  let loc = sloc p startp in
  protect p
    ~default:(fun () ->
      expr_of_let_bindings ~loc { lbs with lbs_mutable = Immutable } body)
    (fun () -> expr_of_let_bindings ~loc lbs body)

(* A [seq_expr] that starts with [let_bindings IN] (the [let] at [startp],
   up to the [in], which was just consumed): for the structure items that
   start with a [let], which is a definition unless an [in] follows its
   bindings. The [let] may be followed by operators: in [let x = e in e1; **
   e2], the body [e1;] ends before [**]. *)
and seq_expr_after_let_in p startp lbs =
  let e = expr_let_body p ~startp lbs in
  let e = expr_operators p ~startp ~tuple:true prec_below_semi e in
  fun_seq_expr_rest p ~startp e

and expr_let_module p =
  let startp = p.startp in
  advance p;
  advance p;
  let ext_attrs = ext_attributes p in
  let name, body =
    expecting p (is_token IN) (fun p ->
        let name, modes = module_name_modal p in
        let body = module_binding_body p in
        name, maybe_pmod_constraint modes body)
  in
  expect p IN;
  let e = seq_expr p in
  mkexp_attrs ~loc:(sloc p startp) (Pexp_letmodule (name, body, e)) ext_attrs

and expr_let_exception p =
  let startp = p.startp in
  advance p;
  advance p;
  let ext_attrs = ext_attributes p in
  let ext_constr =
    expecting p (is_token IN) let_exception_declaration
  in
  expect p IN;
  let e = seq_expr p in
  mkexp_attrs ~loc:(sloc p startp)
    (Pexp_letexception (ext_constr, e))
    ext_attrs

and expr_let_open p =
  let startp = p.startp in
  advance p;
  let open_startp = p.startp in
  advance p;
  let override = override_flag p in
  let ext_attrs = ext_attributes p in
  let me = expecting p (is_token IN) module_expr in
  let od = Opn.mk me ~override ~loc:(loc_of p open_startp) in
  expect p IN;
  let e = seq_expr p in
  mkexp_attrs ~loc:(sloc p startp) (Pexp_open (od, e)) ext_attrs

and expr_letop p =
  let startp = p.startp in
  let pbop_op =
    match p.token with
    | LETOP op ->
      advance p;
      mkrhs op (sloc p startp)
    | _ -> name_hole p
  in
  let pbop_pat, pbop_exp, rev_ands =
    expecting p (is_token IN) letop_bindings
  in
  expect p IN;
  let body = seq_expr p in
  let pbop_loc = loc_of p startp in
  let let_ = { pbop_op; pbop_pat; pbop_exp; pbop_loc } in
  mkexp ~loc:(sloc p startp)
    (Pexp_letop { let_; ands = List.rev rev_ands; body })

(* Let bindings *)

and let_bindings ~ext:with_ext p =
  let startp = p.startp in
  advance p;
  let ext = if with_ext then ext p else no_ext p in
  expecting p (is_token AND) (fun p ->
      let attrs1 = attributes p in
      let lbs_mutable = mutable_flag p in
      let errors_before =
        match lbs_mutable with
        | Mutable when p.recovering -> List.length (errors p)
        | _ -> 0
      in
      let lbs_rec = rec_flag p in
      let body = let_binding_body p in
      let attrs2 = post_item_attributes p in
      let first = mklb true ~loc:(sloc p startp) body (attrs1 @ attrs2) in
      let first = let_bindings_check_pun p ext first ~post_attrs:attrs2 in
      let rec and_bindings rev_bindings =
        if p.token == AND then begin
          let lb, post_attrs = and_let_binding p in
          let lb = let_bindings_check_pun p ext lb ~post_attrs in
          and_bindings (lb :: rev_bindings)
        end
        else rev_bindings
      in
      let lbs_bindings = and_bindings [first] in
      (* [let mutable] is rejected in some places (Let_mutable_not_allowed_*
         errors): not if the bindings already had a syntax error, which must
         remain the first error. *)
      let lbs_mutable =
        match lbs_mutable with
        | Mutable when List.length (errors p) > errors_before -> Immutable
        | mutable_flag -> mutable_flag
      in
      { lbs_bindings; lbs_mutable; lbs_rec; lbs_extension = ext })

(* [addlb] of parser.mly: a punned binding [let x] needs an extension. Menhir
   reports it when the binding is reduced, i.e. at the token after it. The
   binding is then given a hole as its expression. *)
and let_bindings_check_pun p ext lb ~post_attrs =
  if lb.lb_is_pun && Option.is_none ext then begin
    (* The hint is only relevant if the binding looks complete, not if
       something else, e.g. a parameter, follows the name. *)
    let ends_binding =
      match p.token with
      | IN | AND | LBRACKETATAT | EOF | SEMISEMI | END -> true
      | token -> starts_structure_item token && starts_line p
    in
    let notes =
      if ends_binding then
        [ hint "A let binding without %a is only allowed with an extension \
                node, as in %a."
            code "=" code "let%ext x in" ]
      else []
    in
    let expected =
      if post_attrs <> [] then []
      else if ends_binding then [sym EQUAL]
      else after_parameters EQUAL
    in
    unexpected p ~notes expected;
    let pat_end = lb.lb_pattern.ppat_loc.loc_end in
    let loc =
      { Location.loc_start = pat_end; loc_end = pat_end; loc_ghost = true }
    in
    { lb with lb_expression = Exp.hole ~loc (); lb_is_pun = false }
  end
  else lb

(* The binding, and its post-item attributes *)
and and_let_binding p =
  let startp = p.startp in
  advance p;
  let attrs1 = attributes p in
  let body = let_binding_body p in
  let attrs2 = post_item_attributes p in
  mklb false ~loc:(sloc p startp) body (attrs1 @ attrs2), attrs2

and let_binding_body p =
  let poly = poly_flag p in
  let startp = p.startp in
  let binding_end f =
    expect p EQUAL;
    let e = seq_expr p in
    f e
  in
  match expecting p (is_token EQUAL) let_binding_pattern with
  | Let_ident (name, modes) ->
    let_binding_body_ident p ~poly ~startp name modes
  | Let_simple pat when p.token == AT ->
    let modes = at_mode_expr p in
    binding_end (fun e -> pat, e, None, modes, false, poly)
  | Let_simple pat when p.token == COLON ->
    advance p;
    let typ, modes =
      expecting p (is_token EQUAL) core_type_with_optional_modes
    in
    let constr = Pvc_constraint { locally_abstract_univars = []; typ } in
    binding_end (fun e -> pat, e, Some constr, modes, false, poly)
  | Let_simple pat | Let_pattern pat ->
    binding_end (fun e -> pat, e, None, [], false, poly)

(* After [let_ident_with_modes], i.e. [pat] (a variable) and [modes0]. *)
and let_binding_body_ident p ~poly ~startp name modes0 =
  let pat = pattern_of_variable_name name in
  let with_constraint constr modes1 =
    expect p EQUAL;
    let e = seq_expr p in
    pat, e, constr, modes0 @ modes1, false, poly
  in
  match p.token with
  | EQUAL ->
    let e = strict_binding_modes p modes0 in
    pat, e, None, modes0, false, poly
  | token when starts_fun_param token ->
    let e = strict_binding_modes p modes0 in
    pat, e, None, modes0, false, poly
  | COLON when peek p 1 == TYPE ->
    (* [let x : type a. t = e]: see parser.mly for the [typloc] subtlety. *)
    advance p;
    advance p;
    let newtypes = newtypes p in
    expect p DOT;
    let cty_startp = p.startp in
    let cty, cty_endp, modes1 =
      expecting p (is_token EQUAL) core_type_with_optional_modes_endpos
    in
    let pat_endp = p.prev_endp in
    expect p EQUAL;
    let e = seq_expr p in
    let loc = sloc p startp in
    let typloc = cty_startp, cty_endp in
    let exp, poly_type =
      protect p
        ~default:(fun () ->
          e, ghtyp ~loc:typloc (Ptyp_poly (newtypes, cty)))
        (fun () ->
          wrap_type_annotation ~loc ~modes:[] ~typloc newtypes cty e)
    in
    let pat =
      ghpat_with_modes ~loc:(startp, pat_endp) ~pat ~cty:(Some poly_type)
        ~modes:[]
    in
    pat, exp, None, modes0 @ modes1, false, poly
  | COLON ->
    advance p;
    let typ, modes1 =
      expecting p (is_token EQUAL) poly_type_with_optional_modes
    in
    if
      modes1 = [] && p.token == COLONGREATER
      && not (is_strictly_poly_type typ)
    then begin
      advance p;
      let coercion, modes1 =
        expecting p (is_token EQUAL) core_type_with_optional_modes
      in
      with_constraint
        (Some (Pvc_coercion { ground = Some typ; coercion }))
        modes1
    end
    else
      with_constraint
        (Some (Pvc_constraint { locally_abstract_univars = []; typ }))
        modes1
  | COLONGREATER ->
    advance p;
    let coercion, modes1 =
      expecting p (is_token EQUAL) core_type_with_optional_modes
    in
    with_constraint (Some (Pvc_coercion { ground = None; coercion })) modes1
  | AT ->
    let modes1 = at_mode_expr p in
    with_constraint None modes1
  | _ -> (
    match modes0 with
    | [] -> pat, pun_expr name, None, [], true, poly
    | _ :: _ ->
      unexpected p (after_parameters EQUAL);
      pat, expr_hole p, None, modes0, false, poly)

(* The expression of a punned binding [let x] *)
and pun_expr name =
  if name.loc.loc_ghost then Exp.hole ~loc:name.loc ()
  else ghexpvar ~loc:(name.loc.loc_start, name.loc.loc_end) name.txt

and strict_binding p = strict_binding_modes p []

and strict_binding_modes p mode_annotations =
  if accept p EQUAL then seq_expr p
  else if not (starts_fun_param p.token) then begin
    unexpected p [sym EQUAL; a_parameter];
    seq_expr p
  end
  else begin
    let startp = p.startp in
    let params, (ret_type_constraint, ret_mode_annotations) =
      expecting p (is_token EQUAL) (fun p ->
          let params = fun_params p in
          let constr =
            match p.token with
            | COLON | COLONGREATER | AT -> constraint_ p
            | _ -> None, []
          in
          params, constr)
    in
    (match ret_type_constraint, ret_mode_annotations with
     | None, [] -> expect_among p EQUAL (after_parameters EQUAL)
     | _ -> expect p EQUAL);
    let body = fun_body p in
    let constr =
      { mode_annotations; ret_type_constraint; ret_mode_annotations }
    in
    ghexp ~loc:(sloc p startp) (mkfunction params constr body)
  end

and letop_bindings p =
  let startp = p.startp in
  let pat, exp = letop_binding_body p in
  let rec ands rev_ands =
    match p.token with
    | ANDOP op ->
      let op_startp = p.startp in
      advance p;
      let pbop_op = mkrhs op (sloc p op_startp) in
      let pbop_pat, pbop_exp = letop_binding_body p in
      let pbop_loc = loc_of p startp in
      ands ({ pbop_op; pbop_pat; pbop_exp; pbop_loc } :: rev_ands)
    | _ -> rev_ands
  in
  pat, exp, ands []

and letop_binding_body p =
  let startp = p.startp in
  let with_type pat =
    advance p;
    let typ = expecting p (is_token EQUAL) core_type in
    let loc = startp, p.prev_endp in
    let pat = ghpat_with_modes ~loc ~pat ~cty:(Some typ) ~modes:[] in
    expect p EQUAL;
    pat, seq_expr p
  in
  match expecting p (is_token EQUAL) let_binding_pattern with
  | Let_ident (name, modes) -> (
    let pat = pattern_of_variable_name name in
    (match modes, List.rev modes with
     | first :: _, last :: _ ->
       let loc = first.loc.loc_start, last.loc.loc_end in
       report_semantic_error p
         (Syntaxerr.Not_expecting (make_loc loc, "mode annotations"))
     | _ -> ());
    match p.token with
    | COLON -> with_type pat
    | token when token == EQUAL || starts_fun_param token ->
      pat, strict_binding p
    | _ -> pat, pun_expr name)
  | Let_simple pat when p.token == COLON -> with_type pat
  | Let_simple pat | Let_pattern pat ->
    expect p EQUAL;
    pat, seq_expr p

(* Functions *)

and fun_ p =
  let startp = p.startp in
  advance p;
  let ext_attrs = ext_attributes p in
  let params, constr =
    expecting p (is_token MINUSGREATER) (fun p ->
        let params = fun_params p in
        params, optional_atomic_constraint_ p)
  in
  let expected =
    match params, constr with
    | _ :: _, { ret_type_constraint = None; ret_mode_annotations = []; _ } ->
      after_parameters MINUSGREATER
    | _ -> [sym MINUSGREATER]
  in
  expect_after_error p MINUSGREATER ~expected;
  let body = fun_body p in
  match params, body with
  | [], Pfunction_body e ->
    (* After an error: there is no function without parameters *)
    e
  | _ ->
    mkexp_attrs ~loc:(sloc p startp) (mkfunction params constr body) ext_attrs

and optional_atomic_constraint_ p =
  match p.token with
  | COLON ->
    advance p;
    let ty = atomic_type p in
    { ret_type_constraint = Some (Pconstraint ty);
      mode_annotations = [];
      ret_mode_annotations = [] }
  | AT ->
    let modes = at_mode_expr p in
    { ret_type_constraint = None;
      mode_annotations = [];
      ret_mode_annotations = modes }
  | _ -> empty_body_constraint

and fun_body p =
  match p.token with
  | FUNCTION -> (
    let startp = p.startp in
    advance p;
    let ((ext, attrs) as ext_attrs) = ext_attributes p in
    let cases = match_cases p in
    let loc = sloc p startp in
    match ext with
    | _ when p.token == COMMA ->
      (* [function ... -> . , e]: a tuple, see [function_tuple] *)
      let e = function_cases_expr_of ~loc ext_attrs cases in
      let e = function_tuple p ~startp ~tuple:true prec_below_semi e in
      Pfunction_body (fun_seq_expr_rest p ~startp e)
    | None -> Pfunction_cases (cases, make_loc loc, attrs)
    | Some _ ->
      (* function%foo extension nodes interrupt the arity *)
      let cases = Pfunction_cases (cases, make_loc loc, []) in
      let function_ = mkfunction [] empty_body_constraint cases in
      Pfunction_body (mkexp_attrs ~loc function_ ext_attrs))
  | _ -> Pfunction_body (fun_seq_expr p)

and fun_params p =
  if starts_fun_param p.token then
    List.concat (repeat p ~starts:starts_fun_param fun_param_as_list)
  else begin
    unexpected p [a_parameter];
    []
  end

and fun_param_as_list p =
  let startp = p.startp in
  if p.token == LPAREN && peek p 1 == TYPE then begin
    let newtypes = paren_newtypes p in
    let sloc = sloc p startp in
    (* (type a b c) is desugared to (type a) (type b) (type c), with ghost
       locations. *)
    let loc =
      match newtypes with
      | [] | [_] -> make_loc sloc
      | _ :: _ :: _ -> ghost_loc sloc
    in
    List.map
      (fun (newtype, jkind) ->
        { pparam_loc = loc; pparam_desc = Pparam_newtype (newtype, jkind) })
      newtypes
  end
  else
    let label, default, pat = labeled_simple_pattern p in
    [ { pparam_loc = loc_of p startp;
        pparam_desc = Pparam_val (label, default, pat) } ]

(* Match cases *)

and match_cases p = match_cases_gen p ~single_case:false

and match_cases_gen p ~single_case =
  expecting p (is_token BAR) (fun p ->
      ignore (accept p BAR : bool);
      if single_case then [match_case p] else separated p ~sep:BAR match_case)

and match_case p =
  let is_arrow_or_when token = token == MINUSGREATER || token == WHEN in
  let pat = expecting p is_arrow_or_when pattern in
  if not (is_arrow_or_when p.token) then begin
    unexpected p [sym MINUSGREATER; sym WHEN];
    resync p ~until:is_arrow_or_when
  end;
  match p.token with
  | WHEN ->
    advance p;
    let guard = expecting p (is_token MINUSGREATER) seq_expr in
    expect_after_error p MINUSGREATER;
    Exp.case pat ~guard (match_case_body p)
  | MINUSGREATER ->
    advance p;
    Exp.case pat (match_case_body p)
  | _ -> Exp.case pat (expr_hole p)

and match_case_body p =
  if p.token == DOT then begin
    let loc = current_loc p in
    advance p;
    Exp.unreachable ~loc ()
  end
  else seq_expr p

(* Type constraints *)

and type_constraint p =
  match p.token with
  | COLON ->
    advance p;
    let ty = core_type p in
    if accept p COLONGREATER then Pcoerce (Some ty, core_type p)
    else Pconstraint ty
  | COLONGREATER ->
    advance p;
    Pcoerce (None, core_type p)
  | _ ->
    unexpected p [sym COLON; sym COLONGREATER];
    Pconstraint (typ_hole p)

and type_constraint_with_modes p =
  match p.token with
  | COLON ->
    advance p;
    let ty, modes = core_type_with_optional_modes p in
    if modes = [] && accept p COLONGREATER then
      let ty', modes = core_type_with_optional_modes p in
      Pcoerce (Some ty, ty'), modes
    else Pconstraint ty, modes
  | COLONGREATER ->
    advance p;
    let ty, modes = core_type_with_optional_modes p in
    Pcoerce (None, ty), modes
  | _ ->
    unexpected p [sym COLON; sym COLONGREATER];
    Pconstraint (typ_hole p), []

(* [constraint_]: a type constraint and/or modes. *)
and constraint_ p =
  match p.token with
  | AT -> None, at_mode_expr p
  | _ ->
    let ty, modes = type_constraint_with_modes p in
    Some ty, modes


and simple_expr p = fst (simple_expr_kind p)


and simple_expr_kind p =
  required p [an_expression] ~starts:starts_simple_expr
    ~hole:(fun p -> expr_hole p, Simple_other)
    (fun p ->
      let startp = p.startp in
      simple_expr_postfix p startp ~hash:true (simple_expr_atom p))

(* The operand of a prefix operator *)
and simple_expr_operand p =
  required p [an_expression] ~starts:starts_simple_expr ~hole:expr_hole
    (fun p -> fst (simple_expr_atom p))

(* A simple expression without postfix forms *)
and simple_expr_atom p =
  let startp = p.startp in
  let other desc = mkexp ~loc:(sloc p startp) desc, Simple_other in
  match p.token with
  | LIDENT name ->
    advance p;
    let loc = sloc p startp in
    let assign rhs =
      mkexp ~loc:(sloc p startp) (Pexp_setvar (mkrhs name loc, rhs))
    in
    mkexp ~loc (Pexp_ident (mkrhs (Lident name) loc)), Simple_variable assign
  | UIDENT _ -> simple_expr_path p
  | token when starts_constant token ->
    let c = constant p in
    other (Pexp_constant c)
  | TRUE | FALSE ->
    let name = if p.token == TRUE then "true" else "false" in
    advance p;
    simple_constructor_expr ~loc:(sloc p startp) (Lident name)
  | HASHTRUE ->
    advance p;
    other (Pexp_unboxed_bool true)
  | HASHFALSE ->
    advance p;
    other (Pexp_unboxed_bool false)
  | BACKQUOTE ->
    let tag = name_tag p in
    mkexp ~loc:(sloc p startp) (Pexp_variant (tag, None)), Simple_variant
  | PREFIXOP _ | BANG ->
    let name = match p.token with PREFIXOP name -> name | _ -> "!" in
    advance p;
    let op = mkoperator ~loc:(sloc p startp) name in
    let arg = simple_expr_operand p in
    other (Pexp_apply (op, [Nolabel, arg]))
  | LPAREN -> simple_expr_paren p
  | LBRACE ->
    let exten, fields =
      delimited p ~opening:"{" RBRACE record_expr_content
    in
    other (Pexp_record (fields, exten))
  | HASHLBRACE ->
    let exten, fields =
      delimited p ~opening:"#{" RBRACE record_expr_content
    in
    other (Pexp_record_unboxed_product (fields, exten))
  | LBRACKET when peek p 1 == RBRACKET ->
    advance p;
    advance p;
    simple_constructor_expr ~loc:(sloc p startp) (Lident "[]")
  | LBRACKET | LBRACKETBAR | LBRACKETCOLON ->
    simple_expr_bracket p, Simple_other
  | LBRACELESS ->
    if peek p 1 == GREATERRBRACE then begin
      advance p;
      advance p;
      other (Pexp_override [])
    end
    else
      let fields =
        delimited p ~opening:"{<" GREATERRBRACE object_expr_content
      in
      other (Pexp_override fields)
  | BEGIN ->
    let ext, attrs, body =
      delimited p ~opening:"begin" END (fun p ->
        let ext = ext p in
        let attrs = attributes p in
        let body = if p.token == END then None else Some (seq_expr p) in
        ext, attrs, body)
    in
    let loc = sloc p startp in
    let e =
      match body with
      | None ->
        let unit = mkloc (Lident "()") (make_loc loc) in
        mkexp_attrs ~loc (Pexp_construct (unit, None)) (ext, attrs)
      | Some e ->
        let e' =
          mkexp_attrs ~loc e.pexp_desc (ext, attrs @ e.pexp_attributes)
        in
        (* A missing body stays a ghost hole *)
        (match e'.pexp_desc with
         | Pexp_hole when e.pexp_loc.loc_ghost ->
           { e' with pexp_loc = ghost_loc loc }
         | _ -> e')
    in
    e, Simple_other
  | NEW ->
    advance p;
    let ext_attrs = ext_attributes p in
    let lid = with_rhs p class_longident in
    mkexp_attrs ~loc:(sloc p startp) (Pexp_new lid) ext_attrs, Simple_other
  | OBJECT ->
    let ext_attrs, body =
      delimited p ~opening:"object" END (fun p ->
        let ext_attrs = ext_attributes p in
        ext_attrs, class_structure p)
    in
    mkexp_attrs ~loc:(sloc p startp) (Pexp_object body) ext_attrs, Simple_other
  | HASHLPAREN ->
    if peek p 1 == RPAREN then begin
      advance p;
      advance p;
      other Pexp_unboxed_unit
    end
    else
      let elements = delimited p ~opening:"#(" RPAREN labeled_tuple in
      other (Pexp_unboxed_tuple elements)
  | token when starts_extension token ->
    let ext = extension p in
    other (Pexp_extension ext)
  | DOLLAR ->
    advance p;
    let e = simple_expr_spliceable p in
    other (Pexp_splice e)
  | LESSLBRACKET ->
    let e = delimited p ~opening:"<[" RBRACKETGREATER seq_expr in
    other (Pexp_quote e)
  | UNDERSCORE ->
    advance p;
    other Pexp_hole
  | METAOCAML_ESCAPE ->
    advance p;
    let e = simple_expr_operand p in
    other (pexp_extension ~id:(mknoloc "metaocaml.escape") e)
  | METAOCAML_BRACKET_OPEN ->
    let e =
      delimited p ~opening:".<" METAOCAML_BRACKET_CLOSE seq_expr
    in
    other (pexp_extension ~id:(mknoloc "metaocaml.bracket") e)
  | _ ->
    unexpected p [an_expression];
    expr_hole p, Simple_other

(* The postfix forms that follow the simple expression [current], which
   started at [startp]. Without [hash], method calls and [HASHOP]s are left
   to the caller. *)
and simple_expr_postfix p startp ~hash ((e, _) as current) =
  let continue next = simple_expr_postfix p startp ~hash next in
  match p.token with
  | DOT -> continue (simple_expr_dot p startp e)
  | DOTOP op -> continue (simple_expr_user_indexop p startp e None op)
  | DOTHASH ->
    advance p;
    let label = with_rhs p label_longident in
    continue
      (mkexp ~loc:(sloc p startp) (Pexp_unboxed_field (e, label)),
       Simple_other)
  | (HASH | HASH_SUFFIX) when hash ->
    advance p;
    let label = lident_loc p a_method_name in
    continue (mkexp ~loc:(sloc p startp) (Pexp_send (e, label)), Simple_other)
  | HASHOP op when hash ->
    let op_startp = p.startp in
    advance p;
    let op = mkoperator ~loc:(sloc p op_startp) op in
    let arg =
      required p [an_expression] ~starts:starts_simple_expr ~hole:expr_hole
        (fun p ->
          let startp = p.startp in
          fst (simple_expr_postfix p startp ~hash:false (simple_expr_atom p)))
    in
    continue (mkexp ~loc:(sloc p startp) (mkinfix e op arg), Simple_other)
  | _ -> current

(* [e.l], [e.(i)], [e.M.%(i)]..., at the [.] *)
and simple_expr_dot p startp e =
  advance p;
  match p.token with
  | LPAREN | LBRACE | LBRACKET -> simple_expr_builtin_indexop p startp e
  | LIDENT name ->
    let label_startp = p.startp in
    advance p;
    simple_expr_field p startp e (mkrhs (Lident name) (sloc p label_startp))
  | UIDENT _ ->
    let label_startp = p.startp in
    let path = mod_longident_prefix p in
    begin match p.token with
    | DOTOP op -> simple_expr_user_indexop p startp e (Some path) op
    | DOT ->
      (* On an error, [e.M._], for completion *)
      let lid =
        dot_longident p ~startp:label_startp path (fun p ->
          lident p a_field_name)
      in
      simple_expr_field p startp e (mkrhs lid (sloc p label_startp))
    | _ ->
      unexpected p [sym DOT];
      e, Simple_other
    end
  | _ ->
    (* [e.] followed by something wrong: [e._], for completion *)
    unexpected p (a_field_name :: an_index_bracket);
    simple_expr_field p startp e (lid_hole p)

and simple_expr_field p startp e label =
  let assign rhs =
    mkexp ~loc:(sloc p startp) (Pexp_setfield (e, label, rhs))
  in
  mkexp ~loc:(sloc p startp) (Pexp_field (e, label)), Simple_assignable assign

(* [e.(i)], [e.[i]], [e.{i}], at the opening bracket *)
and simple_expr_builtin_indexop p startp e =
  let paren, opening, closer = index_bracket p.token in
  let index = delimited p ~opening closer seq_expr in
  let build set =
    mk_indexop_expr builtin_indexing_operators ~loc:(sloc p startp)
      (e, (), paren, index, set)
  in
  let assign rhs =
    protect p
      ~default:(fun () -> Exp.hole ~loc:(ghost_loc (sloc p startp)) ())
      (fun () -> build (Some rhs))
  in
  build None, Simple_assignable assign

(* [e.%(i)], [e.M.%[i]]..., at the [DOTOP] *)
and simple_expr_user_indexop p startp e path op =
  advance p;
  if is_index_bracket p.token then begin
    let paren, opening, closer = index_bracket p.token in
    let index = delimited p ~opening closer expr_semi_list in
    let build set =
      mk_indexop_expr user_indexing_operators ~loc:(sloc p startp)
        (e, (path, op), paren, index, set)
    in
    build None, Simple_assignable (fun rhs -> build (Some rhs))
  end
  else begin
    unexpected p an_index_bracket;
    e, Simple_other
  end

(* What starts with a [(] *)
and simple_expr_paren p =
  let startp = p.startp in
  match peek p 1 with
  | RPAREN ->
    advance p;
    advance p;
    simple_constructor_expr ~loc:(sloc p startp) (Lident "()")
  | COLONCOLON ->
    advance p;
    advance p;
    expect p RPAREN;
    simple_constructor_expr ~loc:(sloc p startp) (Lident "::")
  | MODULE ->
    let ext_attrs, me, package_type =
      delimited p ~opening:"(" RPAREN (fun p ->
        advance p;
        let ext_attrs = ext_attributes p in
        let me = expecting p (is_token COLON) module_expr in
        let package_type =
          if accept p COLON then Some (package_type_ p) else None
        in
        ext_attrs, me, package_type)
    in
    ( mkexp_attrs ~loc:(sloc p startp) (Pexp_pack (me, package_type))
        ext_attrs,
      Simple_other )
  | DOT ->
    let access, unboxed_accesses =
      delimited p ~opening:"(" RPAREN (fun p ->
        let access = block_access p in
        let unboxed_accesses =
          repeat p ~starts:(is_token DOTHASH) (fun p ->
            advance p;
            Uaccess_unboxed_field (with_rhs p label_longident))
        in
        access, unboxed_accesses)
    in
    ( mkexp ~loc:(sloc p startp) (Pexp_idx (access, unboxed_accesses)),
      Simple_other )
  | _ when paren_names_operator p 0 ->
    let lid = with_rhs p val_longident in
    mkexp ~loc:(sloc p startp) (Pexp_ident lid), Simple_other
  | _ -> simple_expr_parenthesized p ~unit:true, Simple_other

(* [(e)], [(e : t)], [(e :> t)], [(e : t :> t)], [(e : t @ m)], [(e : @ m)].
   With [unit], [()] would have been possible too. *)
and simple_expr_parenthesized p ~unit =
  let startp = p.startp in
  let e, constr =
    delimited p ~opening:"(" RPAREN (fun p ->
      let e =
        expecting p
          (fun token -> token == COLON || token == COLONGREATER)
          (paren_seq_expr ~unit)
      in
      match p.token with
      | COLON | COLONGREATER -> e, Some (opt_type_constraint_with_modes p)
      | _ -> e, None)
  in
  let loc = sloc p startp in
  match constr with
  | None -> reloc_exp ~loc e
  | Some (constr, modes) ->
    protect p ~default:(fun () -> e) (fun () ->
      mkexp_opt_type_constraint_with_modes ~loc ~modes e constr)

(* The [seq_expr] after a [(] that doesn't start an operator name: since one
   could have been there, the errors mention it. An operator that can start an
   expression ([-], [!], [let*]...) but isn't followed by its operand was meant
   as an operator name: it is reported as such, and taken as an identifier. *)
and paren_seq_expr ~unit p =
  let token = p.token in
  let operand_starts, operand =
    match token with
    | LETOP _ -> starts_pattern, a_pattern
    | BANG | PREFIXOP _ -> starts_simple_expr, an_expression
    | _ -> starts_expr, an_expression
  in
  if starts_operator token && starts_expr token
     && not (operand_starts (peek p 1))
  then begin
    let startp = p.startp in
    let name = operator p in
    unexpected p [operand; sym RPAREN];
    let loc = sloc p startp in
    mkexp ~loc (Pexp_ident (mkrhs (Lident name) loc))
  end
  else begin
    if not (starts_expr token) then
      unexpected p
        (an_expression :: an_operator :: (if unit then [sym RPAREN] else []));
    seq_expr p
  end

(* At a [:] or a [:>] *)
and opt_type_constraint_with_modes p =
  match p.token with
  | COLON ->
    advance p;
    if p.token == AT then None, at_mode_expr p
    else begin
      let ty, modes =
        expecting p (is_token COLONGREATER) core_type_with_optional_modes
      in
      match p.token, modes with
      | COLONGREATER, [] ->
        advance p;
        let ty', modes = core_type_with_optional_modes p in
        Some (Pcoerce (Some ty, ty')), modes
      | _ -> Some (Pconstraint ty), modes
    end
  | _ ->
    expect p COLONGREATER;
    let ty, modes = core_type_with_optional_modes p in
    Some (Pcoerce (None, ty)), modes

(* [(.l ...)] and [(.idx_imm(e) ...)], after the [(] *)
and block_access p =
  advance p;
  match p.token, peek p 1 with
  | (LIDENT name | UIDENT name), LPAREN ->
    advance p;
    let paren_loc = make_loc (p.startp, p.endp) in
    let index = delimited p ~opening:"(" RPAREN seq_expr in
    begin match name with
    | "idx_imm" -> Baccess_block (Immutable_access, index)
    | "idx_mut" -> Baccess_block (Mutable_access, index)
    | "idx_atomic" -> Baccess_block (Atomic_access, index)
    | _ ->
      report_semantic_error p (Block_access_bad_paren paren_loc);
      Baccess_block (Mutable_access, index)
    end
  | (LIDENT _ | UIDENT _), _ -> Baccess_field (with_rhs p label_longident)
  | _ ->
    unexpected p [a_field_name];
    Baccess_field (lid_hole p)

(* What starts with a module path: [M.x], [M.C], [M.(e)]... *)
and simple_expr_path p =
  let startp = p.startp in
  let path = mod_longident_prefix p in
  let path_loc = sloc p startp in
  let ident final kind =
    let lid = dot_longident p ~startp path final in
    let loc = sloc p startp in
    mkexp ~loc (Pexp_ident (mkrhs lid loc)), kind
  in
  if p.token == DOT then begin
    match peek p 1 with
    | LIDENT _ -> ident val_ident Simple_value_path
    | LPAREN when paren_coloncolon_at p 1 ->
      let lid = dot_longident p ~startp path constr_extra_ident in
      simple_constructor_expr ~loc:(sloc p startp) lid
    | LPAREN when paren_names_operator p 1 -> ident val_extra_ident Simple_other
    | LPAREN | LBRACE | LBRACKET | LBRACKETBAR | LBRACKETCOLON | LBRACELESS ->
      advance p;
      simple_expr_local_open p startp path path_loc
    | _ ->
      (* [M.] followed by something wrong: [M._], for completion *)
      ident val_ident Simple_other
  end
  else simple_constructor_expr ~loc:path_loc path

(* [M.(e)], [M.{r}], [M.[l]], [M.[|a|]], [M.{< o >}]..., at the bracket *)
and simple_expr_local_open p startp path path_loc =
  let bracket_startp = p.startp in
  let opened e = expr_local_open ~loc:(sloc p startp) path path_loc e in
  match p.token with
  | LPAREN ->
    begin match peek p 1 with
    | RPAREN ->
      advance p;
      advance p;
      let loc = sloc p bracket_startp in
      opened (mkexp ~loc (Pexp_construct (mkrhs (Lident "()") loc, None)))
    | MODULE ->
      let ext_attrs, me, package_type =
        delimited p ~opening:"(" RPAREN (fun p ->
          advance p;
          let ext_attrs = ext_attributes p in
          let me = expecting p (is_token COLON) module_expr in
          expect p COLON;
          ext_attrs, me, package_type_ p)
      in
      opened
        (mkexp_attrs ~loc:(sloc p bracket_startp)
           (Pexp_pack (me, Some package_type)) ext_attrs)
    | _ ->
      opened (delimited p ~opening:"(" RPAREN (paren_seq_expr ~unit:true))
    end
  | LBRACE ->
    let exten, fields = delimited p ~opening:"{" RBRACE record_expr_content in
    opened
      (mkexp ~loc:(sloc p bracket_startp) (Pexp_record (fields, exten)))
  | LBRACKET when peek p 1 == RBRACKET ->
    advance p;
    advance p;
    let loc = sloc p bracket_startp in
    opened (mkexp ~loc (Pexp_construct (mkrhs (Lident "[]") loc, None)))
  | LBRACELESS ->
    let fields =
      delimited p ~opening:"{<" GREATERRBRACE object_expr_content
    in
    opened (mkexp ~loc:(sloc p startp) (Pexp_override fields))
  | _ -> opened (simple_expr_bracket p)

(* A list, an array or a comprehension, at its opening bracket (not [[]]) *)
and simple_expr_bracket p =
  let startp = p.startp in
  let opening, closer, mut =
    match p.token with
    | LBRACKET -> "[", RBRACKET, None
    | LBRACKETBAR -> "[|", BARRBRACKET, Some Mutable
    | _ -> "[:", COLONRBRACKET, Some Immutable
  in
  let contents =
    if Option.is_some mut && peek p 1 == closer then begin
      advance p;
      advance p;
      Bracket_elements ([], None)
    end
    else delimited p ~opening closer (bracket_contents ~closer)
  in
  let loc = sloc p startp in
  match contents, mut with
  | Bracket_elements (elements, closer_startp), None ->
    (* The [[]] at the end is located at the closing bracket, or at the end
       of the list if it is missing *)
    let nil_loc =
      Option.value closer_startp ~default:p.prev_endp, p.prev_endp
    in
    mkexp ~loc (fst (mktailexp nil_loc elements))
  | Bracket_elements (elements, _), Some mut ->
    mkexp ~loc (Pexp_array (mut, elements))
  | Bracket_comprehension c, None ->
    mkexp ~loc (Pexp_comprehension (Pcomp_list_comprehension c))
  | Bracket_comprehension c, Some mut ->
    mkexp ~loc (Pexp_comprehension (Pcomp_array_comprehension (mut, c)))

and bracket_contents ~closer p =
  let first =
    expecting p
      (fun token -> token == SEMI || starts_comprehension_clause token)
      expr_semi_list_element
  in
  if starts_comprehension_clause p.token then
    let clauses =
      repeat p ~starts:starts_comprehension_clause comprehension_clause
    in
    Bracket_comprehension { pcomp_body = first; pcomp_clauses = clauses }
  else
    let rest = semi_list_after_first p ~starts:starts_expr expr in
    let closer_startp = if p.token == closer then Some p.startp else None in
    Bracket_elements (first :: rest, closer_startp)

(* [separated_or_terminated_nonempty_list(SEMI, expr)] *)
and expr_semi_list p = semi_list p ~starts:starts_expr expr_semi_list_element

and expr_semi_list_element p =
  required p [an_expression] ~starts:starts_expr ~hole:expr_hole expr

and comprehension_clause p =
  let ends token = starts_comprehension_clause token || token == AND in
  match p.token with
  | FOR ->
    advance p;
    Pcomp_for
      (separated p ~sep:AND (fun p ->
         expecting p ends comprehension_clause_binding))
  | _ ->
    expect p WHEN;
    Pcomp_when (expecting p starts_comprehension_clause expr)

and comprehension_clause_binding p =
  let attrs = attributes p in
  let pat =
    expecting p (fun token -> token == EQUAL || token == IN) pattern
  in
  let iterator =
    match p.token with
    | EQUAL ->
      advance p;
      let start =
        expecting p (fun token -> token == TO || token == DOWNTO) expr
      in
      let direction = direction_flag p in
      let stop = expr p in
      Pcomp_range { start; stop; direction }
    | IN ->
      advance p;
      Pcomp_in (expr p)
    | _ ->
      unexpected p [sym EQUAL; sym IN];
      Pcomp_in (expr_hole p)
  in
  { pcomp_cb_pattern = pat;
    pcomp_cb_iterator = iterator;
    pcomp_cb_attributes = attrs }

(* [record_expr_content], inside the braces: [e with l = e; ...] or
   [l = e; ...]. A field label is also a simple expression, so we parse a
   simple expression first and see whether it is followed by [with]. *)
and record_expr_content p =
  if starts_simple_expr p.token then begin
    let startp = p.startp in
    let e, kind = expecting p (is_token WITH) simple_expr_kind in
    match p.token, kind, e.pexp_desc with
    | WITH, _, _ ->
      advance p;
      Some e, record_expr_fields p
    | _, (Simple_variable _ | Simple_value_path), Pexp_ident label ->
      let first = record_expr_field_rest p startp label ~first:true in
      None, first :: semi_list_after_first p ~starts:is_ident record_expr_field
    | _ ->
      unexpected p [sym DOT; sym WITH];
      if accept p WITH then Some e, record_expr_fields p
      else
        Some e, semi_list_after_first p ~starts:is_ident record_expr_field
  end
  else None, record_expr_fields p

and record_expr_fields p =
  semi_list p ~starts:is_ident (fun p ->
    required p [a_label] ~starts:is_ident
      ~hole:(fun p -> lid_hole p, expr_hole p)
      record_expr_field)

and record_expr_field p =
  let startp = p.startp in
  let label = with_rhs p label_longident in
  record_expr_field_rest p startp label ~first:false

(* The rest of a field after its label, which started at [startp]. After the
   [first] label, [with] would have been possible too. *)
and record_expr_field_rest p startp label ~first =
  expecting p (is_token SEMI) (fun p ->
    let constr_startp = p.startp in
    let constr =
      match p.token with
      | COLON | COLONGREATER ->
        Some (expecting p (is_token EQUAL) type_constraint)
      | _ -> None
    in
    if accept p EQUAL then begin
      let e = expr p in
      ( label,
        mkexp_opt_type_constraint_with_modes ~loc:(constr_startp, p.prev_endp)
          ~modes:[] e constr )
    end
    else begin
      (* A pun *)
      if not (p.token == SEMI || wanted p) then begin
        let others = [sym EQUAL; sym SEMI; sym RBRACE] in
        let colons = [sym COLON; sym COLONGREATER] in
        unexpected p
          (match constr, first with
           | Some _, _ -> others
           | None, false -> others @ colons
           | None, true -> others @ colons @ [sym WITH]);
        resync p ~until:(is_token SEMI)
      end;
      let value = exp_of_longident label in
      let value =
        (* After an error, the label may end with a hole *)
        if Longident.last label.txt = hole_name then
          { value with pexp_loc = Location.ghostify value.pexp_loc }
        else value
      in
      ( make_ghost label,
        mkexp_opt_type_constraint_with_modes ~loc:(sloc p startp) ~modes:[]
          value constr )
    end)

(* [object_expr_content], inside [{< >}] *)
and object_expr_content p = semi_list p ~starts:is_lident object_expr_field

and object_expr_field p =
  let label = lident_loc p a_label in
  if accept p EQUAL then label, expr p
  else begin
    (* A pun *)
    if not (p.token == SEMI || wanted p) then begin
      unexpected p [sym EQUAL; sym SEMI; sym GREATERRBRACE];
      resync p ~until:(is_token SEMI)
    end;
    make_ghost label, exp_of_label label
  end

(* [spliceable_expr], after the [$] *)
and simple_expr_spliceable p =
  let startp = p.startp in
  match p.token with
  | LESSLBRACKET ->
    let e = delimited p ~opening:"<[" RBRACKETGREATER seq_expr in
    mkexp ~loc:(sloc p startp) (Pexp_quote e)
  | LPAREN when not (paren_names_operator p 0) ->
    simple_expr_parenthesized p ~unit:false
  | LIDENT _ | UIDENT _ | LPAREN ->
    let lid = with_rhs p val_longident in
    mkexp ~loc:(sloc p startp) (Pexp_ident lid)
  | _ ->
    report p (Unspliceable (current_loc p));
    if starts_simple_expr p.token then fst (simple_expr_atom p)
    else expr_hole p

and labeled_simple_expr p =
  match p.token with
  | LABEL label ->
    advance p;
    Labelled label, simple_expr p
  | OPTLABEL label ->
    advance p;
    Optional label, simple_expr p
  | TILDE ->
    advance p;
    begin match p.token with
    | LPAREN ->
      let startp = p.startp in
      let label, constr = paren_label_constraint p in
      let var =
        let loc = label.loc.loc_start, label.loc.loc_end in
        if label.loc.loc_ghost then ghexpvar ~loc label.txt
        else mkexpvar ~loc label.txt
      in
      ( Labelled label.txt,
        mkexp_type_constraint_with_modes ~loc:(sloc p startp) ~modes:[] var
          constr )
    | _ -> labeled_simple_expr_pun p (fun label -> Labelled label)
    end
  | QUESTION ->
    advance p;
    labeled_simple_expr_pun p (fun label -> Optional label)
  | _ -> Nolabel, simple_expr p

(* [~x], [~_], [?x], [?_], after the [~] or the [?] *)
and labeled_simple_expr_pun p make_label =
  let startp = p.startp in
  match p.token with
  | LIDENT label ->
    advance p;
    make_label label, mkexpvar ~loc:(sloc p startp) label
  | UNDERSCORE ->
    advance p;
    make_label "_", mkexp ~loc:(sloc p startp) Pexp_hole
  | _ ->
    unexpected p [a_label];
    make_label hole_name, expr_hole p

(* Entry points *)

let parse_module_type p = at_eof module_type p
let parse_module_expr p = at_eof module_expr p
let parse_core_type p = at_eof core_type p
let parse_expression p = at_eof seq_expr p
let parse_pattern p = at_eof pattern p
let parse_mty_longident p =
  at_eof ~continuations:[DOT; LPAREN] mty_longident p
let parse_val_longident p = at_eof val_longident p
let parse_constr_longident p =
  at_eof ~continuations:[DOT] constr_longident p
let parse_mod_ext_longident p =
  at_eof ~continuations:[DOT; LPAREN] mod_ext_longident p
let parse_mod_longident p = at_eof ~continuations:[DOT] mod_longident p
let parse_any_longident p =
  at_eof ~continuations:[DOT; LPAREN] any_longident p
let parse_unprefixed_compilation_unit p =
  at_eof ~continuations:[LBRACKET] unprefixed_compilation_unit p

let strict ?phrase entry next_token lexbuf =
  entry (create ?phrase ~recovering:false next_token lexbuf)

let recovering ?phrase entry next_token lexbuf =
  let p = create ?phrase ~recovering:true next_token lexbuf in
  let x = entry p in
  x, errors p

module Recovering = struct
  let implementation = recovering implementation
  let interface = recovering interface
  let toplevel_phrase = recovering ~phrase:true toplevel_phrase
  let use_file = recovering use_file
  let parse_module_type = recovering parse_module_type
  let parse_module_expr = recovering parse_module_expr
  let parse_core_type = recovering parse_core_type
  let parse_expression = recovering parse_expression
  let parse_pattern = recovering parse_pattern
  let parse_constr_longident = recovering parse_constr_longident
  let parse_val_longident = recovering parse_val_longident
  let parse_mty_longident = recovering parse_mty_longident
  let parse_mod_ext_longident = recovering parse_mod_ext_longident
  let parse_mod_longident = recovering parse_mod_longident
  let parse_any_longident = recovering parse_any_longident
  let parse_unprefixed_compilation_unit =
    recovering parse_unprefixed_compilation_unit
end

let implementation = strict implementation
let interface = strict interface
let toplevel_phrase = strict ~phrase:true toplevel_phrase
let use_file = strict use_file
let parse_module_type = strict parse_module_type
let parse_module_expr = strict parse_module_expr
let parse_core_type = strict parse_core_type
let parse_expression = strict parse_expression
let parse_pattern = strict parse_pattern
let parse_constr_longident = strict parse_constr_longident
let parse_val_longident = strict parse_val_longident
let parse_mty_longident = strict parse_mty_longident
let parse_mod_ext_longident = strict parse_mod_ext_longident
let parse_mod_longident = strict parse_mod_longident
let parse_any_longident = strict parse_any_longident
let parse_unprefixed_compilation_unit =
  strict parse_unprefixed_compilation_unit
