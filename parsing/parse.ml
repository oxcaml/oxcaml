(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*             Xavier Leroy, projet Cristal, INRIA Rocquencourt           *)
(*                                                                        *)
(*   Copyright 1996 Institut National de Recherche en Informatique et     *)
(*     en Automatique.                                                    *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

(* Entry points in the parser *)

(* Skip tokens to the end of the phrase *)

let last_token = ref Parser.EOF

(* The last error of the lexer. After a syntax error, the parser may have read
   ahead to choose its message, up to a token that the lexer failed to read: the
   Menhir parser didn't, and [skip_phrase] would have met the error. *)
let lexer_error = ref None

let token lexbuf =
  match Lexer.token lexbuf with
  | token ->
      last_token := token;
      token
  | exception ((Stack_overflow | Out_of_memory | Sys.Break) as exn) -> raise exn
  | exception exn ->
      lexer_error := Some exn;
      raise exn

let rec skip_phrase lexbuf =
  match token lexbuf with
  | Parser.SEMISEMI | Parser.EOF -> ()
  | _ -> skip_phrase lexbuf
  | exception (Lexer.Error (Lexer.Unterminated_comment _, _)
              | Lexer.Error (Lexer.Unterminated_string, _)
              | Lexer.Error (Lexer.Reserved_sequence _, _)
              | Lexer.Error (Lexer.Unterminated_string_in_comment _, _)
              | Lexer.Error (Lexer.Illegal_character _, _)) ->
      skip_phrase lexbuf

let maybe_skip_phrase lexbuf =
  match !lexer_error with
  | Some exn ->
      (* What [skip_phrase] would have done on reaching the error *)
      lexer_error := None;
      (match exn with
       | Lexer.Error (Lexer.Unterminated_comment _, _)
       | Lexer.Error (Lexer.Unterminated_string, _)
       | Lexer.Error (Lexer.Reserved_sequence _, _)
       | Lexer.Error (Lexer.Unterminated_string_in_comment _, _)
       | Lexer.Error (Lexer.Illegal_character _, _) -> skip_phrase lexbuf
       | _ -> raise exn)
  | None ->
      match !last_token with
      | Parser.SEMISEMI | Parser.EOF -> ()
      | _ -> skip_phrase lexbuf

type 'a parser =
  (Lexing.lexbuf -> Parser.token) -> Lexing.lexbuf -> 'a

let init () =
  Docstrings.init ();
  let keyword_edition =
    Clflags.(Option.map parse_keyword_edition !keyword_edition)
  in
  Lexer.init ?keyword_edition ()

let wrap (parser : 'a parser) lexbuf : 'a =
  lexer_error := None;
  try
    init ();
    let ast = parser token lexbuf in
    Docstrings.warn_bad_docstrings ();
    last_token := Parser.EOF;
    ast
  with
  | Lexer.Error(Lexer.Illegal_character _, _) as err
    when !Location.input_name = "//toplevel//"->
      skip_phrase lexbuf;
      raise err
  | Syntaxerr.Error _ as err
    when !Location.input_name = "//toplevel//" ->
      maybe_skip_phrase lexbuf;
      raise err

let implementation = wrap Parser.implementation
and interface = wrap Parser.interface
and toplevel_phrase = wrap Parser.toplevel_phrase
and use_file = wrap Parser.use_file
and core_type = wrap Parser.parse_core_type
and expression = wrap Parser.parse_expression
and pattern = wrap Parser.parse_pattern
let module_type = wrap Parser.parse_module_type
let module_expr = wrap Parser.parse_module_expr

let longident = wrap Parser.parse_any_longident
let val_ident = wrap Parser.parse_val_longident
let constr_ident= wrap Parser.parse_constr_longident
let extended_module_path = wrap Parser.parse_mod_ext_longident
let simple_module_path = wrap Parser.parse_mod_longident
let type_ident = wrap Parser.parse_mty_longident
let unprefixed_compilation_unit =
  wrap Parser.parse_unprefixed_compilation_unit

module Recovering = struct
  let wrap parser lexbuf =
    lexer_error := None;
    init ();
    let ast, errors = parser token lexbuf in
    Docstrings.warn_bad_docstrings ();
    last_token := Parser.EOF;
    ast, errors

  let implementation = wrap Parser.Recovering.implementation
  let interface = wrap Parser.Recovering.interface
  let toplevel_phrase = wrap Parser.Recovering.toplevel_phrase
  let use_file = wrap Parser.Recovering.use_file
  let core_type = wrap Parser.Recovering.parse_core_type
  let expression = wrap Parser.Recovering.parse_expression
  let pattern = wrap Parser.Recovering.parse_pattern
  let module_type = wrap Parser.Recovering.parse_module_type
  let module_expr = wrap Parser.Recovering.parse_module_expr
  let longident = wrap Parser.Recovering.parse_any_longident
  let val_ident = wrap Parser.Recovering.parse_val_longident
  let constr_ident = wrap Parser.Recovering.parse_constr_longident
  let extended_module_path = wrap Parser.Recovering.parse_mod_ext_longident
  let simple_module_path = wrap Parser.Recovering.parse_mod_longident
  let type_ident = wrap Parser.Recovering.parse_mty_longident
  let unprefixed_compilation_unit =
    wrap Parser.Recovering.parse_unprefixed_compilation_unit
end

(* Error reporting for Syntaxerr *)
(* The code has been moved here so that one can reuse Pprintast.tyvar *)

module Style = Misc.Style

(* Symbols are quoted, since punctuation is hard to read in a sentence. The
   quote symbol itself is quoted with backquotes. *)
let pp_symbol ppf s =
  if String.contains s '\'' then
    Format_doc.fprintf ppf "`%a`" Style.inline_code s
  else Format_doc.fprintf ppf "'%a'" Style.inline_code s

let pp_found ppf : Syntaxerr.found -> unit = function
  | End_of_input -> Format_doc.fprintf ppf "end of input"
  | Found { category = ""; text } -> pp_symbol ppf text
  | Found { category; text } ->
      Format_doc.fprintf ppf "%s %a" category Style.inline_code text

let pp_expected ppf : Syntaxerr.expected -> unit = function
  | Construct s -> Format_doc.pp_print_string ppf s
  | Symbol s -> pp_symbol ppf s

let rec pp_alternatives ppf = function
  | [] -> ()
  | [x] -> pp_expected ppf x
  | [x; y] -> Format_doc.fprintf ppf "%a or %a" pp_expected x pp_expected y
  | x :: rest ->
      Format_doc.fprintf ppf "%a, %a" pp_expected x pp_alternatives rest

let prepare_error err =
  let open Syntaxerr in
  match err with
  | Unclosed(opening_loc, opening, closing_loc, closing) ->
      Location.errorf
        ~loc:closing_loc
        "Syntax error: %a expected" Style.inline_code closing
        ~sub:[
          Location.msg ~loc:opening_loc
            "This %a might be unmatched" Style.inline_code opening
        ]

  | Expecting (loc, nonterm) ->
      Location.errorf ~loc "Syntax error: %a expected."
        Style.inline_code nonterm
  | Not_expecting (loc, nonterm) ->
      Location.errorf ~loc "Syntax error: %a not expected."
        Style.inline_code nonterm
  | Applicative_path loc ->
      Location.errorf ~loc
        "Syntax error: applicative paths of the form %a \
         are not supported when the option %a is set."
        Style.inline_code "F(X).t"
        Style.inline_code "-no-app-func"
  | Variable_in_scope (loc, var) ->
      Location.errorf ~loc
        "In this scoped type, variable %a \
         is reserved for the local type %a."
        (Style.as_inline_code Pprintast.Doc.tyvar) var
        Style.inline_code var
  | Other loc ->
      Location.errorf ~loc "Syntax error"
  | Ill_formed_ast (loc, s) ->
      Location.errorf ~loc
        "broken invariant in parsetree: %s" s
  | Invalid_package_type (loc, ipt) ->
      let invalid ppf ipt = match ipt with
        | Syntaxerr.Parameterized_types ->
            Format_doc.fprintf ppf "parametrized types are not supported"
        | Constrained_types ->
            Format_doc.fprintf ppf "constrained types are not supported"
        | Private_types ->
            Format_doc.fprintf ppf  "private types are not supported"
        | Not_with_type ->
            Format_doc.fprintf ppf "only %a constraints are supported"
              Style.inline_code "with type t ="
        | Neither_identifier_nor_with_type ->
            Format_doc.fprintf ppf
              "only module type identifier and %a constraints are supported"
              Style.inline_code "with type"
        | Misplaced_attribute ->
            Format_doc.fprintf ppf "an attribute cannot go here"
      in
      Location.errorf ~loc "Syntax error: invalid package type: %a" invalid ipt
  | Removed_string_set loc ->
      Location.errorf ~loc
        "Syntax error: strings are immutable,@ there@ is@ no@ assignment@ \
         syntax@ for@ them."
        ~sub:[
          Location.msg
            "@{<hint>Hint@}: Mutable sequences of bytes are available in \
             the %a module."
            Style.inline_code "Bytes";
          Location.msg
            "@{<hint>Hint@}: Did you mean to use %a?"
            Style.inline_code "Bytes.set"
        ]
  | Missing_unboxed_literal_suffix loc ->
      Location.errorf ~loc
        "Syntax error: Unboxed integer literals require width suffixes."
  | Malformed_instance_identifier loc ->
      Location.errorf ~loc
        "Syntax error: Unexpected in module instance"
  | Unspliceable loc ->
      Location.errorf ~loc
        "Syntax error: expression cannot be spliced.\n\
         @{<hint>Hint@}: consider putting parentheses around the \
         expression."
  | Let_mutable_not_allowed_at_structure_level loc ->
      Location.errorf ~loc
        "Syntax error: Mutable let bindings are not allowed \
         at the structure level."
  | Let_mutable_not_allowed_in_class_definition loc ->
      Location.errorf ~loc
        "Syntax error: Mutable let bindings are not allowed \
         inside class definitions."
  | Let_mutable_not_allowed_with_function_bindings loc ->
      Location.errorf ~loc
        "Syntax error: Mutable let is not allowed with function bindings.\n\
         @{<hint>Hint@}: If you really want a mutable function variable, \
         use the de-sugared syntax:\n  %a"
         Style.inline_code "let mutable f = fun x -> .."
  | Unexpected { loc; found; expected = []; notes } ->
      Location.errorf ~loc ~sub:notes
        "Syntax error: unexpected %a" pp_found found
  | Unexpected { loc; found; expected; notes } ->
      Location.errorf ~loc ~sub:notes
        "Syntax error: unexpected %a, expected %a"
        pp_found found pp_alternatives expected
  | Block_access_bad_paren loc ->
      Location.errorf ~loc
        "Syntax error: A parenthesis here can only follow %a, %a, or %a."
        Style.inline_code ".idx_imm" Style.inline_code ".idx_mut"
        Style.inline_code ".idx_atomic"

let () =
  Location.register_error_of_exn
    (function
      | Syntaxerr.Error err -> Some (prepare_error err)
      | _ -> None
    )
