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

(* The tokens produced by [Lexer] and consumed by [Parser].

   This module deliberately has no interface: [Parser] re-exports the type by
   including it, and an interface would be a third copy of the same list. The
   Menhir grammar in [parser.mly] declares the same tokens. *)

type token =
  | ADDR
  | ADDR_IMM
  | AMPERAMPER
  | AMPERSAND
  | AND
  | AS
  | ASSERT
  | BACKQUOTE
  | BANG
  | BAR
  | BARBAR
  | BARRBRACKET
  | BEGIN
  | BORROW
  | CHAR of char
  | HASH_CHAR of char
  | CLASS
  | COLON
  | COLONCOLON
  | COLONEQUAL
  | COLONGREATER
  | COLONRBRACKET
  | COMMA
  | CONSTRAINT
  | DEREF
  | DO
  | DOLLAR
  | DONE
  | DOT
  | DOTDOT
  | DOTHASH
  | DOWNTO
  | EFFECT
  | ELSE
  | END
  | EOF
  | EQUAL
  | EXCEPTION
  | EXCLAVE
  | EXTERNAL
  | FALSE
  | FLOAT of (string * char option)
  | HASH_FLOAT of (string * char option)
  | FOR
  | FUN
  | FUNCTION
  | FUNCTOR
  | GREATER
  | GREATERRBRACE
  | GREATERRBRACKET
  | HASHLPAREN
  | HASHLBRACE
  | HASHFALSE
  | HASHTRUE
  | IF
  | IMPLIES
  | IN
  | INCLUDE
  | AT
  | ATAT
  | DOTOP of string
  | LETOP of string
  | ANDOP of string
  | INFIXOP0 of string
  | INFIXOP1 of string
  | INFIXOP2 of string
  | INFIXOP3 of string
  | INFIXOP4 of string
  | INHERIT
  | INITIALIZER
  | INT of (string * char option)
  | HASH_INT of (string * char option)
  | KIND
  | KIND_OF
  | LABEL of string
  | LAW
  | LAZY
  | LBRACE
  | LBRACELESS
  | LBRACKET
  | LBRACKETBAR
  | LBRACKETCOLON
  | LBRACKETLESS
  | LBRACKETGREATER
  | LBRACKETPERCENT
  | LBRACKETPERCENTPERCENT
  | LESS
  | LESSLBRACKET
  | LESSMINUS
  | LET
  | LIDENT of string
  | LPAREN
  | LBRACKETAT
  | LBRACKETATAT
  | LBRACKETATATAT
  | MATCH
  | METHOD
  | MINUS
  | MINUSDOT
  | MINUSGREATER
  | MOD
  | MODULE
  | MUTABLE
  | NEW
  | NONREC
  | OBJECT
  | OF
  | OPEN
  | OPTLABEL of string
  | OR
  | OVERWRITE
  | POLY
  | PERCENT
  | PLUS
  | PLUSDOT
  | PLUSEQ
  | PREFIXOP of string
  | PRIVATE
  | QUESTION
  | QUOTE
  | RBRACE
  | RBRACKET
  | RBRACKETGREATER
  | REC
  | REPR
  | RPAREN
  | SEMI
  | SEMISEMI
  | HASH
  | HASH_SUFFIX
  | HASHOP of string
  | SIG
  | LAYOUT
  | STACK
  | STAR
  | STRING of (string * Location.t * string option)
  | QUOTED_STRING_EXPR of
      (string * Location.t * string * Location.t * string option)
  | QUOTED_STRING_ITEM of
      (string * Location.t * string * Location.t * string option)
  | STRUCT
  | THEN
  | TILDE
  | TO
  | TRUE
  | TRY
  | TYPE
  | UIDENT of string
  | UNDERSCORE
  | VAL
  | VIRTUAL
  | WHEN
  | WHILE
  | WITH
  | COMMENT of (string * Location.t)
  | DOCSTRING of Docstrings.docstring
  | EOL
  | METAOCAML_ESCAPE
  | METAOCAML_BRACKET_OPEN
  | METAOCAML_BRACKET_CLOSE
