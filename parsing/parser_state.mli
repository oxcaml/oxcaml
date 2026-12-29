(******************************************************************************
 *                                  OxCaml                                    *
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

(** The state of the parser: the tokens, the errors, and how to resume after
    an error.

    {!Parser} never backtracks: it decides what to parse next by looking at the
    current token, and a few tokens further when it has to.

    {1 Error recovery}

    When a token cannot start or continue what is being parsed, the parser
    reports it, and either does as if what was expected had been there (which
    leaves a hole in the parsetree), or skips tokens until something that it
    can use. The choice relies on {i frames}: each construct that is waiting
    for some tokens (a [match] for a [|], a parenthesis for its closing one...)
    pushes a frame which says so. A token that some enclosing construct is
    waiting for is never skipped. This guarantees that an error remains
    confined to the smallest construct that contains it.

    Only one syntax error is reported per token, so that the constructs that
    are abandoned because of an error don't report it again. Errors about
    what was parsed ({!report_semantic_error}) are all reported. *)

open Parser_token

type position = Lexing.position

type bracket

(** What an enclosing construct is waiting for. *)
type frame =
  | Expects of (token -> bool)  (** The tokens that satisfy the predicate *)
  | Items of { starts : token -> bool; column : int }
      (** The start of the next definition of a list of definitions, the
          current one starting at [column]: a token that satisfies [starts],
          except that a [let] must start a line and not be indented more than
          [column], and [type], [module], [open] and [exception] must start a
          line (they can also appear inside expressions). *)
  | Bracket of bracket  (** The closing bracket, see {!delimited} *)

type internal

(** What the parser may read. *)
type t = private
  { recovering : bool;  (** Whether errors are collected rather than raised *)
    mutable token : token;  (** The current token *)
    mutable startp : position;  (** Where it starts *)
    mutable endp : position;  (** Where it ends *)
    mutable prev_endp : position;  (** Where the previous token ends *)
    mutable index : int;  (** The number of tokens before the current one *)
    mutable item_column : int;
        (** The column of the innermost definition that contains the current
            token, or -1. See {!set_item_column}. *)
    s : internal }

(** If not [recovering], the first error is raised. [phrase] is for toplevel
    phrases. *)
val create :
  ?phrase:bool -> recovering:bool -> (Lexing.lexbuf -> token) -> Lexing.lexbuf
  -> t

(** {1 Tokens} *)

(** Goes to the next token, unless the current one is [EOF]. *)
val advance : t -> unit

(** Whether the current token is the given one, in which case it is consumed.
    The token must be a constant constructor. *)
val accept : t -> token -> bool

(** [peek p n] is the [n]th token after the current one. It is [EOF] past the
    end of the input, but also past a [;;] (reading further would make the
    toplevel wait for input that it doesn't need). At a lexical error, it is
    [EOF] when recovering, and the error is raised otherwise. *)
val peek : t -> int -> token

(** How a token is shown in error messages *)
val token_text : token -> string

(** Whether the token is the first one of its line. *)
val starts_line : t -> bool

(** Whether, when recovering, the current token is a [let] which, since it has
    no matching [in] and isn't indented, is a definition even though an
    expression is expected. This is never the case in a program without syntax
    errors, and always false in strict mode. *)
val at_item_let : t -> bool

(** The column of a position, from 0 *)
val column : position -> int

(** Sets the column of the innermost definition, which the recovery
    heuristics compare with the columns of [let]s and of the starts of
    definitions ({!at_item_let}, {!wanted}). The lists of definitions set it
    for each definition, and restore it afterwards. *)
val set_item_column : t -> int -> unit

(** {1 Locations} *)

(** From the given position to the end of the last token that was consumed.
    If nothing was consumed since that position, this is the empty span at the
    end of that token, which is where Menhir locates empty productions. *)
val span : t -> position -> position * position

(** The empty span at the end of the previous token *)
val empty_span : t -> position * position

(** The location of the current token *)
val current_loc : t -> Location.t

(** The location of something that is missing before the current token. *)
val hole_loc : t -> Location.t

(** {1 Errors} *)

(** Reports a token that isn't expected. *)
val unexpected :
  ?notes:Location.msg list -> t -> Syntaxerr.expected list -> unit

(** Reports an error about the current token. *)
val report : t -> Syntaxerr.error -> unit

(** Reports an error about something that was parsed. *)
val report_semantic_error : t -> Syntaxerr.error -> unit

(** Whether an error was already reported about the current token, so that
    {!report} would do nothing. *)
val silent : t -> bool

(** Catches the syntax errors that a function raises, reports them, and returns
    [default ()] instead. *)
val protect : t -> default:(unit -> 'a) -> (unit -> 'a) -> 'a

(** Prints code in a note or hint, quoted like the symbols of syntax errors. *)
val code : Format_doc.formatter -> string -> unit

val note :
  ?loc:Location.t -> ('a, Format_doc.formatter, unit, Location.msg) format4
  -> 'a

val hint :
  ?loc:Location.t -> ('a, Format_doc.formatter, unit, Location.msg) format4
  -> 'a

(** The errors, in source order. *)
val errors : t -> exn list

val has_errors : t -> bool

(** {1 Recovery} *)

(** [push p frame] adds a frame while a construct is parsed. It returns the
    previous frames, to be given to {!pop} once the construct is parsed:
    [let frames = push p frame in let x = parse p in pop p frames; x]. *)
val push : t -> frame -> frame list

val pop : t -> frame list -> unit

(** Whether some enclosing construct is waiting for the current token. *)
val wanted : t -> bool

(** Skips the current token. If it is an opening bracket, skips everything up to
    the closing one. *)
val skip : t -> unit

(** Skips tokens until one that satisfies [until] or that is {!wanted}. *)
val resync : t -> until:(token -> bool) -> unit

(** Consumes the given token, or reports that it is missing, saying that
    [expected] (by default, the token) was expected. If a single token is in
    the way, and not wanted by an enclosing construct, it is skipped. *)
val expect :
  ?notes:Location.msg list -> ?expected:Syntaxerr.expected list -> t -> token
  -> unit

(** Whether the given closing bracket, of a bracket that is already open, comes
    ahead with balanced brackets in between, before an unmatched closing
    bracket or the end of the input. It is assumed to if a [;;] comes first.
    This reads up to that token: use it only after an error, once per
    bracket. *)
val balanced_closer_ahead : t -> token -> bool

(** [delimited p ~opening closer f] parses an opening bracket, which is the
    current token and is called [opening] in error messages, then [f], then the
    [closer]. While [f] runs, [closer] is never skipped, and an error that is
    found before a missing [closer] gets a note about the unmatched bracket.
    If [closer] is missing, parsing resumes after it if it comes further in
    the current definition, and otherwise the unclosed bracket is reported and
    what follows is left to the enclosing constructs. *)
val delimited : t -> opening:string -> token -> (t -> 'a) -> 'a
