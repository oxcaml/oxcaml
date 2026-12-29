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

open Parser_token

type position = Lexing.position

(* Describing tokens *)

let keyword = function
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
  | EXCLAVE -> Some "exclave_"
  | EXTERNAL -> Some "external"
  | FALSE -> Some "false"
  | FOR -> Some "for"
  | FUN -> Some "fun"
  | FUNCTION -> Some "function"
  | FUNCTOR -> Some "functor"
  | IF -> Some "if"
  | IMPLIES -> Some "implies_"
  | IN -> Some "in"
  | INCLUDE -> Some "include"
  | INHERIT -> Some "inherit"
  | INITIALIZER -> Some "initializer"
  | KIND -> Some "kind_"
  | KIND_OF -> Some "kind_of_"
  | LAW -> Some "law_"
  | LAYOUT -> Some "layout_"
  | LAZY -> Some "lazy"
  | LET -> Some "let"
  | MATCH -> Some "match"
  | METHOD -> Some "method"
  | MOD -> Some "mod"
  | MODULE -> Some "module"
  | MUTABLE -> Some "mutable"
  | NEW -> Some "new"
  | NONREC -> Some "nonrec"
  | OBJECT -> Some "object"
  | OF -> Some "of"
  | OPEN -> Some "open"
  | OR -> Some "or"
  | OVERWRITE -> Some "overwrite_"
  | POLY -> Some "poly_"
  | PRIVATE -> Some "private"
  | REC -> Some "rec"
  | REPR -> Some "repr_"
  | SIG -> Some "sig"
  | STACK -> Some "stack_"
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

let symbol = function
  | AMPERAMPER -> Some "&&"
  | AMPERSAND -> Some "&"
  | BACKQUOTE -> Some "`"
  | BANG -> Some "!"
  | BAR -> Some "|"
  | BARBAR -> Some "||"
  | BARRBRACKET -> Some "|]"
  | COLON -> Some ":"
  | COLONCOLON -> Some "::"
  | COLONEQUAL -> Some ":="
  | COLONGREATER -> Some ":>"
  | COLONRBRACKET -> Some ":]"
  | COMMA -> Some ","
  | DOLLAR -> Some "$"
  | DOT -> Some "."
  | DOTDOT -> Some ".."
  | DOTHASH -> Some ".#"
  | EQUAL -> Some "="
  | GREATER -> Some ">"
  | GREATERRBRACE -> Some ">}"
  | GREATERRBRACKET -> Some ">]"
  | HASHLPAREN -> Some "#("
  | HASHLBRACE -> Some "#{"
  | HASHFALSE -> Some "#false"
  | HASHTRUE -> Some "#true"
  | AT -> Some "@"
  | ATAT -> Some "@@"
  | LBRACE -> Some "{"
  | LBRACELESS -> Some "{<"
  | LBRACKET -> Some "["
  | LBRACKETBAR -> Some "[|"
  | LBRACKETCOLON -> Some "[:"
  | LBRACKETLESS -> Some "[<"
  | LBRACKETGREATER -> Some "[>"
  | LBRACKETPERCENT -> Some "[%"
  | LBRACKETPERCENTPERCENT -> Some "[%%"
  | LESS -> Some "<"
  | LESSLBRACKET -> Some "<["
  | LESSMINUS -> Some "<-"
  | LPAREN -> Some "("
  | LBRACKETAT -> Some "[@"
  | LBRACKETATAT -> Some "[@@"
  | LBRACKETATATAT -> Some "[@@@"
  | MINUS -> Some "-"
  | MINUSDOT -> Some "-."
  | MINUSGREATER -> Some "->"
  | PERCENT -> Some "%"
  | PLUS -> Some "+"
  | PLUSDOT -> Some "+."
  | PLUSEQ -> Some "+="
  | QUESTION -> Some "?"
  | QUOTE -> Some "'"
  | RBRACE -> Some "}"
  | RBRACKET -> Some "]"
  | RBRACKETGREATER -> Some "]>"
  | RPAREN -> Some ")"
  | SEMI -> Some ";"
  | SEMISEMI -> Some ";;"
  | HASH -> Some "#"
  | HASH_SUFFIX -> Some "#"
  | STAR -> Some "*"
  | TILDE -> Some "~"
  | UNDERSCORE -> Some "_"
  | METAOCAML_ESCAPE -> Some ".~"
  | METAOCAML_BRACKET_OPEN -> Some ".<"
  | METAOCAML_BRACKET_CLOSE -> Some ">."
  | _ -> None

let describe token : Syntaxerr.found =
  let found category text = Syntaxerr.Found { category; text } in
  let with_suffix (digits, suffix) =
    match suffix with
    | None -> digits
    | Some c -> digits ^ String.make 1 c
  in
  match token with
  | EOF -> End_of_input
  | LIDENT s | UIDENT s -> found "identifier" s
  | INT n -> found "integer" (with_suffix n)
  | HASH_INT n -> found "integer" ("#" ^ with_suffix n)
  | FLOAT f -> found "float" (with_suffix f)
  | HASH_FLOAT f -> found "float" ("#" ^ with_suffix f)
  | CHAR c -> found "character" (Printf.sprintf "%C" c)
  | HASH_CHAR c -> found "character" (Printf.sprintf "#%C" c)
  | STRING _ -> found "string" "\"...\""
  | QUOTED_STRING_EXPR (id, _, _, _, _) -> found "extension" ("{%" ^ id ^ "|")
  | QUOTED_STRING_ITEM (id, _, _, _, _) -> found "extension" ("{%%" ^ id ^ "|")
  | LABEL s -> found "label" ("~" ^ s ^ ":")
  | OPTLABEL s -> found "label" ("?" ^ s ^ ":")
  | DOTOP s -> found "operator" ("." ^ s)
  | INFIXOP0 s | INFIXOP1 s | INFIXOP2 s | INFIXOP3 s | INFIXOP4 s
  | PREFIXOP s | LETOP s | ANDOP s | HASHOP s -> found "operator" s
  | COMMENT _ | DOCSTRING _ | EOL -> found "comment" ""
  | _ ->
    match keyword token with
    | Some s -> found "keyword" s
    | None -> found "" (Option.value (symbol token) ~default:"token")

let token_text token =
  match describe token with
  | End_of_input -> "end of input"
  | Found { text; _ } -> text

(* The state *)

type lexeme =
  | Lexeme of { token : token; startp : position; endp : position }
  | Lexer_error of exn * position

type bracket =
  { opening : string;
    opening_loc : position * position;
    closer : token;
    mutable noted : bool }

type frame =
  | Expects of (token -> bool)
  | Items of { starts : token -> bool; column : int }
  | Bracket of bracket

type internal =
  { next_token : Lexing.lexbuf -> token;
    lexbuf : Lexing.lexbuf;
    (* The lexemes that were read but not reached yet are those of [ahead] from
       [ahead_first] (included) to [ahead_last] (excluded). *)
    mutable ahead : lexeme array;
    mutable ahead_first : int;
    mutable ahead_last : int;
    mutable frames : frame list;
    (* With the offset where they are shown, the last one first *)
    mutable errors : (int * exn) list;
    (* The index of the token of the last error that was reported *)
    mutable error_index : int;
    (* Whether the input is a toplevel phrase, which is read up to its [;;]
       while the rest of the input may not be available yet *)
    phrase : bool }

type t =
  { recovering : bool;
    mutable token : token;
    mutable startp : position;
    mutable endp : position;
    mutable prev_endp : position;
    mutable index : int;
    mutable item_column : int;
    s : internal }

let read p =
  match p.s.next_token p.s.lexbuf with
  | token ->
    Lexeme
      { token;
        startp = p.s.lexbuf.lex_start_p;
        endp = p.s.lexbuf.lex_curr_p }
  | exception ((Stack_overflow | Out_of_memory | Sys.Break) as exn) -> raise exn
  | exception exn -> Lexer_error (exn, p.s.lexbuf.lex_start_p)

let rec enter p = function
  | Lexeme { token; startp; endp } ->
    p.token <- token;
    p.startp <- startp;
    p.endp <- endp
  | Lexer_error (exn, pos) ->
    if not p.recovering then raise exn;
    p.s.errors <- (pos.pos_cnum, exn) :: p.s.errors;
    (* If something turns out to be missing here, it is because of this error,
       so it must not be reported again. *)
    p.s.error_index <- p.index;
    let before = p.s.lexbuf.lex_curr_p.pos_cnum in
    if p.s.ahead_first < p.s.ahead_last then fetch p
    else begin
      match read p with
      | Lexer_error _ when p.s.lexbuf.lex_curr_p.pos_cnum = before ->
        (* The lexer is stuck *)
        p.token <- EOF;
        p.startp <- p.s.lexbuf.lex_curr_p;
        p.endp <- p.s.lexbuf.lex_curr_p
      | lexeme -> enter p lexeme
    end

and fetch p =
  if p.s.ahead_first < p.s.ahead_last then begin
    let lexeme = p.s.ahead.(p.s.ahead_first) in
    p.s.ahead_first <- p.s.ahead_first + 1;
    enter p lexeme
  end
  else if p.recovering then enter p (read p)
  else begin
    (* Same as above, without allocating a lexeme *)
    p.token <- p.s.next_token p.s.lexbuf;
    p.startp <- p.s.lexbuf.lex_start_p;
    p.endp <- p.s.lexbuf.lex_curr_p
  end

let create ?(phrase = false) ~recovering next_token (lexbuf : Lexing.lexbuf) =
  let initial = lexbuf.lex_curr_p in
  let p =
    { recovering;
      token = EOF; startp = initial; endp = initial; prev_endp = initial;
      index = 0;
      item_column = -1;
      s =
        { next_token; lexbuf;
          ahead = [||]; ahead_first = 0; ahead_last = 0;
          frames = [];
          errors = [];
          error_index = -1;
          phrase } }
  in
  fetch p;
  p

let advance p =
  match p.token with
  | EOF -> ()
  | _ ->
    p.prev_endp <- p.endp;
    p.index <- p.index + 1;
    fetch p

let accept p token =
  let found = p.token == token in
  if found then advance p;
  found

(* Lookahead *)

let push_ahead p lexeme =
  let live = p.s.ahead_last - p.s.ahead_first in
  if p.s.ahead_last = Array.length p.s.ahead then begin
    let ahead =
      if 2 * live < Array.length p.s.ahead then p.s.ahead
      else Array.make (max 16 (2 * Array.length p.s.ahead)) lexeme
    in
    Array.blit p.s.ahead p.s.ahead_first ahead 0 live;
    p.s.ahead <- ahead;
    p.s.ahead_first <- 0;
    p.s.ahead_last <- live
  end;
  p.s.ahead.(p.s.ahead_last) <- lexeme;
  p.s.ahead_last <- p.s.ahead_last + 1

(* The [n]th lexeme after the current one, assuming that the lexemes in between
   have already been read. *)
let nth_ahead p n =
  if p.s.ahead_first + n > p.s.ahead_last then push_ahead p (read p);
  p.s.ahead.(p.s.ahead_first + n - 1)

(* The same, when reading ahead to choose an error message or to recover. The
   strict parser must not read further than the Menhir parser: if reading a
   token fails, the lexer is put back before it, so that the error is found
   again when the token is reached, or by the toplevel, which resumes after it
   when it skips the rest of the phrase after a syntax error. *)
let scan_ahead p n =
  if p.recovering || p.s.ahead_first + n <= p.s.ahead_last then nth_ahead p n
  else begin
    let lexbuf = p.s.lexbuf in
    let buffer = lexbuf.lex_buffer
    and abs_pos = lexbuf.lex_abs_pos
    and start_pos = lexbuf.lex_start_pos
    and curr_pos = lexbuf.lex_curr_pos
    and last_pos = lexbuf.lex_last_pos
    and last_action = lexbuf.lex_last_action
    and start_p = lexbuf.lex_start_p
    and curr_p = lexbuf.lex_curr_p in
    match read p with
    | Lexer_error _ as lexeme
      when lexbuf.lex_buffer == buffer && lexbuf.lex_abs_pos = abs_pos ->
      lexbuf.lex_start_pos <- start_pos;
      lexbuf.lex_curr_pos <- curr_pos;
      lexbuf.lex_last_pos <- last_pos;
      lexbuf.lex_last_action <- last_action;
      lexbuf.lex_start_p <- start_p;
      lexbuf.lex_curr_p <- curr_p;
      lexeme
    | lexeme ->
      push_ahead p lexeme;
      lexeme
  end

let is_last = function
  | EOF | SEMISEMI -> true
  | _ -> false

let peek p n =
  let rec loop i token =
    if is_last token then EOF
    else
      match nth_ahead p i with
      | Lexer_error (exn, _) ->
        (* Menhir would have read this token before deciding *)
        if p.recovering then EOF else raise exn
      | Lexeme { token; _ } -> if i = n then token else loop (i + 1) token
  in
  if n = 0 then p.token else loop 1 p.token

let column (pos : position) = pos.pos_cnum - pos.pos_bol

let starts_line p = p.startp.pos_lnum > p.prev_endp.pos_lnum

type 'a step =
  | Continue of 'a
  | Stop of bool

(* The identifier of an attribute or an extension can be made of keywords,
   such as [end] in [[@@@end]], [[%foo.struct]] or [let%struct]. When tokens
   are scanned to match brackets, these are seen as identifiers. *)
type attribute_id =
  | Outside
  | After_keyword
      (** After a token that can be followed by an extension, such as [let] *)
  | Component_expected  (** After [[@], [[%]... or a dot of the identifier *)
  | After_component
  | After_percent
      (** After the [%] of an extension: what follows is its identifier only
          if it is a word. *)

let attribute_opener = function
  | LBRACKETAT | LBRACKETATAT | LBRACKETATATAT | LBRACKETPERCENT
  | LBRACKETPERCENTPERCENT -> true
  | _ -> false

(* Whether a [%] after the token can start an extension, as in [let%foo],
   [e; %foo e] or [let open! %foo M in e]. Otherwise it is the infix operator,
   which can only follow the end of an expression, as in [1 % begin 2 end]. *)
let before_extension = function
  | SEMI | BANG -> true
  | TRUE | FALSE | END | DONE -> false
  | token -> Option.is_some (keyword token)

(* The token as it is seen when scanning, and the next state *)
let rec in_attribute_id state token =
  match state, token with
  | Component_expected, _ -> LIDENT "", After_component
  | After_component, DOT -> token, Component_expected
  | After_percent, (LIDENT _ | UIDENT _) -> token, After_component
  | After_percent, _ when Option.is_some (keyword token) ->
    LIDENT "", After_component
  | After_keyword, PERCENT -> token, After_percent
  | After_percent, _ -> in_attribute_id Outside token
  | (Outside | After_keyword | After_component), _ ->
    ( token,
      if attribute_opener token then Component_expected
      else if before_extension token then After_keyword
      else Outside )

let opens = function
  | LPAREN | LBRACE | LBRACELESS | LBRACKET | LBRACKETBAR | LBRACKETCOLON
  | LBRACKETLESS | LBRACKETGREATER | LBRACKETPERCENT | LBRACKETPERCENTPERCENT
  | LBRACKETAT | LBRACKETATAT | LBRACKETATATAT | HASHLPAREN | HASHLBRACE
  | LESSLBRACKET | METAOCAML_BRACKET_OPEN
  | BEGIN | STRUCT | SIG | OBJECT | DO -> true
  | _ -> false

let closes = function
  | RPAREN | RBRACE | GREATERRBRACE | RBRACKET | BARRBRACKET | COLONRBRACKET
  | RBRACKETGREATER | METAOCAML_BRACKET_CLOSE | END | DONE -> true
  | _ -> false

(* Whether a [;;] can be inside the bracket, which contains a structure or a
   signature, so that it doesn't end the phrase. *)
let has_items = function
  | STRUCT | SIG | LBRACKETAT | LBRACKETATAT | LBRACKETATATAT | LBRACKETPERCENT
  | LBRACKETPERCENTPERCENT -> true
  | _ -> false

(* Runs [step] over the tokens, from the current one (which must not be in the
   identifier of an attribute), until the end of the input or a [;;]. The result
   is then [at_end], or [at_inner_semisemi] at a [;;] that is in a bracket that
   was opened during the scan and contains items ([brackets] are those
   brackets). Such a [;;] doesn't end the phrase, so the recovering parser
   scans past it, except in a toplevel phrase: it may not be closed, and what
   follows the [;;] belongs to the next phrase. *)
let scan ?at_inner_semisemi p ~init ~at_end ~step =
  let rec loop i acc state brackets token startp ~previous =
    match token with
    | EOF -> at_end
    | SEMISEMI when not (List.exists has_items brackets) -> at_end
    | SEMISEMI when not p.recovering || p.s.phrase ->
      Option.value at_inner_semisemi ~default:at_end
    | _ ->
      let token, state = in_attribute_id state token in
      match step acc token startp ~previous with
      | Stop result -> result
      | Continue acc ->
        let brackets =
          if opens token then token :: brackets
          else if closes token then
            match brackets with [] -> [] | _ :: rest -> rest
          else brackets
        in
        match scan_ahead p i with
        | Lexer_error _ -> at_end
        | Lexeme { token; startp = next; _ } ->
          loop (i + 1) acc state brackets token next ~previous:startp
  in
  loop 1 init Outside [] p.token p.startp ~previous:p.prev_endp

let let_has_in p =
  (* [lets] is the number of [let] that are waiting for their [in], and [depth]
     the number of brackets that were opened since the current token. *)
  (* Not knowing is taken as having one, which keeps the [let] in its
     expression, as when there is no error. *)
  scan p ~init:(0, 0) ~at_end:false ~at_inner_semisemi:true
    ~step:(fun (lets, depth) token _ ~previous:_ ->
      if opens token then Continue (lets, depth + 1)
      else if closes token then
        if depth = 0 then Stop false else Continue (lets, depth - 1)
      else
        match token with
        | LET | LETOP _ when depth = 0 -> Continue (lets + 1, depth)
        | IN when depth = 0 ->
          if lets = 1 then Stop true else Continue (lets - 1, depth)
        | _ -> Continue (lets, depth))

let at_item_let p =
  match p.token with
  | LET ->
    p.recovering
    && starts_line p
    && column p.startp <= p.item_column
    && not (let_has_in p)
  | _ -> false

(* Whether a definition starts at a token that is the first of its line and not
   indented more than the current definition. This is a guess, so it's only used
   once there is an error. *)
let looks_like_item p token (startp : position) ~(previous : position) =
  startp.pos_lnum > previous.pos_lnum
  && column startp <= p.item_column
  && (match token with
      | LET | TYPE | MODULE | OPEN | INCLUDE | EXCEPTION | EXTERNAL | VAL
      | CLASS | KIND | LAW -> true
      | _ -> false)

let closer_ahead p closer =
  scan p ~init:0 ~at_end:false
    ~step:(fun depth token startp ~previous ->
      if looks_like_item p token startp ~previous then Stop false
      else if opens token then Continue (depth + 1)
      else if closes token then
        if depth = 0 then Stop (token == closer) else Continue (depth - 1)
      else Continue depth)

(* Whether [closer] comes ahead, before an unmatched closing bracket, at the
   same depth of brackets. The toplevel can't read past a [;;]: if one comes
   first at the same depth, the result is [at_semisemi]. *)
let closer_before_unmatched p ~at_semisemi closer =
  let rec loop i depth state token =
    match token with
    | EOF -> false
    | SEMISEMI when depth = 0 -> at_semisemi
    | SEMISEMI -> true
    | _ ->
      let token, state = in_attribute_id state token in
      if depth = 0 && token == closer then true
      else if closes token && depth = 0 then false
      else
        let depth =
          if opens token then depth + 1
          else if closes token then depth - 1
          else depth
        in
        match scan_ahead p i with
        | Lexer_error _ -> false
        | Lexeme { token; _ } -> loop (i + 1) depth state token
  in
  loop 1 0 Outside p.token

let balanced_closer_ahead p closer =
  closer_before_unmatched p ~at_semisemi:true closer

(* Locations *)

let span p (startp : position) =
  if startp.pos_cnum > p.prev_endp.pos_cnum then p.prev_endp, p.prev_endp
  else startp, p.prev_endp

let make_loc (loc_start, loc_end) : Location.t =
  { loc_start; loc_end; loc_ghost = false }

let current_loc p = make_loc (p.startp, p.endp)

let empty_span p = p.prev_endp, p.prev_endp

let hole_loc p : Location.t =
  { loc_start = p.prev_endp; loc_end = p.prev_endp; loc_ghost = true }

(* Errors *)

(* Where the error is shown *)
let error_position : Syntaxerr.error -> int = function
  | Unclosed (_, _, closing_loc, _) -> closing_loc.loc_start.pos_cnum
  | error -> (Syntaxerr.location_of_error error).loc_start.pos_cnum

let add_error p error =
  p.s.errors <- (error_position error, Syntaxerr.Error error) :: p.s.errors

let report_semantic_error p error =
  if not p.recovering then raise (Syntaxerr.Error error);
  (* If an error was found at or after the start of this one, it was within the
     construct that this one is about, and the strict parser stopped there: this
     one is probably caused by it. *)
  let position = error_position error in
  if not (List.exists (fun (position', _) -> position' >= position) p.s.errors)
  then add_error p error

let report p error =
  if not p.recovering then raise (Syntaxerr.Error error);
  if p.s.error_index <> p.index then begin
    p.s.error_index <- p.index;
    add_error p error
  end

let silent p = p.recovering && p.s.error_index = p.index

let note ?loc fmt = Location.msg ?loc fmt

let code ppf s =
  if String.contains s '\'' then
    Format_doc.fprintf ppf "`%a`" Misc.Style.inline_code s
  else Format_doc.fprintf ppf "'%a'" Misc.Style.inline_code s

let unmatched bracket =
  note ~loc:(make_loc bracket.opening_loc) "This %a might be unmatched"
    Misc.Style.inline_code bracket.opening

let innermost_bracket p =
  List.find_map (function Bracket b -> Some b | _ -> None) p.s.frames

(* When an error is found inside brackets that are not closed further, they
   may be the cause. This is said once per bracket. *)
let bracket_notes p =
  match innermost_bracket p with
  | Some b
    when (not b.noted) && p.token != b.closer
         && not
              (closer_before_unmatched p b.closer
                 ~at_semisemi:(b.opening = "struct" || b.opening = "sig")) ->
    b.noted <- true;
    [unmatched b]
  | _ -> []

let unexpected ?(notes = []) p expected =
  if not (silent p) then begin
    let notes = notes @ bracket_notes p in
    report p
      (Unexpected
         { loc = current_loc p; found = describe p.token; expected; notes })
  end

let hint ?loc fmt = Location.msg ?loc ("@{<hint>Hint@}: " ^^ fmt)

let protect p ~default f =
  if not p.recovering then f ()
  else
    match f () with
    | result -> result
    | exception Syntaxerr.Error error ->
      report_semantic_error p error;
      default ()

let errors p =
  (* They are found in source order, except for some semantic errors at the
     position of an earlier one. The sort is stable: errors at the same position
     stay in the order they were found in. *)
  List.rev p.s.errors
  |> List.stable_sort (fun (pos, _) (pos', _) -> Int.compare pos pos')
  |> List.map snd

let has_errors p = p.s.errors <> []

(* Resynchronisation *)

let push p frame =
  let frames = p.s.frames in
  p.s.frames <- frame :: frames;
  frames

let pop p frames = p.s.frames <- frames

let wanted p =
  let token = p.token in
  match token with
  | EOF -> true
  | _ ->
    List.exists
      (function
        | Expects f -> f token
        | Bracket b -> token == b.closer
        | Items { starts; column = item_column } ->
          starts token
          && (match token with
              | LET -> starts_line p && column p.startp <= item_column
              | TYPE | MODULE | OPEN | EXCEPTION -> starts_line p
              | _ -> true))
      p.s.frames

let skip p =
  let closed_ahead =
    opens p.token
    && scan p ~init:0 ~at_end:false
         ~step:(fun depth token startp ~previous ->
           if depth > 0 && looks_like_item p token startp ~previous
           then Stop false
           else if opens token then Continue (depth + 1)
           else if closes token then
             if depth = 1 then Stop true else Continue (depth - 1)
           else Continue depth)
  in
  let rec skip_group depth state =
    let token, state = in_attribute_id state p.token in
    let depth =
      if opens token then depth + 1
      else if closes token then depth - 1
      else depth
    in
    advance p;
    if depth > 0 then skip_group depth state
  in
  if closed_ahead then skip_group 0 Outside else advance p

let rec resync p ~until =
  if not (until p.token || wanted p) then begin
    skip p;
    resync p ~until
  end

let symbols tokens =
  List.map (fun token -> Syntaxerr.Symbol (token_text token)) tokens

let expect ?notes ?expected p token =
  if p.token == token then advance p
  else begin
    let expected = Option.value expected ~default:(symbols [token]) in
    unexpected ?notes p expected;
    (* If only one token is in the way, ignore it. *)
    if not (wanted p) && peek p 1 == token then begin
      advance p;
      advance p
    end
  end

let close p bracket =
  let closer = bracket.closer in
  if p.token == closer then advance p
  else if closer_ahead p closer then begin
    unexpected p (symbols [closer]);
    resync p ~until:(fun token -> token == closer);
    if p.token == closer then advance p
  end
  else if silent p then
    (* What follows belongs to the enclosing constructs. The error is reported
       as the strict parser reports it, with a note about the innermost bracket
       only. *)
    ()
  else
    report p
      (Unclosed
         (make_loc bracket.opening_loc, bracket.opening, current_loc p,
          token_text closer))

let delimited p ~opening closer f =
  let bracket =
    { opening; opening_loc = p.startp, p.endp; closer; noted = false }
  in
  advance p;
  let frames = push p (Bracket bracket) in
  let x = f p in
  pop p frames;
  close p bracket;
  x

let set_item_column p column = p.item_column <- column
