(* Tokens: names of terminals, payload variants, and concrete syntax. *)

open Parser_token

(* Payload variants. Variant 0 is the ordinary one; the others exercise the
   semantic checks of the grammar's actions (see the top of
   [parser_equivalence.ml]). *)

let lidents = [| "x"; "y"; "idx_imm"; "idx_mut"; "idx_atomic"; "f" |]

let uidents = [| "M"; "N" |]

let ints =
  [| "1", None; "2", Some 'l'; "0x1F", None; "3", Some 'n'; "4", Some 's' |]

let hash_ints = [| "1", Some 'l'; "2", None; "3", Some 's' |]

let floats = [| "1.5", None; "2.", Some 's'; "1e3", None |]

let hash_floats = [| "1.5", None; "2.", Some 's' |]

let chars = [| 'a'; '\n' |]

let strings = [| "s", None; "t", Some ""; "u", Some "id" |]

let quoted = [| "foo", "s", ""; "foo.bar", "t", "d" |]

let labels = [| "l"; "m" |]

let infixop0 = [| "!="; "|>"; "<>" |]

let infixop1 = [| "^"; "^^" |]

let infixop2 = [| "+!"; "-!"; "+-"; "-+"; "+-!"; "-+!"; "++" |]

let infixop3 = [| "land"; "%%" |]

let infixop4 = [| "**"; "lsl" |]

let prefixops = [| "!+"; "!-"; "!+-"; "!-+"; "!!"; "~-" |]

let hashops = [| "##"; "#~#" |]

let dotops = [| "+"; "%" |]

let letops = [| "let*"; "let+" |]

let andops = [| "and*" |]

let pick a v = a.(v mod Array.length a)

(* Constant tokens and their concrete syntax. *)
let constants =
  [ "ADDR", ADDR, "addr_";
    "ADDR_IMM", ADDR_IMM, "addr_imm_";
    "AMPERAMPER", AMPERAMPER, "&&";
    "AMPERSAND", AMPERSAND, "&";
    "AND", AND, "and";
    "AS", AS, "as";
    "ASSERT", ASSERT, "assert";
    "BACKQUOTE", BACKQUOTE, "`";
    "BANG", BANG, "!";
    "BAR", BAR, "|";
    "BARBAR", BARBAR, "||";
    "BARRBRACKET", BARRBRACKET, "|]";
    "BEGIN", BEGIN, "begin";
    "BORROW", BORROW, "borrow_";
    "CLASS", CLASS, "class";
    "COLON", COLON, ":";
    "COLONCOLON", COLONCOLON, "::";
    "COLONEQUAL", COLONEQUAL, ":=";
    "COLONGREATER", COLONGREATER, ":>";
    "COLONRBRACKET", COLONRBRACKET, ":]";
    "COMMA", COMMA, ",";
    "CONSTRAINT", CONSTRAINT, "constraint";
    "DEREF", DEREF, "deref_";
    "DO", DO, "do";
    "DOLLAR", DOLLAR, "$";
    "DONE", DONE, "done";
    "DOT", DOT, ".";
    "DOTDOT", DOTDOT, "..";
    "DOTHASH", DOTHASH, ".#";
    "DOWNTO", DOWNTO, "downto";
    "EFFECT", EFFECT, "effect";
    "ELSE", ELSE, "else";
    "END", END, "end";
    "EOF", EOF, "";
    "EQUAL", EQUAL, "=";
    "EXCEPTION", EXCEPTION, "exception";
    "EXCLAVE", EXCLAVE, "exclave_";
    "EXTERNAL", EXTERNAL, "external";
    "FALSE", FALSE, "false";
    "FOR", FOR, "for";
    "FUN", FUN, "fun";
    "FUNCTION", FUNCTION, "function";
    "FUNCTOR", FUNCTOR, "functor";
    "GREATER", GREATER, ">";
    "GREATERRBRACE", GREATERRBRACE, ">}";
    "GREATERRBRACKET", GREATERRBRACKET, ">]";
    "HASHLPAREN", HASHLPAREN, "#(";
    "HASHLBRACE", HASHLBRACE, "#{";
    "HASHFALSE", HASHFALSE, "#false";
    "HASHTRUE", HASHTRUE, "#true";
    "IF", IF, "if";
    "IMPLIES", IMPLIES, "implies_";
    "IN", IN, "in";
    "INCLUDE", INCLUDE, "include";
    "AT", AT, "@";
    "ATAT", ATAT, "@@";
    "INHERIT", INHERIT, "inherit";
    "INITIALIZER", INITIALIZER, "initializer";
    "KIND", KIND, "kind_";
    "KIND_OF", KIND_OF, "kind_of_";
    "LAW", LAW, "law_";
    "LAZY", LAZY, "lazy";
    "LBRACE", LBRACE, "{";
    "LBRACELESS", LBRACELESS, "{<";
    "LBRACKET", LBRACKET, "[";
    "LBRACKETBAR", LBRACKETBAR, "[|";
    "LBRACKETCOLON", LBRACKETCOLON, "[:";
    "LBRACKETLESS", LBRACKETLESS, "[<";
    "LBRACKETGREATER", LBRACKETGREATER, "[>";
    "LBRACKETPERCENT", LBRACKETPERCENT, "[%";
    "LBRACKETPERCENTPERCENT", LBRACKETPERCENTPERCENT, "[%%";
    "LESS", LESS, "<";
    "LESSLBRACKET", LESSLBRACKET, "<[";
    "LESSMINUS", LESSMINUS, "<-";
    "LET", LET, "let";
    "LPAREN", LPAREN, "(";
    "LBRACKETAT", LBRACKETAT, "[@";
    "LBRACKETATAT", LBRACKETATAT, "[@@";
    "LBRACKETATATAT", LBRACKETATATAT, "[@@@";
    "MATCH", MATCH, "match";
    "METHOD", METHOD, "method";
    "MINUS", MINUS, "-";
    "MINUSDOT", MINUSDOT, "-.";
    "MINUSGREATER", MINUSGREATER, "->";
    "MOD", MOD, "mod";
    "MODULE", MODULE, "module";
    "MUTABLE", MUTABLE, "mutable";
    "NEW", NEW, "new";
    "NONREC", NONREC, "nonrec";
    "OBJECT", OBJECT, "object";
    "OF", OF, "of";
    "OPEN", OPEN, "open";
    "OR", OR, "or";
    "OVERWRITE", OVERWRITE, "overwrite_";
    "POLY", POLY, "poly_";
    "PERCENT", PERCENT, "%";
    "PLUS", PLUS, "+";
    "PLUSDOT", PLUSDOT, "+.";
    "PLUSEQ", PLUSEQ, "+=";
    "PRIVATE", PRIVATE, "private";
    "QUESTION", QUESTION, "?";
    "QUOTE", QUOTE, "'";
    "RBRACE", RBRACE, "}";
    "RBRACKET", RBRACKET, "]";
    "RBRACKETGREATER", RBRACKETGREATER, "]>";
    "REC", REC, "rec";
    "REPR", REPR, "repr_";
    "RPAREN", RPAREN, ")";
    "SEMI", SEMI, ";";
    "SEMISEMI", SEMISEMI, ";;";
    "HASH", HASH, "#";
    "HASH_SUFFIX", HASH_SUFFIX, "#";
    "SIG", SIG, "sig";
    "LAYOUT", LAYOUT, "layout_";
    "STACK", STACK, "stack_";
    "STAR", STAR, "*";
    "STRUCT", STRUCT, "struct";
    "THEN", THEN, "then";
    "TILDE", TILDE, "~";
    "TO", TO, "to";
    "TRUE", TRUE, "true";
    "TRY", TRY, "try";
    "TYPE", TYPE, "type";
    "UNDERSCORE", UNDERSCORE, "_";
    "VAL", VAL, "val";
    "VIRTUAL", VIRTUAL, "virtual";
    "WHEN", WHEN, "when";
    "WHILE", WHILE, "while";
    "WITH", WITH, "with";
    "EOL", EOL, "\n";
    "METAOCAML_ESCAPE", METAOCAML_ESCAPE, ".~";
    "METAOCAML_BRACKET_OPEN", METAOCAML_BRACKET_OPEN, ".<";
    "METAOCAML_BRACKET_CLOSE", METAOCAML_BRACKET_CLOSE, ">." ]

let none = Location.none

let constant_names : (token, string * string) Hashtbl.t =
  let h = Hashtbl.create 200 in
  List.iter (fun (n, t, s) -> Hashtbl.replace h t (n, s)) constants;
  h

(* Tokens with a payload: name, number of variants, constructor. *)
let with_payload =
  [ ("CHAR", Array.length chars, fun v -> CHAR (pick chars v));
    ("HASH_CHAR", Array.length chars, fun v -> HASH_CHAR (pick chars v));
    ("FLOAT", Array.length floats, fun v -> FLOAT (pick floats v));
    ( "HASH_FLOAT",
      Array.length hash_floats,
      fun v -> HASH_FLOAT (pick hash_floats v) );
    ("INT", Array.length ints, fun v -> INT (pick ints v));
    ("HASH_INT", Array.length hash_ints, fun v -> HASH_INT (pick hash_ints v));
    ("DOTOP", Array.length dotops, fun v -> DOTOP (pick dotops v));
    ("LETOP", Array.length letops, fun v -> LETOP (pick letops v));
    ("ANDOP", Array.length andops, fun v -> ANDOP (pick andops v));
    ("INFIXOP0", Array.length infixop0, fun v -> INFIXOP0 (pick infixop0 v));
    ("INFIXOP1", Array.length infixop1, fun v -> INFIXOP1 (pick infixop1 v));
    ("INFIXOP2", Array.length infixop2, fun v -> INFIXOP2 (pick infixop2 v));
    ("INFIXOP3", Array.length infixop3, fun v -> INFIXOP3 (pick infixop3 v));
    ("INFIXOP4", Array.length infixop4, fun v -> INFIXOP4 (pick infixop4 v));
    ("LABEL", Array.length labels, fun v -> LABEL (pick labels v));
    ("OPTLABEL", Array.length labels, fun v -> OPTLABEL (pick labels v));
    ("LIDENT", Array.length lidents, fun v -> LIDENT (pick lidents v));
    ("UIDENT", Array.length uidents, fun v -> UIDENT (pick uidents v));
    ("PREFIXOP", Array.length prefixops, fun v -> PREFIXOP (pick prefixops v));
    ("HASHOP", Array.length hashops, fun v -> HASHOP (pick hashops v));
    ( "STRING",
      Array.length strings,
      fun v ->
        let s, d = pick strings v in
        STRING (s, none, d) );
    ( "QUOTED_STRING_EXPR",
      Array.length quoted,
      fun v ->
        let id, s, d = pick quoted v in
        QUOTED_STRING_EXPR (id, none, s, none, Some d) );
    ( "QUOTED_STRING_ITEM",
      Array.length quoted,
      fun v ->
        let id, s, d = pick quoted v in
        QUOTED_STRING_ITEM (id, none, s, none, Some d) );
    ("COMMENT", 1, fun _ -> COMMENT (" c ", none));
    ("DOCSTRING", 1, fun _ -> DOCSTRING (Docstrings.docstring " d " none)) ]

let name = function
  | CHAR _ -> "CHAR"
  | HASH_CHAR _ -> "HASH_CHAR"
  | FLOAT _ -> "FLOAT"
  | HASH_FLOAT _ -> "HASH_FLOAT"
  | INT _ -> "INT"
  | HASH_INT _ -> "HASH_INT"
  | DOTOP _ -> "DOTOP"
  | LETOP _ -> "LETOP"
  | ANDOP _ -> "ANDOP"
  | INFIXOP0 _ -> "INFIXOP0"
  | INFIXOP1 _ -> "INFIXOP1"
  | INFIXOP2 _ -> "INFIXOP2"
  | INFIXOP3 _ -> "INFIXOP3"
  | INFIXOP4 _ -> "INFIXOP4"
  | LABEL _ -> "LABEL"
  | OPTLABEL _ -> "OPTLABEL"
  | LIDENT _ -> "LIDENT"
  | UIDENT _ -> "UIDENT"
  | PREFIXOP _ -> "PREFIXOP"
  | HASHOP _ -> "HASHOP"
  | STRING _ -> "STRING"
  | QUOTED_STRING_EXPR _ -> "QUOTED_STRING_EXPR"
  | QUOTED_STRING_ITEM _ -> "QUOTED_STRING_ITEM"
  | COMMENT _ -> "COMMENT"
  | DOCSTRING _ -> "DOCSTRING"
  | t -> fst (Hashtbl.find constant_names t)

let table : (string, int * (int -> token)) Hashtbl.t =
  let h = Hashtbl.create 200 in
  List.iter (fun (n, t, _) -> Hashtbl.replace h n (1, fun _ -> t)) constants;
  List.iter (fun (n, k, f) -> Hashtbl.replace h n (k, f)) with_payload;
  h

let all_names =
  Hashtbl.fold (fun n _ acc -> n :: acc) table [] |> List.sort compare

let exists n = Hashtbl.mem table n

let variants n = fst (Hashtbl.find table n)

let make n v = snd (Hashtbl.find table n) v

let char_lit c = Printf.sprintf "%C" c

let modifier = function None -> "" | Some c -> String.make 1 c

let quoted_text ~prefix id s d =
  Printf.sprintf "{%s%s%s|%s|%s}" prefix id (if d = "" then "" else " " ^ d) s d

(* Concrete syntax of a token. *)
let text = function
  | CHAR c -> char_lit c
  | HASH_CHAR c -> "#" ^ char_lit c
  | FLOAT (f, m) | INT (f, m) -> f ^ modifier m
  | HASH_FLOAT (f, m) | HASH_INT (f, m) -> "#" ^ f ^ modifier m
  | DOTOP s -> "." ^ s
  | LETOP s
  | ANDOP s
  | INFIXOP0 s
  | INFIXOP1 s
  | INFIXOP2 s
  | INFIXOP3 s
  | INFIXOP4 s
  | PREFIXOP s
  | HASHOP s
  | LIDENT s
  | UIDENT s ->
    s
  | LABEL s -> "~" ^ s ^ ":"
  | OPTLABEL s -> "?" ^ s ^ ":"
  | STRING (s, _, None) -> Printf.sprintf "%S" s
  | STRING (s, _, Some d) -> Printf.sprintf "{%s|%s|%s}" d s d
  | QUOTED_STRING_EXPR (id, _, s, _, d) ->
    quoted_text ~prefix:"%" id s (Option.value d ~default:"")
  | QUOTED_STRING_ITEM (id, _, s, _, d) ->
    quoted_text ~prefix:"%%" id s (Option.value d ~default:"")
  | COMMENT (s, _) -> "(*" ^ s ^ "*)"
  | DOCSTRING ds -> "(**" ^ Docstrings.docstring_body ds ^ "*)"
  | t -> snd (Hashtbl.find constant_names t)

(* Fix the locations that some payloads carry, given the start position of the
   token, as the lexer computes them. *)
let place t (start : Lexing.position) =
  let at n = { start with pos_cnum = start.pos_cnum + n } in
  let loc a b =
    { Location.loc_start = at a; loc_end = at b; loc_ghost = false }
  in
  match t with
  | STRING (s, _, None) -> STRING (s, loc 1 (1 + String.length s), None)
  | STRING (s, _, Some d) ->
    let o = 2 + String.length d in
    STRING (s, loc o (o + String.length s), Some d)
  | QUOTED_STRING_EXPR (id, _, s, _, d) | QUOTED_STRING_ITEM (id, _, s, _, d)
    -> (
    let shift = match t with QUOTED_STRING_ITEM _ -> 3 | _ -> 2 in
    let dl =
      match d with None | Some "" -> 0 | Some d -> 1 + String.length d
    in
    let o = shift + String.length id + dl + 1 in
    let idloc = loc shift (shift + String.length id) in
    let sloc = loc o (o + String.length s) in
    match t with
    | QUOTED_STRING_ITEM _ -> QUOTED_STRING_ITEM (id, idloc, s, sloc, d)
    | _ -> QUOTED_STRING_EXPR (id, idloc, s, sloc, d))
  | COMMENT (s, _) -> COMMENT (s, loc 0 (4 + String.length s))
  | DOCSTRING ds ->
    let body = Docstrings.docstring_body ds in
    DOCSTRING (Docstrings.docstring body (loc 0 (5 + String.length body)))
  | t -> t

(* A located token, as the parser sees it. *)
type located =
  { tok : token;
    startp : Lexing.position;
    endp : Lexing.position
  }

let fname = "_none_"

let start_pos =
  { Lexing.pos_fname = fname; pos_lnum = 1; pos_bol = 0; pos_cnum = 0 }

(* Lay out tokens on lines of at most about 72 columns, separated by single
   spaces (none before [HASH_SUFFIX], as the lexer requires), and compute their
   positions. Returns the text and the located tokens. *)
let layout (toks : token list) =
  let b = Buffer.create 256 in
  let lnum = ref 1 and bol = ref 0 in
  let pos () =
    { Lexing.pos_fname = fname;
      pos_lnum = !lnum;
      pos_bol = !bol;
      pos_cnum = Buffer.length b
    }
  in
  let located =
    List.map
      (fun tok ->
        let s = text tok in
        (match tok with
        | HASH_SUFFIX | EOF -> ()
        | _ ->
          if Buffer.length b - !bol + String.length s > 72
          then begin
            Buffer.add_char b '\n';
            incr lnum;
            bol := Buffer.length b
          end
          else if Buffer.length b > !bol
          then Buffer.add_char b ' ');
        let startp = pos () in
        let tok = place tok startp in
        Buffer.add_string b s;
        if tok = EOL
        then begin
          incr lnum;
          bol := Buffer.length b
        end;
        { tok; startp; endp = pos () })
      toks
  in
  Buffer.contents b, Array.of_list located

let render toks = fst (layout toks)
