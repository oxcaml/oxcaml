(* Running parsers on inputs, and comparing what they do. *)

type _ entry =
  | Implementation : Parsetree.structure entry
  | Interface : Parsetree.signature entry
  | Toplevel_phrase : Parsetree.toplevel_phrase entry
  | Use_file : Parsetree.toplevel_phrase list entry
  | Module_type : Parsetree.module_type entry
  | Module_expr : Parsetree.module_expr entry
  | Core_type : Parsetree.core_type entry
  | Expression : Parsetree.expression entry
  | Pattern : Parsetree.pattern entry
  | Constr_longident : Longident.t entry
  | Val_longident : Longident.t entry
  | Mty_longident : Longident.t entry
  | Mod_ext_longident : Longident.t entry
  | Mod_longident : Longident.t entry
  | Any_longident : Longident.t entry
  | Unprefixed_compilation_unit : Compilation_unit.t entry

type any_entry = E : 'a entry -> any_entry

let all_entries =
  [ E Implementation;
    E Interface;
    E Toplevel_phrase;
    E Use_file;
    E Module_type;
    E Module_expr;
    E Core_type;
    E Expression;
    E Pattern;
    E Constr_longident;
    E Val_longident;
    E Mty_longident;
    E Mod_ext_longident;
    E Mod_longident;
    E Any_longident;
    E Unprefixed_compilation_unit ]

(* The names of the start symbols in parser.mly. *)
let entry_name : type a. a entry -> string = function
  | Implementation -> "implementation"
  | Interface -> "interface"
  | Toplevel_phrase -> "toplevel_phrase"
  | Use_file -> "use_file"
  | Module_type -> "parse_module_type"
  | Module_expr -> "parse_module_expr"
  | Core_type -> "parse_core_type"
  | Expression -> "parse_expression"
  | Pattern -> "parse_pattern"
  | Constr_longident -> "parse_constr_longident"
  | Val_longident -> "parse_val_longident"
  | Mty_longident -> "parse_mty_longident"
  | Mod_ext_longident -> "parse_mod_ext_longident"
  | Mod_longident -> "parse_mod_longident"
  | Any_longident -> "parse_any_longident"
  | Unprefixed_compilation_unit -> "parse_unprefixed_compilation_unit"

let entry_of_name n = List.find (fun (E e) -> entry_name e = n) all_entries

type token_fn = Lexing.lexbuf -> Parser_token.token

type 'a parser = token_fn -> Lexing.lexbuf -> 'a

type subject =
  { name : string;
    parse : 'a. 'a entry -> 'a parser
  }

type recovering =
  { rname : string;
    recover : 'a. 'a entry -> ('a * exn list) parser
  }

let menhir =
  let parse : type a. a entry -> a parser = function
    | Implementation -> Menhir_parser.implementation
    | Interface -> Menhir_parser.interface
    | Toplevel_phrase -> Menhir_parser.toplevel_phrase
    | Use_file -> Menhir_parser.use_file
    | Module_type -> Menhir_parser.parse_module_type
    | Module_expr -> Menhir_parser.parse_module_expr
    | Core_type -> Menhir_parser.parse_core_type
    | Expression -> Menhir_parser.parse_expression
    | Pattern -> Menhir_parser.parse_pattern
    | Constr_longident -> Menhir_parser.parse_constr_longident
    | Val_longident -> Menhir_parser.parse_val_longident
    | Mty_longident -> Menhir_parser.parse_mty_longident
    | Mod_ext_longident -> Menhir_parser.parse_mod_ext_longident
    | Mod_longident -> Menhir_parser.parse_mod_longident
    | Any_longident -> Menhir_parser.parse_any_longident
    | Unprefixed_compilation_unit ->
      Menhir_parser.parse_unprefixed_compilation_unit
  in
  { name = "menhir"; parse }

let hand =
  let parse : type a. a entry -> a parser = function
    | Implementation -> Parser.implementation
    | Interface -> Parser.interface
    | Toplevel_phrase -> Parser.toplevel_phrase
    | Use_file -> Parser.use_file
    | Module_type -> Parser.parse_module_type
    | Module_expr -> Parser.parse_module_expr
    | Core_type -> Parser.parse_core_type
    | Expression -> Parser.parse_expression
    | Pattern -> Parser.parse_pattern
    | Constr_longident -> Parser.parse_constr_longident
    | Val_longident -> Parser.parse_val_longident
    | Mty_longident -> Parser.parse_mty_longident
    | Mod_ext_longident -> Parser.parse_mod_ext_longident
    | Mod_longident -> Parser.parse_mod_longident
    | Any_longident -> Parser.parse_any_longident
    | Unprefixed_compilation_unit -> Parser.parse_unprefixed_compilation_unit
  in
  { name = "hand"; parse }

let hand_recovering =
  let recover : type a. a entry -> (a * exn list) parser = function
    | Implementation -> Parser.Recovering.implementation
    | Interface -> Parser.Recovering.interface
    | Toplevel_phrase -> Parser.Recovering.toplevel_phrase
    | Use_file -> Parser.Recovering.use_file
    | Module_type -> Parser.Recovering.parse_module_type
    | Module_expr -> Parser.Recovering.parse_module_expr
    | Core_type -> Parser.Recovering.parse_core_type
    | Expression -> Parser.Recovering.parse_expression
    | Pattern -> Parser.Recovering.parse_pattern
    | Constr_longident -> Parser.Recovering.parse_constr_longident
    | Val_longident -> Parser.Recovering.parse_val_longident
    | Mty_longident -> Parser.Recovering.parse_mty_longident
    | Mod_ext_longident -> Parser.Recovering.parse_mod_ext_longident
    | Mod_longident -> Parser.Recovering.parse_mod_longident
    | Any_longident -> Parser.Recovering.parse_any_longident
    | Unprefixed_compilation_unit ->
      Parser.Recovering.parse_unprefixed_compilation_unit
  in
  { rname = "hand"; recover }

(* Printing trees. *)

module Generic = struct
  (* A generic printer and differ for values without a Printast printer, and for
     differences that Printast does not show (e.g. [loc_stack]). *)

  let rec print depth ppf (v : Obj.t) =
    if Obj.is_int v
    then Format.fprintf ppf "%d" (Obj.obj v : int)
    else
      let tag = Obj.tag v in
      if tag = Obj.string_tag
      then Format.fprintf ppf "%S" (Obj.obj v)
      else if tag = Obj.double_tag
      then Format.fprintf ppf "%h" (Obj.obj v : float)
      else if tag >= Obj.no_scan_tag
      then Format.fprintf ppf "<abstract>"
      else if depth = 0
      then Format.fprintf ppf "..."
      else begin
        Format.fprintf ppf "@[<hv 2>{%d:" tag;
        for i = 0 to Obj.size v - 1 do
          Format.fprintf ppf "@ %a" (print (depth - 1)) (Obj.field v i)
        done;
        Format.fprintf ppf "}@]"
      end

  (* The path to the first difference, and the two subterms there. *)
  let rec diff path (a : Obj.t) (b : Obj.t) =
    if Obj.is_int a || Obj.is_int b
    then if a == b then None else Some (List.rev path, a, b)
    else if Obj.tag a <> Obj.tag b || Obj.size a <> Obj.size b
    then Some (List.rev path, a, b)
    else if Obj.tag a >= Obj.no_scan_tag
    then if compare a b = 0 then None else Some (List.rev path, a, b)
    else
      let rec fields i =
        if i = Obj.size a
        then None
        else
          match diff (i :: path) (Obj.field a i) (Obj.field b i) with
          | None -> fields (i + 1)
          | d -> d
      in
      fields 0

  let describe a b =
    match diff [] (Obj.repr a) (Obj.repr b) with
    | None -> "no difference"
    | Some (path, x, y) ->
      Format.asprintf "@[<v>at path %s:@,  expected %a@,  got      %a@]"
        (String.concat "." (List.map string_of_int path))
        (print 6) x (print 6) y
end

let print_tree : type a. a entry -> Format.formatter -> a -> unit =
 fun e ppf v ->
  let open Ast_helper in
  let name = Location.mknoloc "_" in
  match e with
  | Implementation -> Printast.implementation ppf v
  | Interface -> Printast.interface ppf v
  | Toplevel_phrase -> Printast.top_phrase ppf v
  | Use_file -> List.iter (Printast.top_phrase ppf) v
  | Module_type ->
    Printast.interface ppf (Sg.mk [Sig.modtype (Mtd.mk ~typ:v name)])
  | Module_expr ->
    Printast.implementation ppf
      [Str.module_ (Mb.mk (Location.mknoloc (Some "_")) v)]
  | Core_type -> Printast.core_type 0 ppf v
  | Expression -> Printast.expression 0 ppf v
  | Pattern -> Printast.pattern 0 ppf v
  | Constr_longident -> Generic.print 100 ppf (Obj.repr v)
  | Val_longident -> Generic.print 100 ppf (Obj.repr v)
  | Mty_longident -> Generic.print 100 ppf (Obj.repr v)
  | Mod_ext_longident -> Generic.print 100 ppf (Obj.repr v)
  | Mod_longident -> Generic.print 100 ppf (Obj.repr v)
  | Any_longident -> Generic.print 100 ppf (Obj.repr v)
  | Unprefixed_compilation_unit -> Generic.print 100 ppf (Obj.repr v)

(* Inputs. *)

type input =
  | Tokens of Tok.located array
    (* After the last token, the token function returns [EOF]. *)
  | Text of
      { name : string;
        contents : string
      }

let input_text = function
  | Tokens toks ->
    (* Re-layout is not needed: the tokens were laid out by [Tok.layout]. *)
    let b = Buffer.create 256 in
    let line = ref 1 in
    Array.iter
      (fun { Tok.tok; startp; _ } ->
        while !line < startp.Lexing.pos_lnum do
          Buffer.add_char b '\n';
          incr line
        done;
        let col = startp.pos_cnum - startp.pos_bol in
        let cur =
          Buffer.length b
          - try String.rindex (Buffer.contents b) '\n' + 1 with Not_found -> 0
        in
        if col > cur
        then Buffer.add_string b (String.make (col - cur) ' ')
        else if cur > 0 && tok <> Parser_token.HASH_SUFFIX
        then Buffer.add_char b ' ';
        Buffer.add_string b (Tok.text tok))
      toks;
    Buffer.contents b
  | Text { contents; _ } -> contents

let of_tokens toks = Tokens (snd (Tok.layout toks))

(* Flags read by the semantic actions. *)

type config =
  { app_funct : bool;
    unsafe : bool;
    layouts : bool
  }

let default_config = { app_funct = true; unsafe = false; layouts = true }

let alt_config = { app_funct = false; unsafe = true; layouts = false }

let config_name c =
  if c = default_config
  then "default flags"
  else
    String.concat ","
      (List.filter_map
         (fun (b, s) -> if b then Some s else None)
         [ not c.app_funct, "-no-app-funct";
           c.unsafe, "-unsafe";
           not c.layouts, "-no-extension layouts" ])

let apply_config c =
  Clflags.applicative_functors := c.app_funct;
  Clflags.unsafe := c.unsafe;
  if c.layouts
  then Language_extension.enable Layouts Language_extension.Stable
  else Language_extension.disable Layouts

(* Timeouts, so that a parser that loops is reported rather than hanging. *)

external alarm : int -> unit = "parser_equivalence_alarm"

exception Timeout

let () = Sys.set_signal Sys.sigalrm (Sys.Signal_handle (fun _ -> raise Timeout))

let timeout = ref 10

let with_timeout f =
  alarm !timeout;
  match f () with
  | v ->
    alarm 0;
    v
  | exception e ->
    alarm 0;
    raise e

(* Running a parser. *)

type warning = Location.t * Warnings.t

type outcome =
  | Accept of
      { tree : Obj.t;
        print : Format.formatter -> unit;
        warnings : warning list
      }
  | Eof (* [End_of_file], for [toplevel_phrase] at the end of the input *)
  | Reject of exn
  | Crash of exn

type run =
  { outcome : outcome;
    consumed : int; (* number of calls to the token function *)
    tokens : Tok.located list; (* the tokens returned, in order *)
    stderr : string; (* what was printed, e.g. by [Misc.fatal_error] *)
    step_exns : exn option list
        (* for toplevel readings, the exception of each step *)
  }

let drain_lexer () =
  let lb = Lexing.from_string "" in
  let rec go n =
    if n > 0
    then
      match Lexer.token lb with
      | Parser_token.EOF -> ()
      | _ -> go (n - 1)
      | exception _ -> ()
  in
  go 3

let is_syntax_error = function
  | Syntaxerr.Error _ | Syntaxerr.Escape_error | Parsing.Parse_error
  | Lexer.Error _ ->
    true
  | _ -> false

let exn_name_of exn =
  let s = Printexc.to_string exn in
  match String.index_opt s '(' with
  | Some i -> String.trim (String.sub s 0 i)
  | None -> s

(* Capture the warnings emitted while running [f], and what is printed on
   [Format.err_formatter] (by [Misc.fatal_error], which semantic actions may
   call). *)
let capturing f =
  let warnings = ref [] in
  let err = Buffer.create 16 in
  let saved_reporter = !Location.warning_reporter in
  (Location.warning_reporter
     := fun loc w ->
          warnings := (loc, w) :: !warnings;
          None);
  let saved_err =
    Format.pp_get_formatter_out_functions Format.err_formatter ()
  in
  Format.pp_set_formatter_out_functions Format.err_formatter
    { saved_err with
      out_string = (fun s pos len -> Buffer.add_substring err s pos len);
      out_flush = ignore;
      out_newline = ignore;
      out_spaces = ignore;
      out_indent = ignore
    };
  let finish () =
    Location.warning_reporter := saved_reporter;
    Format.pp_print_flush Format.err_formatter ();
    Format.pp_set_formatter_out_functions Format.err_formatter saved_err
  in
  match f warnings with
  | v ->
    finish ();
    v, Buffer.contents err
  | exception e ->
    finish ();
    raise e

let run_parser (type a) ~config (e : a entry) (p : a parser) input =
  apply_config config;
  Docstrings.init ();
  Lexer.init ();
  Lexer.reset_syntax_mode ();
  drain_lexer ();
  let count = ref 0 in
  let tokens = ref [] in
  let lexbuf, tokfn =
    match input with
    | Tokens toks ->
      let lexbuf = Lexing.from_string "" in
      let n = Array.length toks in
      let endp = if n = 0 then Tok.start_pos else toks.(n - 1).endp in
      let eof = { Tok.tok = Parser_token.EOF; startp = endp; endp } in
      lexbuf.lex_curr_p <- Tok.start_pos;
      ( lexbuf,
        fun (lb : Lexing.lexbuf) ->
          let i = !count in
          incr count;
          let t = if i < n then toks.(i) else eof in
          tokens := t :: !tokens;
          lb.lex_start_p <- t.startp;
          lb.lex_curr_p <- t.endp;
          t.tok )
    | Text { name; contents } ->
      let lexbuf = Lexing.from_string contents in
      Location.init lexbuf name;
      Location.input_name := name;
      ( lexbuf,
        fun (lb : Lexing.lexbuf) ->
          incr count;
          let tok = Lexer.token lb in
          tokens
            := { Tok.tok; startp = lb.lex_start_p; endp = lb.lex_curr_p }
               :: !tokens;
          tok )
  in
  let outcome, stderr =
    capturing (fun warnings ->
        match
          with_timeout (fun () ->
              let tree = p tokfn lexbuf in
              Docstrings.warn_bad_docstrings ();
              tree)
        with
        | tree ->
          let print ppf = print_tree e ppf tree in
          Accept { tree = Obj.repr tree; print; warnings = List.rev !warnings }
        | exception End_of_file -> Eof
        | exception exn when is_syntax_error exn -> Reject exn
        | exception exn -> Crash exn)
  in
  drain_lexer ();
  { outcome;
    consumed = !count;
    tokens = List.rev !tokens;
    stderr;
    step_exns = []
  }

(* The toplevel: [Parse.toplevel_phrase] for the hand-written parser, and for
   other parsers, a copy of what [Parse.wrap] does when the input is the
   toplevel: after a syntax error, skip to the next [;;]. *)
let toplevel_driver ?(skip_lexer_errors = false) ?(extra_phrases = 0)
    (p : Parsetree.toplevel_phrase parser) =
  let open Parser_token in
  let last_token = ref EOF in
  let token lexbuf =
    let t = Lexer.token lexbuf in
    last_token := t;
    t
  in
  let rec skip_phrase lexbuf =
    match token lexbuf with
    | SEMISEMI | EOF -> ()
    | _ -> skip_phrase lexbuf
    | exception
        Lexer.Error
          ( ( Lexer.Unterminated_comment _ | Lexer.Unterminated_string
            | Lexer.Reserved_sequence _ | Lexer.Unterminated_string_in_comment _
            | Lexer.Illegal_character _ ),
            _ ) ->
      skip_phrase lexbuf
    | exception Lexer.Error _ when skip_lexer_errors -> skip_phrase lexbuf
  in
  (* For the self-tests: skip more phrases than the toplevel does. *)
  let skip_phrase lexbuf =
    skip_phrase lexbuf;
    for _ = 1 to extra_phrases do
      if !last_token <> EOF then skip_phrase lexbuf
    done
  in
  let maybe_skip_phrase lexbuf =
    match !last_token with SEMISEMI | EOF -> () | _ -> skip_phrase lexbuf
  in
  fun lexbuf ->
    try
      Docstrings.init ();
      Lexer.init ();
      let ast = p token lexbuf in
      Parsing.clear_parser ();
      Docstrings.warn_bad_docstrings ();
      last_token := EOF;
      ast
    with
    | Lexer.Error (Lexer.Illegal_character _, _) as err ->
      skip_phrase lexbuf;
      raise err
    | Syntaxerr.Error _ as err ->
      maybe_skip_phrase lexbuf;
      raise err
    | Parsing.Parse_error | Syntaxerr.Escape_error ->
      let loc = Location.curr lexbuf in
      maybe_skip_phrase lexbuf;
      raise (Syntaxerr.Error (Syntaxerr.Other loc))

type step =
  | Phrase of Parsetree.toplevel_phrase * Lexing.position
  | Failed of string * Lexing.position

let fmt_resume ppf (p : Lexing.position) =
  (* Printed like a location, so that clustering abstracts it. *)
  Format.fprintf ppf "(%s[%d,%d+%d]..[%d,%d+%d])" p.pos_fname p.pos_lnum
    p.pos_bol (p.pos_cnum - p.pos_bol) p.pos_lnum p.pos_bol
    (p.pos_cnum - p.pos_bol)

(* Read a text as the toplevel does: phrase after phrase until [End_of_file],
   going on after errors. The result is the list of phrases and errors, each
   with the position where reading resumes. *)
let run_toplevel ~config (driver : Lexing.lexbuf -> Parsetree.toplevel_phrase)
    input =
  apply_config config;
  Lexer.init ();
  Lexer.reset_syntax_mode ();
  drain_lexer ();
  let contents = input_text input in
  let saved_input_name = !Location.input_name in
  Location.input_name := "//toplevel//";
  let lexbuf = Lexing.from_string contents in
  Location.init lexbuf "//toplevel//";
  let exns = ref [] in
  let outcome, stderr =
    capturing (fun warnings ->
        let rec loop acc n =
          if n > 1000
          then List.rev acc
          else
            match with_timeout (fun () -> driver lexbuf) with
            | ph ->
              exns := None :: !exns;
              loop (Phrase (ph, lexbuf.lex_curr_p) :: acc) (n + 1)
            | exception End_of_file -> List.rev acc
            | exception Timeout ->
              exns := Some Timeout :: !exns;
              List.rev (Failed ("Timeout", lexbuf.lex_curr_p) :: acc)
            | exception e -> (
              exns := Some e :: !exns;
              let step = Failed (exn_name_of e, lexbuf.lex_curr_p) in
              match acc with
              | Failed (_, p) :: _ when p = lexbuf.lex_curr_p ->
                (* No progress. *)
                List.rev (step :: acc)
              | _ -> loop (step :: acc) (n + 1))
        in
        let steps = loop [] 0 in
        let print ppf =
          List.iteri
            (fun i -> function
              | Phrase (ph, p) ->
                Format.fprintf ppf "step %d: phrase, then resumes at %a@\n"
                  (i + 1) fmt_resume p;
                Printast.top_phrase ppf ph
              | Failed (e, p) ->
                Format.fprintf ppf "step %d: %s, then resumes at %a@\n" (i + 1)
                  e fmt_resume p)
            steps
        in
        Accept { tree = Obj.repr steps; print; warnings = List.rev !warnings })
  in
  Location.input_name := saved_input_name;
  drain_lexer ();
  { outcome; consumed = 0; tokens = []; stderr; step_exns = List.rev !exns }

(* Describing outcomes and differences. *)

let exn_name exn =
  let s = Printexc.to_string exn in
  match String.index_opt s '(' with
  | Some i -> String.trim (String.sub s 0 i)
  | None -> s

(* The location of an error, as reported (for [Unclosed], the location of the
   missing closing delimiter, not of the opening one). *)
let error_location exn =
  match Location.error_of_exn exn with
  | Some (`Ok r) -> Some r.Location.main.loc
  | Some `Already_displayed | None -> (
    match exn with
    | Syntaxerr.Error err -> Some (Syntaxerr.location_of_error err)
    | Lexer.Error (_, loc) -> Some loc
    | _ -> None)

let string_of_loc (loc : Location.t) =
  Printf.sprintf "%d:%d-%d:%d%s" loc.loc_start.pos_lnum
    (loc.loc_start.pos_cnum - loc.loc_start.pos_bol)
    loc.loc_end.pos_lnum
    (loc.loc_end.pos_cnum - loc.loc_end.pos_bol)
    (if loc.loc_ghost then " ghost" else "")

(* [Parse] registers the printer of [Syntaxerr.Error]. *)
let _link_parse = Parse.implementation

(* The message of an error, without locations, for clustering. *)
let exn_message exn =
  match Location.error_of_exn exn with
  | Some (`Ok err) -> (
    let s = Format.asprintf "%a" Location.print_report err in
    let lines =
      String.split_on_char '\n' s
      |> List.filter (fun l ->
          String.trim l <> ""
          && not (String.length l >= 5 && String.sub l 0 5 = "File "))
    in
    (* The report may quote the source: prefer the line of the message. *)
    let is_error l =
      let l = String.trim l in
      String.length l >= 6 && String.sub l 0 6 = "Error:"
    in
    match List.find_opt is_error lines, lines with
    | Some l, _ | None, l :: _ -> String.trim l
    | None, [] -> exn_name exn)
  | Some `Already_displayed | None -> exn_name exn

let describe_exn exn =
  match error_location exn with
  | Some loc ->
    Printf.sprintf "%s at %s: %s" (exn_name exn) (string_of_loc loc)
      (exn_message exn)
  | None -> Printexc.to_string exn

let describe_outcome = function
  | Accept _ -> "accepts"
  | Eof -> "raises End_of_file"
  | Reject exn -> "rejects (" ^ describe_exn exn ^ ")"
  | Crash exn -> "crashes (" ^ Printexc.to_string exn ^ ")"

let lines s = String.split_on_char '\n' s

(* A line of Printast output without its locations and string literals, and the
   locations, with their ghostness. *)
let split_line line =
  let n = String.length line in
  let b = Buffer.create n in
  let locs = ref [] in
  let rec go i =
    if i < n
    then
      match line.[i] with
      | '"' ->
        let rec close j =
          if j >= n
          then n
          else if line.[j] = '\\'
          then close (j + 2)
          else if line.[j] = '"'
          then j + 1
          else close (j + 1)
        in
        Buffer.add_string b "S";
        go (close (i + 1))
      | '(' -> (
        match String.index_from_opt line i ')' with
        | Some j
          when let sub = String.sub line i (j - i) in
               let rec has k =
                 k + 4 <= String.length sub
                 && (String.sub sub k 4 = "]..[" || has (k + 1))
               in
               has 0 ->
          let ghost = j + 7 <= n && String.sub line (j + 1) 6 = " ghost" in
          let loc = String.sub line (i + 1) (j - i - 1) in
          let dots =
            let rec find k =
              if String.sub loc k 2 = ".." then k else find (k + 1)
            in
            find 0
          in
          locs
            := ( String.sub loc 0 dots,
                 String.sub loc (dots + 2) (String.length loc - dots - 2),
                 ghost )
               :: !locs;
          Buffer.add_string b "LOC";
          go (if ghost then j + 7 else j + 1)
        | _ ->
          Buffer.add_char b '(';
          go (i + 1))
      | c ->
        Buffer.add_char b c;
        go (i + 1)
  in
  go 0;
  String.trim (Buffer.contents b), List.rev !locs

let first_word s =
  match String.index_opt s ' ' with Some i -> String.sub s 0 i | None -> s

(* The clustering key of a difference between two printed trees, from the first
   differing lines and the line after the first one. *)
let tree_key (la, la_next) (lb, _) =
  let na, locs_a = split_line la and nb, locs_b = split_line lb in
  let next, _ = split_line la_next in
  if na = nb
  then
    let parts =
      List.concat
        (List.map2
           (fun (s1, e1, g1) (s2, e2, g2) ->
             List.filter_map Fun.id
               [ (if s1 <> s2 then Some "start" else None);
                 (if e1 <> e2 then Some "end" else None);
                 (if g1 <> g2 then Some "ghost" else None) ])
           locs_a
           (if List.length locs_b = List.length locs_a then locs_b else locs_a))
    in
    if parts = []
    then "string in " ^ first_word na
    else
      Printf.sprintf "location (%s) of %s [%s]"
        (String.concat "+" (List.sort_uniq compare parts))
        (first_word na) (first_word next)
  else if
    first_word na = first_word nb
    && String.length na > 0
    && String.length nb > 0
    &&
    let strip s = String.concat "" (String.split_on_char 'S' s) in
    strip na = strip nb
  then "string in " ^ first_word na
  else na ^ "  vs  " ^ nb

(* A diff of two printed trees: the region between their common prefix and
   suffix, with a few lines of context, and the first differing lines. *)
let text_diff a b =
  let a = Array.of_list (lines a) and b = Array.of_list (lines b) in
  let na = Array.length a and nb = Array.length b in
  let p = ref 0 in
  while !p < na && !p < nb && a.(!p) = b.(!p) do
    incr p
  done;
  let s = ref 0 in
  while !s < na - !p && !s < nb - !p && a.(na - 1 - !s) = b.(nb - 1 - !s) do
    incr s
  done;
  if !p = na && !p = nb
  then None
  else begin
    let buf = Buffer.create 1024 in
    let ctx = 3 and limit = 40 in
    for i = max 0 (!p - ctx) to !p - 1 do
      Printf.bprintf buf "  %s\n" a.(i)
    done;
    let show prefix arr lo hi =
      for i = lo to min hi (lo + limit) - 1 do
        Printf.bprintf buf "%s %s\n" prefix arr.(i)
      done;
      let more = hi - lo - limit in
      if more > 0 then Printf.bprintf buf "%s ... (%d more)\n" prefix more
    in
    let ma = na - !s - !p and mb = nb - !s - !p in
    if ma * mb <= 250_000
    then begin
      (* A line diff of the middle parts, by longest common subsequence. *)
      let lcs = Array.make_matrix (ma + 1) (mb + 1) 0 in
      for i = ma - 1 downto 0 do
        for j = mb - 1 downto 0 do
          lcs.(i).(j)
            <- (if a.(!p + i) = b.(!p + j)
                then 1 + lcs.(i + 1).(j + 1)
                else max lcs.(i + 1).(j) lcs.(i).(j + 1))
        done
      done;
      let out = ref 0 in
      let emit prefix l =
        incr out;
        if !out <= 3 * limit then Printf.bprintf buf "%s %s\n" prefix l
      in
      let rec walk i j =
        if i < ma && j < mb && a.(!p + i) = b.(!p + j)
        then begin
          emit " " a.(!p + i);
          walk (i + 1) (j + 1)
        end
        else if j < mb && (i = ma || lcs.(i).(j + 1) >= lcs.(i + 1).(j))
        then begin
          emit "+" b.(!p + j);
          walk i (j + 1)
        end
        else if i < ma
        then begin
          emit "-" a.(!p + i);
          walk (i + 1) j
        end
      in
      walk 0 0;
      if !out > 3 * limit
      then Printf.bprintf buf "  ... (%d more lines)\n" (!out - (3 * limit))
    end
    else begin
      show "-" a !p (na - !s);
      show "+" b !p (nb - !s)
    end;
    for i = na - !s to min na (na - !s + ctx) - 1 do
      Printf.bprintf buf "  %s\n" a.(i)
    done;
    let line arr n i = if i < n then arr.(i) else "<nothing>" in
    Some
      ( Buffer.contents buf,
        (line a na !p, line a na (!p + 1)),
        (line b nb !p, line b nb (!p + 1)) )
  end

type failure =
  { kind : string;
    key : string; (* failures with the same key are assumed to share a cause *)
    detail : string
  }

let print_to_string f = Format.asprintf "%t" f

let warning_id w =
  match Warnings.report w with
  | `Active { Warnings.id; _ } -> id
  | `Inactive -> "inactive"

let warning_text (loc, w) =
  Printf.sprintf "warning %s at %s" (warning_id w) (string_of_loc loc)

(* Compare two accepted results. *)
let compare_accepted ~name (ta, pa, wa) (tb, pb, wb) =
  let tree_failure =
    let equal = try ta = tb with Invalid_argument _ -> false in
    if equal
    then None
    else
      let sa = print_to_string pa and sb = print_to_string pb in
      match text_diff sa sb with
      | Some (d, la, lb) ->
        Some
          { kind = "different trees";
            key = tree_key la lb;
            detail = Printf.sprintf "Printast diff (- menhir, + %s):\n%s" name d
          }
      | None ->
        let d = Generic.describe ta tb in
        let key =
          match Generic.diff [] ta tb with
          | Some (_, x, y) ->
            let rec shape depth v =
              if Obj.is_int v
              then "i"
              else if Obj.tag v = Obj.string_tag
              then "s"
              else if depth = 0 || Obj.tag v >= Obj.no_scan_tag
              then "_"
              else
                Printf.sprintf "%d{%s}" (Obj.tag v)
                  (String.concat ","
                     (List.init (Obj.size v) (fun i ->
                          shape (depth - 1) (Obj.field v i))))
            in
            Printf.sprintf "invisible in Printast: %s vs %s" (shape 2 x)
              (shape 2 y)
          | None -> "?"
        in
        Some
          { kind = "different trees";
            key;
            detail =
              "The trees differ in a way that Printast does not show (e.g. \
               loc_stack):\n" ^ d
          }
  in
  match tree_failure with
  | Some f -> Some f
  | None ->
    if wa = wb
    then None
    else
      let show ws = String.concat "; " (List.map warning_text ws) in
      Some
        { kind = "different warnings";
          key =
            "warnings "
            ^ String.concat "," (List.map (fun (_, w) -> warning_id w) wa)
            ^ " vs "
            ^ String.concat "," (List.map (fun (_, w) -> warning_id w) wb);
          detail =
            Printf.sprintf "menhir: [%s]\n%s: [%s]" (show wa) name (show wb)
        }

(* The grammatical context of the [i]-th token, for clustering: the state of the
   automaton in which that token is shifted, or in which it is found to be an
   error. *)
let lr_context (a : Automaton.t) e (tokens : Tok.located list) i =
  let terms =
    List.map
      (fun t ->
        match Automaton.terminal a (Tok.name t.Tok.tok) with
        | n -> n
        | exception Not_found -> -1)
      tokens
  in
  let rec go stack k = function
    | [] -> "end of input"
    | t :: rest -> (
      if t < 0
      then
        Printf.sprintf "unknown token in %s"
          (Automaton.describe_state a (List.hd stack))
      else
        let last = ref None in
        let visit d = last := Some d in
        match Lr.feed a ~visit stack t with
        | Lr.Error s ->
          if k >= i
          then
            Printf.sprintf "%s is an error in %s" a.terminals.(t)
              (Automaton.describe_state a (List.hd s))
          else "rejected earlier by the grammar"
        | Lr.Accepted -> "accepted"
        | Lr.Need_input s ->
          if k >= i
          then
            match !last with
            | Some d ->
              Printf.sprintf "%s shifted in %s" a.terminals.(t)
                (Automaton.describe_state a d.Lr.state)
            | None -> "?"
          else go s (k + 1) rest)
  in
  try go (Lr.start a (entry_name e)) 0 terms with _ -> "?"

(* The distance, in tokens, between the errors of two runs that both reject:
   between the start of the location of each error, or for errors without a
   location (Menhir's [Parsing.Parse_error]), the last token read. Counting the
   tokens read instead would penalise a parser that reads ahead after an error
   to choose its message. *)
let error_distance ~(menhir : run) ~(subject : run) em es =
  let tokens =
    if List.length subject.tokens > List.length menhir.tokens
    then subject.tokens
    else menhir.tokens
  in
  let index_of_pos (p : Lexing.position) =
    List.length
      (List.filter
         (fun (t : Tok.located) -> t.startp.pos_cnum < p.pos_cnum)
         tokens)
  in
  let index exn (r : run) =
    match error_location exn with
    | Some loc -> index_of_pos loc.loc_start
    | None -> r.consumed - 1
  in
  index es subject - index em menhir

(* Known differences, accepted and reported as information (unless
   [known_as_failures]). *)

let known_as_failures = ref false

(* (B) The hand-written parser reads ahead after a syntax error, up to [;;], to
   choose its message. In the toplevel, Menhir's reading raises instead a lexer
   error met while skipping to [;;] after the syntax error, and resumes reading
   after it. Two readings differ only in this way if, at each difference, the
   subject has a syntax error and Menhir a lexer error, the syntax error
   precedes the lexer error, which precedes the position [p] where the subject
   resumes, and Menhir's next steps up to [p] are all failures, except possibly
   the empty phrase made of the [;;] that ends at [p]: no phrase that Menhir
   parses is ignored. *)
let toplevel_lexer_error_pattern (m : (step * exn option) list)
    (s : (step * exn option) list) =
  let same (x, _) (y, _) = try x = y with Invalid_argument _ -> false in
  let resume = function Phrase (_, p) | Failed (_, p) -> p in
  let start e =
    Option.map
      (fun (l : Location.t) -> l.loc_start.pos_cnum)
      (Option.bind e error_location)
  in
  let rec align found m s =
    match m, s with
    | [], [] -> found
    | ( (Failed ("Lexer.Error", q0), lexer_error) :: m_rest,
        (Failed ("Syntaxerr.Error", p), syntax_error) :: s' ) -> (
      let ordered =
        match start syntax_error, start lexer_error with
        | Some a, Some b -> a < b && b <= p.pos_cnum
        | _ -> false
      in
      let rec drop = function
        | [] -> None
        | (x, _) :: rest -> (
          let q = resume x in
          match x with
          | _ when q.pos_cnum > p.pos_cnum -> None
          | Failed _ -> if q = p then Some rest else drop rest
          | Phrase (Parsetree.Ptop_def [], _) when q = p -> Some rest
          | Phrase _ -> None)
      in
      let m' =
        if not ordered
        then None
        else if q0 = p
        then Some m_rest
        else if q0.pos_cnum > p.pos_cnum
        then None
        else drop m_rest
      in
      match m' with Some m' -> align true m' s' | None -> false)
    | x :: m', y :: s' when same x y -> align found m' s'
    | _ -> false
  in
  align false m s

(* (C) In [parse_unprefixed_compilation_unit], Menhir checks that the names of
   instance arguments are unique when it reduces, before it finds a later syntax
   error, while the hand-written parser reports the syntax error. *)
let duplicate_instance_pattern (type a) (e : a entry) (m : run) (s : run) =
  let contains s sub =
    let n = String.length s and k = String.length sub in
    let rec go i = i + k <= n && (String.sub s i k = sub || go (i + 1)) in
    go 0
  in
  match e, m.outcome, s.outcome with
  | ( Unprefixed_compilation_unit,
      Crash Misc.Fatal_error,
      Reject (Syntaxerr.Error _) ) ->
    contains m.stderr "Names of instance arguments must be unique"
  | _ -> false

let known_difference (type a) ~phrases (e : a entry) (m : run) (s : run) =
  if !known_as_failures
  then None
  else
    match e, m.outcome, s.outcome with
    | Toplevel_phrase, Accept mt, Accept st
      when phrases
           && List.length m.step_exns
              = List.length (Obj.obj mt.tree : step list)
           && List.length s.step_exns
              = List.length (Obj.obj st.tree : step list)
           && toplevel_lexer_error_pattern
                (List.combine (Obj.obj mt.tree) m.step_exns)
                (List.combine (Obj.obj st.tree) s.step_exns) ->
      Some
        ( "toplevel resumption",
          "known difference (B): the toplevel resumes after a lexer error that \
           follows a syntax error (the subject reads ahead after errors)" )
    | _ ->
      if duplicate_instance_pattern e m s
      then
        Some
          ( "menhir crashes",
            "known difference (C): menhir crashes on duplicate instance \
             arguments where the subject reports a syntax error" )
      else None

(* Located tokens of a text, as the lexer produces them, if it lexes. *)
let lex_text name contents =
  Docstrings.init ();
  Lexer.init ();
  Lexer.reset_syntax_mode ();
  let lexbuf = Lexing.from_string contents in
  Location.init lexbuf name;
  let rec loop acc =
    match Lexer.token lexbuf with
    | Parser_token.EOF -> List.rev acc
    | tok ->
      loop
        ({ Tok.tok; startp = lexbuf.lex_start_p; endp = lexbuf.lex_curr_p }
        :: acc)
  in
  match loop [] with l -> Some (Array.of_list l) | exception _ -> None

(* (R3) When a bracket or a definition is not closed, the recovering parser ends
   it before a token that starts a line and is a definition or class field
   keyword, or is not indented more than the enclosing definition (the last one
   that starts a line with a keyword, or the first token), and reports the error
   there, while the strict parser reports an error later. Accepted if the strict
   error is at the end of the input or at a [;;] (the construct is indeed not
   closed before), or if the recovering parser also reports the strict error,
   after the one at the start of the line, or if Menhir accepts the tokens from
   the start of the line up to the next [;;], read on their own by the same
   entry point (the recovering parser reads them as a definition, which is
   valid). [tokens] are the tokens read by the strict parser, [errors] the
   errors of the recovering parser. *)
let line_start_recovery (type a) ~config (e : a entry) ~input
    ~(tokens : Tok.located list) ~strict_error ~errors =
  let open Parser_token in
  let keyword = function
    | LET | TYPE | MODULE | OPEN | INCLUDE | EXCEPTION | EXTERNAL | VAL | CLASS
    | KIND | LAW | METHOD | INHERIT | INITIALIZER | CONSTRAINT | LBRACKETATATAT
    | LBRACKETPERCENTPERCENT ->
      true
    | _ -> false
  in
  let toks = Array.of_list tokens in
  let n = Array.length toks in
  let find c =
    let rec go i =
      if i < n && toks.(i).startp.pos_cnum < c then go (i + 1) else i
    in
    go 0
  in
  let column i = toks.(i).startp.pos_cnum - toks.(i).startp.pos_bol in
  let starts_line i =
    i = 0 || toks.(i - 1).endp.pos_lnum < toks.(i).startp.pos_lnum
  in
  let enclosing_column i =
    let rec go k =
      if k <= 0
      then column 0
      else if keyword toks.(k).tok && starts_line k
      then column k
      else go (k - 1)
    in
    go (i - 1)
  in
  (* Whether Menhir accepts the input from the position [c] to the next [;;]. *)
  let valid_from c =
    let all =
      match input with
      | Tokens a -> Some a
      | Text { name; contents } -> lex_text name contents
    in
    match all with
    | None -> false
    | Some all -> (
      let n = Array.length all in
      let rec start k =
        if k < n && all.(k).Tok.startp.pos_cnum < c then start (k + 1) else k
      in
      let rec span acc k =
        if k >= n || all.(k).Tok.tok = SEMISEMI
        then List.rev acc
        else span (all.(k) :: acc) (k + 1)
      in
      match span [] (start 0) with
      | [] -> false
      | toks -> (
        match
          (run_parser ~config e (menhir.parse e) (Tokens (Array.of_list toks)))
            .outcome
        with
        | Accept _ -> true
        | Reject _ | Eof | Crash _ -> false))
  in
  let matches =
    match e, errors with
    | (Implementation | Interface | Use_file), first :: later -> (
      match error_location strict_error, error_location first with
      | Some ls, Some lr when lr.loc_start.pos_cnum < ls.loc_start.pos_cnum ->
        let i = find lr.loc_start.pos_cnum in
        let j = find ls.loc_start.pos_cnum in
        i < j && j < n
        && toks.(i).startp.pos_cnum = lr.loc_start.pos_cnum
        && starts_line i
        && (keyword toks.(i).tok || column i <= enclosing_column i)
        && ((match toks.(j).tok with EOF | SEMISEMI -> true | _ -> false)
           || List.mem strict_error later
           || valid_from toks.(i).startp.pos_cnum)
      | _ -> false)
    | _ -> false
  in
  if !known_as_failures || not matches
  then None
  else
    Some
      ( "recovery at a line start",
        "known difference (R3): the recovering parser ends a construct before \
         a line start, the strict parser reports the error later" )

(* Compare the run of a subject with the run of Menhir. Returns a failure, and
   for double rejections, the distance between the two errors in tokens. *)
let compare_runs (a : Automaton.t) ~name e ~(menhir : run) ~(subject : run) =
  let ctx i = lr_context a e menhir.tokens i in
  let ctx_s i = lr_context a e subject.tokens i in
  let mismatch kind key detail = Some { kind; key; detail }, None in
  match menhir.outcome, subject.outcome with
  | Accept x, Accept y -> (
    let f =
      compare_accepted ~name
        (x.tree, x.print, x.warnings)
        (y.tree, y.print, y.warnings)
    in
    match f with
    | Some _ -> f, None
    | None ->
      if menhir.consumed <> subject.consumed
      then
        mismatch "different number of tokens read"
          (Printf.sprintf "menhir reads %s, %s reads %s"
             (if menhir.consumed < subject.consumed then "fewer" else "more")
             name
             (if menhir.consumed < subject.consumed then "more" else "fewer"))
          (Printf.sprintf "menhir read %d tokens, %s read %d" menhir.consumed
             name subject.consumed)
      else None, None)
  | Eof, Eof -> None, None
  | Reject em, Reject es ->
    let wrong =
      match es with Syntaxerr.Error _ | Lexer.Error _ -> false | _ -> true
    in
    if wrong
    then
      mismatch "wrong exception"
        (Printf.sprintf "%s raises %s" name (exn_name es))
        (Printf.sprintf
           "The strict entry points must raise Syntaxerr.Error; %s raised %s \
            (menhir: %s)"
           name (Printexc.to_string es) (describe_exn em))
    else None, Some (error_distance ~menhir ~subject em es)
  | Accept _, (Reject _ | Eof) ->
    let i = subject.consumed - 1 in
    mismatch "menhir accepts, subject rejects"
      (Printf.sprintf "%s rejects where %s" name (ctx i))
      (Printf.sprintf "menhir accepts; %s %s after reading %d tokens" name
         (describe_outcome subject.outcome)
         subject.consumed)
  | (Reject em | Crash em), (Accept _ | Eof) ->
    let i = menhir.consumed - 1 in
    let where = ctx i in
    let key =
      let is_error =
        let w = " is an error in " in
        let rec has k =
          k + String.length w <= String.length where
          && (String.sub where k (String.length w) = w || has (k + 1))
        in
        has 0
      in
      if is_error
      then where
      else if where = "end of input"
      then "menhir rejects at the end: " ^ exn_message em
      else "menhir's action raises: " ^ exn_message em
    in
    mismatch "menhir rejects, subject accepts"
      (Printf.sprintf "%s accepts where %s" name key)
      (Printf.sprintf "menhir %s after reading %d tokens; %s %s"
         (describe_outcome menhir.outcome)
         menhir.consumed name
         (describe_outcome subject.outcome))
  | Eof, (Accept _ | Reject _) ->
    mismatch "menhir raises End_of_file, subject does not"
      (describe_outcome subject.outcome)
      (Printf.sprintf "%s %s" name (describe_outcome subject.outcome))
  | Crash em, Crash es when exn_name em = exn_name es -> None, None
  | _, Crash es ->
    let bt = ctx_s (subject.consumed - 1) in
    mismatch "subject crashes"
      (Printf.sprintf "%s raises %s" name (exn_name es))
      (Printf.sprintf "%s raised %s after reading %d tokens (%s); menhir %s"
         name (Printexc.to_string es) subject.consumed bt
         (describe_outcome menhir.outcome))
  | Crash em, Reject _ ->
    mismatch "menhir crashes"
      ("menhir raises " ^ exn_name em)
      (Printf.sprintf "menhir raised %s" (Printexc.to_string em))

(* Properties of the recovering entry points, given the run of the strict entry
   point of the same parser. Returns a failure, or information about a known
   difference. *)
let check_recovering (type a) ~config (e : a entry) (r : recovering)
    (strict : subject) input =
  let fail key detail =
    Some { kind = "recovering parser"; key; detail }, None
  in
  let ok = None, None in
  let strict_run = run_parser ~config e (strict.parse e) input in
  let result = ref None in
  let rec_run =
    run_parser ~config e
      (fun tokfn lexbuf ->
        let tree, errors = r.recover e tokfn lexbuf in
        result := Some errors;
        tree)
      input
  in
  match rec_run.outcome, !result with
  | Crash Timeout, _ -> fail "does not terminate" "Timeout"
  | (Crash exn | Reject exn), _ ->
    fail ("raises " ^ exn_name exn) (Printexc.to_string exn)
  | Eof, _ -> (
    match strict_run.outcome with
    | Eof -> ok
    | _ -> fail "raises End_of_file" "")
  | Accept _, None -> fail "?" ""
  | Accept rt, Some errors -> (
    let sorted =
      let rec ok = function
        | x :: (y :: _ as rest) -> (
          match error_location x, error_location y with
          | Some lx, Some ly ->
            compare lx.loc_start.pos_cnum ly.loc_start.pos_cnum <= 0 && ok rest
          | _ -> ok rest)
        | _ -> true
      in
      ok errors
    in
    match strict_run.outcome, errors with
    | Accept st, [] -> (
      match
        compare_accepted ~name:"recovering"
          (st.tree, st.print, st.warnings)
          (rt.tree, rt.print, rt.warnings)
      with
      | Some f -> fail ("tree differs from the strict one: " ^ f.kind) f.detail
      | None -> ok)
    | Accept _, err :: _ ->
      fail "errors although the strict parser accepts" (describe_exn err)
    | (Reject _ | Crash _ | Eof), [] ->
      fail "no error although the strict parser rejects"
        (describe_outcome strict_run.outcome)
    | (Reject sexn | Crash sexn), first :: _ ->
      if not sorted
      then
        fail "errors not in source order"
          (String.concat "\n" (List.map describe_exn errors))
      else if first <> sexn
      then
        let what =
          if exn_message first = exn_message sexn
          then "same message, other details differ"
          else "recovering reports: " ^ exn_message first
        in
        let detail =
          Printf.sprintf "strict: %s\nrecovering: %s\n%s" (describe_exn sexn)
            (describe_exn first)
            (Generic.describe sexn first)
        in
        let known =
          match strict_run.outcome with
          | Reject strict_error ->
            line_start_recovery ~config e ~input ~tokens:strict_run.tokens
              ~strict_error ~errors
          | Accept _ | Eof | Crash _ -> None
        in
        match known with
        | Some (key, kind) ->
          None, Some { kind; key = key ^ ": " ^ what; detail }
        | None ->
          fail ("first error differs from the strict one: " ^ what) detail
      else ok
    | Eof, _ :: _ -> fail "errors although the strict parser raises EOF" "")
