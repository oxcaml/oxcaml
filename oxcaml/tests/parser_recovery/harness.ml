(* Running the recovering entry points of [Parse] and checking the properties
   that their results must have, whatever the input:

   - they don't raise (except [End_of_file] for [toplevel_phrase] at the end of
   the input) and terminate; - holes and other invented nodes have ghost
   locations, and every other location is within the input; - the errors are in
   source order, and within the input; - there are no errors if and only if the
   strict entry point succeeds, and then the parsetrees are the same. *)

open Parsetree

let setup () =
  Clflags.color := Some Misc.Color.Never;
  (* The lexer warns about some comments and strings *)
  ignore (Warnings.parse_options false "-a" : Warnings.alert option);
  Language_extension.set_universe_and_enable_all
    Language_extension.Universe.maximal

(* Entry points *)

type 'a entry =
  { name : string;
    recovering : Lexing.lexbuf -> 'a * exn list;
    strict : Lexing.lexbuf -> 'a;
    print_ast : Format.formatter -> 'a -> unit;
    print_source : Format.formatter -> 'a -> unit;
    iter : Ast_iterator.iterator -> 'a -> unit;
    map : Ast_mapper.mapper -> 'a -> 'a
  }

type any_entry = Entry : 'a entry -> any_entry

let no_iter _ _ = ()

let no_map _ x = x

let print_mty ppf mty =
  Printast.implementation ppf
    [Ast_helper.Str.modtype (Ast_helper.Mtd.mk (Location.mknoloc "T") ~typ:mty)]

let print_mexp ppf me =
  Printast.implementation ppf
    [Ast_helper.Str.module_ (Ast_helper.Mb.mk (Location.mknoloc (Some "M")) me)]

(* [Parse.toplevel_phrase] reads one phrase at a time from the same buffer, as
   the toplevel does: these read all the phrases, until [End_of_file]. *)

exception No_progress

let phrases parse lexbuf =
  let rec loop acc =
    let before = lexbuf.Lexing.lex_curr_p.pos_cnum in
    match parse lexbuf with
    | exception End_of_file -> List.rev acc
    | x ->
      if lexbuf.Lexing.lex_curr_p.pos_cnum = before then raise No_progress;
      loop (x :: acc)
  in
  loop []

let recovering_phrases lexbuf =
  let results = phrases Parse.Recovering.toplevel_phrase lexbuf in
  List.map fst results, List.concat_map snd results

(* As the toplevel reads phrases: [Parse.toplevel_phrase] skips the rest of a
   phrase with a syntax error when the input is "//toplevel//", and the next
   phrase is read. Returns the phrases that were parsed and the errors. *)
let toplevel_loop lexbuf =
  Location.input_name := "//toplevel//";
  let rec loop phrases errors =
    let before = lexbuf.Lexing.lex_curr_p.pos_cnum in
    let progress () =
      if lexbuf.Lexing.lex_curr_p.pos_cnum = before then raise No_progress
    in
    match Parse.toplevel_phrase lexbuf with
    | exception End_of_file -> List.rev phrases, List.rev errors
    | exception ((Syntaxerr.Error _ | Lexer.Error _) as exn) ->
      progress ();
      loop phrases (exn :: errors)
    | phrase ->
      progress ();
      loop (phrase :: phrases) errors
  in
  loop [] []

let print_phrases print ppf l =
  List.iter (fun phrase -> Format.fprintf ppf "%a@." print phrase) l

let longident name recovering strict =
  Entry
    { name;
      recovering;
      strict;
      print_ast = Pprintast.longident;
      print_source = Pprintast.longident;
      iter = no_iter;
      map = no_map
    }

let implementation =
  { name = "impl";
    recovering = Parse.Recovering.implementation;
    strict = Parse.implementation;
    print_ast = Printast.implementation;
    print_source = Pprintast.structure;
    iter = (fun it -> it.structure it);
    map = (fun m -> m.structure m)
  }

let interface =
  { name = "intf";
    recovering = Parse.Recovering.interface;
    strict = Parse.interface;
    print_ast = Printast.interface;
    print_source = Pprintast.signature;
    iter = (fun it -> it.signature it);
    map = (fun m -> m.signature m)
  }

(* "toplevel" is not a recovering entry point: it is the strict
   [Parse.toplevel_phrase] reading the phrases one after the other as the
   toplevel does, skipping the rest of a phrase with an error. *)
let entries =
  [ "impl", Entry implementation;
    "intf", Entry interface;
    ( "top",
      Entry
        { name = "top";
          recovering = recovering_phrases;
          strict = phrases Parse.toplevel_phrase;
          print_ast = print_phrases Printast.top_phrase;
          print_source = print_phrases Pprintast.toplevel_phrase;
          iter = (fun it -> List.iter (it.toplevel_phrase it));
          map = (fun m -> List.map (m.toplevel_phrase m))
        } );
    ( "toplevel",
      Entry
        { name = "toplevel";
          recovering = toplevel_loop;
          strict = phrases Parse.toplevel_phrase;
          print_ast = print_phrases Printast.top_phrase;
          print_source = print_phrases Pprintast.toplevel_phrase;
          iter = (fun it -> List.iter (it.toplevel_phrase it));
          map = (fun m -> List.map (m.toplevel_phrase m))
        } );
    ( "use",
      Entry
        { name = "use";
          recovering = Parse.Recovering.use_file;
          strict = Parse.use_file;
          print_ast = print_phrases Printast.top_phrase;
          print_source = print_phrases Pprintast.toplevel_phrase;
          iter = (fun it -> List.iter (it.toplevel_phrase it));
          map = (fun m -> List.map (m.toplevel_phrase m))
        } );
    ( "expr",
      Entry
        { name = "expr";
          recovering = Parse.Recovering.expression;
          strict = Parse.expression;
          print_ast = Printast.expression 0;
          print_source = Pprintast.expression;
          iter = (fun it -> it.expr it);
          map = (fun m -> m.expr m)
        } );
    ( "pat",
      Entry
        { name = "pat";
          recovering = Parse.Recovering.pattern;
          strict = Parse.pattern;
          print_ast = Printast.pattern 0;
          print_source = Pprintast.pattern;
          iter = (fun it -> it.pat it);
          map = (fun m -> m.pat m)
        } );
    ( "type",
      Entry
        { name = "type";
          recovering = Parse.Recovering.core_type;
          strict = Parse.core_type;
          print_ast = Printast.core_type 0;
          print_source = Pprintast.core_type;
          iter = (fun it -> it.typ it);
          map = (fun m -> m.typ m)
        } );
    ( "mty",
      Entry
        { name = "mty";
          recovering = Parse.Recovering.module_type;
          strict = Parse.module_type;
          print_ast = print_mty;
          print_source = Pprintast.module_type;
          iter = (fun it -> it.module_type it);
          map = (fun m -> m.module_type m)
        } );
    ( "mexp",
      Entry
        { name = "mexp";
          recovering = Parse.Recovering.module_expr;
          strict = Parse.module_expr;
          print_ast = print_mexp;
          print_source = Pprintast.module_expr;
          iter = (fun it -> it.module_expr it);
          map = (fun m -> m.module_expr m)
        } );
    ( "longident",
      longident "longident" Parse.Recovering.longident Parse.longident );
    ( "val_ident",
      longident "val_ident" Parse.Recovering.val_ident Parse.val_ident );
    ( "constr_ident",
      longident "constr_ident" Parse.Recovering.constr_ident Parse.constr_ident
    );
    ( "extended_module_path",
      longident "extended_module_path" Parse.Recovering.extended_module_path
        Parse.extended_module_path );
    ( "simple_module_path",
      longident "simple_module_path" Parse.Recovering.simple_module_path
        Parse.simple_module_path );
    ( "type_ident",
      longident "type_ident" Parse.Recovering.type_ident Parse.type_ident );
    ( "unprefixed_compilation_unit",
      let print ppf cu =
        Format.pp_print_string ppf (Compilation_unit.full_path_as_string cu)
      in
      Entry
        { name = "unprefixed_compilation_unit";
          recovering = Parse.Recovering.unprefixed_compilation_unit;
          strict = Parse.unprefixed_compilation_unit;
          print_ast = print;
          print_source = print;
          iter = no_iter;
          map = no_map
        } ) ]

let find_entry name = List.assoc_opt name entries

(* Inputs *)

(* A piece of a file, which is parsed with its original positions, so that
   locations refer to the file. *)
type input =
  { file : string;
    text : string;  (** The whole file *)
    start : Lexing.position;
    stop : int  (** Offset of the end of the piece *)
  }

let whole_file ~file text =
  { file;
    text;
    start = { pos_fname = file; pos_lnum = 1; pos_bol = 0; pos_cnum = 0 };
    stop = String.length text
  }

let lexbuf_of input =
  let lexbuf =
    Lexing.from_string
      (String.sub input.text input.start.pos_cnum
         (input.stop - input.start.pos_cnum))
  in
  lexbuf.lex_abs_pos <- input.start.pos_cnum;
  lexbuf.lex_curr_p <- input.start;
  Location.input_name := input.file;
  lexbuf

(* Errors *)

let print_error ppf exn =
  match Location.error_of_exn exn with
  | Some (`Ok report) -> Location.print_report ppf report
  | Some `Already_displayed -> Format.fprintf ppf "(already displayed)@."
  | None -> Format.fprintf ppf "Exception: %s@." (Printexc.to_string exn)

(* Without the empty lines that [Location.print_report] may print first *)
let error_to_string exn =
  let s = Format.asprintf "%a" print_error exn in
  let rec start i =
    if i < String.length s && s.[i] = '\n' then start (i + 1) else i
  in
  let i = start 0 in
  String.sub s i (String.length s - i)

(* The location of the main message of the error, which is where it is shown *)
let error_location exn =
  match Location.error_of_exn exn with
  | Some (`Ok report) -> Some report.main.loc
  | Some `Already_displayed | None -> None

(* Holes *)

let hole_name = "_"

let is_hole_loc (loc : Location.t) =
  loc.loc_ghost && loc.loc_start.pos_cnum = loc.loc_end.pos_cnum

(* Replaces the holes by [[%hole]], to make them visible in the source. *)
let mark_holes =
  let open Ast_mapper in
  let hole loc = Location.mkloc "hole" loc, PStr [] in
  { default_mapper with
    expr =
      (fun m e ->
        match e.pexp_desc with
        | Pexp_hole when is_hole_loc e.pexp_loc ->
          { e with pexp_desc = Pexp_extension (hole e.pexp_loc) }
        | _ -> default_mapper.expr m e);
    pat =
      (fun m p ->
        match p.ppat_desc with
        | Ppat_any when is_hole_loc p.ppat_loc ->
          { p with ppat_desc = Ppat_extension (hole p.ppat_loc) }
        | _ -> default_mapper.pat m p);
    typ =
      (fun m t ->
        match t.ptyp_desc with
        | Ptyp_any None when is_hole_loc t.ptyp_loc ->
          { t with ptyp_desc = Ptyp_extension (hole t.ptyp_loc) }
        | _ -> default_mapper.typ m t);
    module_expr =
      (fun m me ->
        match me.pmod_desc with
        | Pmod_hole when is_hole_loc me.pmod_loc ->
          { me with pmod_desc = Pmod_extension (hole me.pmod_loc) }
        | _ -> default_mapper.module_expr m me);
    module_type =
      (fun m mty ->
        match mty.pmty_desc with
        | Pmty_signature { psg_items = []; _ } when is_hole_loc mty.pmty_loc ->
          { mty with pmty_desc = Pmty_extension (hole mty.pmty_loc) }
        | _ -> default_mapper.module_type m mty);
    (* Pprintast only accepts variables and [_] as type parameters: keep the
       holes there as they are *)
    type_declaration =
      (fun m td ->
        { (default_mapper.type_declaration m td) with
          ptype_params = td.ptype_params
        });
    type_extension =
      (fun m te ->
        { (default_mapper.type_extension m te) with
          ptyext_params = te.ptyext_params
        });
    class_declaration =
      (fun m cd ->
        { (default_mapper.class_declaration m cd) with
          pci_params = cd.pci_params
        });
    class_description =
      (fun m cd ->
        { (default_mapper.class_description m cd) with
          pci_params = cd.pci_params
        });
    class_type_declaration =
      (fun m cd ->
        { (default_mapper.class_type_declaration m cd) with
          pci_params = cd.pci_params
        });
    (* The self pattern or type, when omitted, is a ghost [_] *)
    class_structure =
      (fun m cs ->
        { (default_mapper.class_structure m cs) with
          pcstr_self = cs.pcstr_self
        });
    class_signature =
      (fun m cs ->
        { (default_mapper.class_signature m cs) with
          pcsig_self = cs.pcsig_self
        })
  }

(* Checks *)

(* The properties of a parsetree that the recovering parser returned for
   [input]. Returns the violations. *)
let check_tree entry input tree =
  let violations = ref [] in
  let violation (loc : Location.t) fmt =
    Format.kasprintf
      (fun s ->
        violations
          := Printf.sprintf "%s (characters %d-%d)" s loc.loc_start.pos_cnum
               loc.loc_end.pos_cnum
             :: !violations)
      fmt
  in
  let in_input (loc : Location.t) =
    input.start.pos_cnum <= loc.loc_start.pos_cnum
    && loc.loc_start.pos_cnum <= loc.loc_end.pos_cnum
    && loc.loc_end.pos_cnum <= input.stop
  in
  let source (loc : Location.t) =
    if in_input loc
    then
      String.sub input.text loc.loc_start.pos_cnum
        (loc.loc_end.pos_cnum - loc.loc_start.pos_cnum)
    else ""
  in
  let starts_with prefix (loc : Location.t) =
    String.starts_with ~prefix (source loc)
  in
  (* A node that may be a hole must be ghost, unless it is in the source,
     possibly in parentheses or [begin ... end], whose location it then has. *)
  let rec unwrap s =
    let s = String.trim s in
    let drop prefix =
      unwrap
        (String.sub s (String.length prefix)
           (String.length s - String.length prefix))
    in
    if String.starts_with ~prefix:"(" s
    then drop "("
    else if String.starts_with ~prefix:"begin" s
    then drop "begin"
    else s
  in
  let hole what (loc : Location.t) ~prefix =
    if
      (not loc.loc_ghost)
      && not (String.starts_with ~prefix (unwrap (source loc)))
    then violation loc "non-ghost %s that isn't %S in the source" what prefix
  in
  let name what (name : string Location.loc) =
    if String.equal name.txt hole_name then hole what name.loc ~prefix:"_"
  in
  (* [M.N._] is a path whose last component is missing: its location is that of
     [M.N.] *)
  let lid what (lid : Longident.t Location.loc) =
    match lid.txt with
    | Lident s -> name what { txt = s; loc = lid.loc }
    | Ldot _ | Lapply _ -> ()
  in
  let open Ast_iterator in
  let it =
    { default_iterator with
      location =
        (fun _ loc ->
          if (not loc.loc_ghost) && not (in_input loc)
          then violation loc "non-ghost location outside of the input";
          if loc.loc_start.pos_cnum > loc.loc_end.pos_cnum
          then violation loc "location that ends before it starts");
      expr =
        (fun it e ->
          (match e.pexp_desc with
          | Pexp_hole -> hole "expression hole" e.pexp_loc ~prefix:"_"
          | Pexp_ident l | Pexp_construct (l, _) -> lid "identifier" l
          | Pexp_field (_, l) | Pexp_setfield (_, l, _) -> lid "label" l
          | _ -> ());
          default_iterator.expr it e);
      pat =
        (fun it p ->
          (match p.ppat_desc with
          | Ppat_any -> hole "pattern hole" p.ppat_loc ~prefix:"_"
          | Ppat_var n -> name "variable" n
          | Ppat_construct (l, _) -> lid "constructor" l
          | _ -> ());
          default_iterator.pat it p);
      typ =
        (fun it t ->
          (match t.ptyp_desc with
          | Ptyp_any None -> hole "type hole" t.ptyp_loc ~prefix:"_"
          | Ptyp_any (Some _) ->
            if not (starts_with "(" t.ptyp_loc)
            then hole "type hole" t.ptyp_loc ~prefix:"_"
          | Ptyp_constr (l, _) -> lid "type constructor" l
          | _ -> ());
          default_iterator.typ it t);
      module_expr =
        (fun it me ->
          (match me.pmod_desc with
          | Pmod_hole -> hole "module hole" me.pmod_loc ~prefix:"_"
          | Pmod_ident l -> lid "module" l
          | _ -> ());
          default_iterator.module_expr it me);
      module_type =
        (fun it mty ->
          (match mty.pmty_desc with
          | Pmty_signature { psg_items = []; _ } ->
            hole "empty signature" mty.pmty_loc ~prefix:"sig"
          | Pmty_ident l -> lid "module type" l
          | _ -> ());
          default_iterator.module_type it mty);
      class_expr =
        (fun it ce ->
          (match ce.pcl_desc with
          | Pcl_structure { pcstr_fields = []; _ } ->
            hole "empty object" ce.pcl_loc ~prefix:"object"
          | _ -> ());
          default_iterator.class_expr it ce);
      class_type =
        (fun it ct ->
          (match ct.pcty_desc with
          | Pcty_signature { pcsig_fields = []; _ } ->
            hole "empty object type" ct.pcty_loc ~prefix:"object"
          | _ -> ());
          default_iterator.class_type it ct);
      type_declaration =
        (fun it td ->
          name "type name" td.ptype_name;
          default_iterator.type_declaration it td);
      value_description =
        (fun it vd ->
          name "value name" vd.pval_name;
          default_iterator.value_description it vd);
      label_declaration =
        (fun it ld ->
          name "label" ld.pld_name;
          default_iterator.label_declaration it ld);
      constructor_declaration =
        (fun it cd ->
          name "constructor" cd.pcd_name;
          default_iterator.constructor_declaration it cd);
      module_binding =
        (fun it mb ->
          (match mb.pmb_name.txt with
          | Some s -> name "module name" { txt = s; loc = mb.pmb_name.loc }
          | None -> ());
          default_iterator.module_binding it mb);
      module_declaration =
        (fun it md ->
          (match md.pmd_name.txt with
          | Some s -> name "module name" { txt = s; loc = md.pmd_name.loc }
          | None -> ());
          default_iterator.module_declaration it md);
      module_type_declaration =
        (fun it mtd ->
          name "module type name" mtd.pmtd_name;
          default_iterator.module_type_declaration it mtd)
    }
  in
  entry.iter it tree;
  List.rev !violations

let check_errors input errors =
  let rec loop previous = function
    | [] -> []
    | exn :: rest -> (
      match error_location exn with
      | None -> loop previous rest
      | Some loc ->
        let start = loc.loc_start.pos_cnum in
        let here =
          (if start < previous
           then
             [ Printf.sprintf "error at %d is after an error at %d" start
                 previous ]
           else [])
          @
          if start < input.start.pos_cnum || loc.loc_end.pos_cnum > input.stop
          then
            [ Printf.sprintf "error location %d-%d is outside of the input"
                start loc.loc_end.pos_cnum ]
          else []
        in
        here @ loop (max start previous) rest)
  in
  loop min_int errors

(* Running *)

exception Timeout

let with_timeout seconds f =
  Sys.set_signal Sys.sigalrm (Signal_handle (fun _ -> raise Timeout));
  ignore (Unix.alarm seconds : int);
  Fun.protect ~finally:(fun () -> ignore (Unix.alarm 0 : int)) f

type 'a outcome =
  | Parsed of 'a * exn list
  | Raised of exn

let run_recovering ?(timeout = 10) entry input =
  match with_timeout timeout (fun () -> entry.recovering (lexbuf_of input)) with
  | tree, errors -> Parsed (tree, errors)
  | exception (Stack_overflow as exn) -> Raised exn
  | exception exn -> Raised exn

type comparison =
  | Same
  | Both_fail of exn  (** The error of the strict parser *)
  | Different of string

(* Compares the result of the recovering parser with the strict one. *)
let compare_with_strict ?(timeout = 10) entry input tree errors =
  let strict =
    match with_timeout timeout (fun () -> entry.strict (lexbuf_of input)) with
    | tree -> Ok tree
    | exception exn -> Error exn
  in
  match errors, strict with
  | _, Error ((Stack_overflow | Timeout) as exn) ->
    Different ("the strict parser raised " ^ Printexc.to_string exn)
  | [], Ok strict_tree ->
    if strict_tree = tree
    then Same
    else Different "no errors, but the parsetree differs from the strict one"
  | [], Error exn ->
    Different ("no errors, but the strict parser fails: " ^ error_to_string exn)
  | _ :: _, Ok _ -> Different "errors, but the strict parser succeeds"
  | _ :: _, Error exn -> Both_fail exn

let exn_to_string = function
  | Timeout -> "timeout"
  | No_progress -> "toplevel_phrase consumed nothing"
  | exn -> Printexc.to_string exn
