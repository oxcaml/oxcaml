let with_ppf_to_string =
  let buf = Buffer.create 1024 in
  let ppf = Format.formatter_of_buffer buf in
  Misc.Style.set_tag_handling ppf;
  fun f ->
    match f ppf with
    | () ->
       Format.pp_print_flush ppf ();
       let s = Buffer.contents buf in
       Buffer.clear buf;
       s
    | exception e ->
       Buffer.clear buf;
       raise e

let drop_trailing_white s =
  let rec len n =
    if n > 0 && Char.Ascii.is_white s.[n - 1] then len (n - 1) else n
  in
  String.sub s 0 (len (String.length s))

module Expect_kind = struct
  type t =
    | Error
    | Warn
    | Type
    | Lambda
    | Rawlambda
    | Output
    | Principal

  (* A plain [%%expect], as in expect tests, is taken as [%%expect.type]:
     it is written back as [%%expect.type], and the errors, warnings and
     output that it held in an expect test go to [%%expect.error],
     [%%expect.warn] and [%%expect.output] blocks of their own. *)
  let of_string = function
    | "expect" | "expect.type" -> Ok Type
    | "expect.error" -> Ok Error
    | "expect.warn" -> Ok Warn
    | "expect.lambda" -> Ok Lambda
    | "expect.rawlambda" -> Ok Rawlambda
    | "expect.output" -> Ok Output
    | "expect.principal" -> Ok Principal
    | _ -> Result.Error ()

  let to_string = function
    | Error -> "expect.error"
    | Warn -> "expect.warn"
    | Type -> "expect.type"
    | Lambda -> "expect.lambda"
    | Rawlambda -> "expect.rawlambda"
    | Output -> "expect.output"
    | Principal -> "expect.principal"
end

module StrTbl = Hashtbl.Make (String)

module File = struct
  type expectation = {
    kind: Expect_kind.t;
    loc: Location.t option;
    mutable body_rev: string list;
  }

  type phrase = {
    loc: Location.t;
    tag: string;
    mutable expectations: expectation list
  }

  type t = {
    phrase_list: phrase list;
    phrase_table: phrase StrTbl.t;
    misc: phrase;
    kinds_present: Expect_kind.t list;
  }

  let of_phrases phrases misc_exps =
    let mk_expectations exps =
      exps |> List.map (fun (kind, loc) : expectation ->
        { kind; loc = Some loc; body_rev = [] })
    in
    let phrase_list =
      phrases |> List.map (fun (loc, tag, exps) : phrase ->
        {loc; tag; expectations = mk_expectations exps})
    in
    let phrase_table = StrTbl.create 10 in
    phrase_list |> List.iter (fun (p : phrase) ->
      StrTbl.add phrase_table p.tag p);
    let misc =
      { loc = Location.none; tag = "";
        expectations = mk_expectations misc_exps }
    in
    let kinds_present =
      (misc :: phrase_list)
      |> List.concat_map (fun (p : phrase) ->
        p.expectations |> List.map (fun (e : expectation) -> e.kind))
      |> List.sort_uniq compare
    in
    { phrase_list; phrase_table; misc; kinds_present }

  let empty () = of_phrases [] []

  let has_kind (t : t) k = List.mem k t.kinds_present

  (* The tag of the item a location is in (in the item or in its
     expectations), or "" if it isn't in an item. *)
  let current_tag = ref ""

  let tag_of_loc (t : t) (loc : Location.t) =
    let pos = loc.loc_start in
    if pos.pos_fname <> "" || pos.pos_cnum < 0 then !current_tag
    else
      List.fold_left (fun tag (p : phrase) ->
        if p.loc.loc_start.pos_cnum <= pos.pos_cnum then p.tag else tag)
        "" t.phrase_list

  (* What was printed for each item (types, errors and warnings), in order,
     whether or not the item has an expectation of that kind *)
  let transcripts : string list ref StrTbl.t = StrTbl.create 10

  let transcript tag =
    match StrTbl.find_opt transcripts tag with
    | Some l -> List.rev !l
    | None -> []

  (* [sep] separates [txt_fn ()] from the expectation's previous text. *)
  let add_text' ?(sep = "") (t : t) ~create ~tag ~kind txt_fn =
    let txt_fn =
      match (kind : Expect_kind.t) with
      | Type | Error | Warn ->
         let txt = txt_fn () in
         (match StrTbl.find_opt transcripts tag with
          | Some l -> l := txt :: !l
          | None -> StrTbl.add transcripts tag (ref [txt]));
         fun () -> txt
      | Lambda | Rawlambda | Output | Principal -> txt_fn
    in
    let phrase =
      Option.value (StrTbl.find_opt t.phrase_table tag) ~default:t.misc
    in
    match List.find_opt (fun e -> e.kind = kind) phrase.expectations with
    | Some e ->
       let sep = if e.body_rev = [] then "" else sep in
       e.body_rev <- (sep ^ txt_fn ()) :: e.body_rev
    | None ->
       if create then begin
         (* New expectations go before the existing ones, in the order of
            their first messages *)
         let created, existing =
           List.partition (fun (e : expectation) -> e.loc = None)
             phrase.expectations
         in
         phrase.expectations <-
           created @ [{ kind; loc = None; body_rev = [txt_fn ()] }] @ existing
       end

  let add_text t ~create ~tag ~kind txt =
    add_text' t ~create ~tag ~kind (fun () -> txt)

  (* Without spaces at the ends of lines, as in the expect tool *)
  let add_ppf ?sep t ~create ~tag ~kind f =
    add_text' ?sep t ~create ~tag ~kind (fun () ->
      Misc.delete_eol_spaces (with_ppf_to_string f))

  (* The errors and warnings of the item with this tag, in order *)
  let messages (t : t) tag =
    match StrTbl.find_opt t.phrase_table tag with
    | None -> []
    | Some p ->
       p.expectations |> List.concat_map (fun e ->
         match e.kind with
         | Error | Warn -> List.rev_map (fun txt -> e.kind, txt) e.body_rev
         | _ -> [])

  (* The tags of the items with errors *)
  let tags_with_errors (t : t) =
    t.phrase_list |> List.filter_map (fun p ->
      if List.exists (fun e -> e.kind = Expect_kind.Error && e.body_rev <> [])
           p.expectations
      then Some p.tag else None)

  (* Replaces the errors and warnings of the item with this tag *)
  let set_messages (t : t) tag messages =
    StrTbl.find_opt t.phrase_table tag |> Option.iter (fun p ->
      p.expectations |> List.iter (fun e ->
        match e.kind with
        | Error | Warn -> e.body_rev <- []
        | _ -> ()));
    messages |> List.iter (fun (kind, txt) ->
      add_text t ~create:true ~tag ~kind txt)

  let copy_all (dst : t) (src : t) =
    let copy_phrase (p : phrase) =
      p.expectations |> List.iter (fun (e : expectation) ->
        e.body_rev |> List.rev |> List.iter (fun txt ->
          add_text dst ~create:true ~tag:p.tag ~kind:e.kind txt))
    in
    List.iter copy_phrase src.phrase_list;
    copy_phrase src.misc

  let misc_failed = ref false

  let reassemble t original oc =
    (* If the rest of the line after [pos] is just [;] or [;;] and/or a
       comment, which belong with the item before [pos]: the end of the line,
       and the [;]s. *)
    let rest_of_line pos =
      let eol =
        String.index_from_opt original pos '\n'
        |> Option.value ~default:(String.length original)
      in
      let rest = String.trim (String.sub original pos (eol - pos)) in
      let semis =
        List.find_opt
          (fun prefix -> String.starts_with ~prefix rest)
          [";;"; ";"]
        |> Option.value ~default:""
      in
      let n = String.length semis in
      let comment = String.trim (String.sub rest n (String.length rest - n)) in
      let is_comment =
        String.starts_with ~prefix:"(*" comment
        && String.ends_with ~suffix:"*)" comment
      in
      if rest <> "" && (comment = "" || is_comment) then Some (eol, semis)
      else None
    in
    let output_exps ?(semi = "") pos exps =
      let pos = ref pos in
      (* What precedes an expectation in the file, such as [;;] or a
         comment, stays (but not its trailing blanks). *)
      let before (e : expectation) =
        match e.loc with
        | None -> ""
        | Some (l : Location.t) ->
           let s = String.sub original !pos (l.loc_start.pos_cnum - !pos) in
           pos := l.loc_end.pos_cnum;
           drop_trailing_white s
      in
      (* An expectation that is now empty goes. If nothing replaces it, a
         [;;] after it goes too when one precedes it (it isn't doubled). *)
      let drop_semis ~before ~txt =
        if txt = "" && String.ends_with ~suffix:";;" before
           && String.length original >= !pos + 2
           && String.sub original !pos 2 = ";;"
        then pos := !pos + 2
      in
      let block ?(semi = "") (e : expectation) =
        match e.body_rev with
        | [] -> ""
        | body_rev ->
           Printf.sprintf "\n[%%%%%s {|\n%s|}]%s"
             (Expect_kind.to_string e.kind)
             (String.concat "" (List.rev body_rev))
             semi
      in
      (* New expectations go where the existing ones start (after what
         precedes them), or else at the end, followed by [semi]. *)
      let created, existing =
        List.partition (fun (e : expectation) -> e.loc = None) exps
      in
      let txt =
        match existing with
        | [] ->
           let last = List.length created - 1 in
           created
           |> List.mapi (fun i e ->
             block ~semi:(if i = last then semi else "") e)
           |> String.concat ""
        | first :: rest ->
           let first_before = before first in
           let first_txt =
             String.concat "" (List.map block created @ [block first])
           in
           drop_semis ~before:first_before ~txt:first_txt;
           let rest =
             List.map (fun e ->
               let b = before e in
               let txt = block e in
               drop_semis ~before:b ~txt;
               b ^ txt) rest
           in
           String.concat "" (first_before :: first_txt :: rest)
      in
      !pos, txt
    in
    let output_orig pos pos' =
      output_string oc (String.sub original pos (pos' - pos))
    in
    (* Reports that belong to no phrase (e.g. syntax errors) are not written
       into the test: they go to stderr, and oxpect fails. *)
    let misc =
      t.misc.expectations
      |> List.concat_map (fun (e : expectation) -> List.rev e.body_rev)
      |> String.concat ""
    in
    if misc <> "" then begin
      prerr_string misc;
      misc_failed := true
    end;
    let pos = 0 in
    let rec go pos = function
      | [] ->
         output_orig pos (String.length original)
      | p :: ps ->
         (* A [;;] or comment after the item on its line stays there: new
            expectations go after it (and end with [;;] too if there was one,
            in case an expression follows). *)
         let pos', semi =
           match rest_of_line p.loc.loc_end.pos_cnum with
           | Some (eol, ";;") -> eol, ";;"
           | Some (eol, _) -> eol, ""
           | None -> p.loc.loc_end.pos_cnum, ""
         in
         output_orig pos pos';
         let pos', txt = output_exps ~semi pos' p.expectations in
         output_string oc txt;
         go pos' ps
    in
    go pos t.phrase_list
end

(* Eta-expansion gives [create_process] and [waitpid] the unannotated types
   required by [Compiler_owee.Unix_intf.S] (as in driver/oxcaml_main.ml). *)
module Unix_for_owee = struct
  include Unix

  let create_process prog args stdin stdout stderr =
    Unix.create_process prog args stdin stdout stderr

  let waitpid flags pid = Unix.waitpid flags pid
end

let oxpect_magic = "OXPECT 98eb574af4572afa"

(* How far a test goes. By default it is compiled, linked and run. An item
   [[@@@oxpect.stop_after "typing"]] stops it after type checking,
   ["lambda"] after Lambda, and ["backend"] after compiling (it isn't linked
   or run): quicker, for tests whose expectations don't need more. *)
module Stop_after = struct
  type t = Typing | Lambda | Backend | Never

  let name = "oxpect.stop_after"

  let of_attribute (a : Parsetree.attribute) =
    let open Parsetree in
    let value =
      match a.attr_payload with
      | PStr [ { pstr_desc = Pstr_eval ({ pexp_desc = Pexp_constant
          { pconst_desc = Pconst_string (s, _, _); _ }; _ }, _); _ } ] ->
         Some s
      | _ -> None
    in
    match value with
    | Some "typing" -> Typing
    | Some "lambda" -> Lambda
    | Some "backend" -> Backend
    | _ ->
       Location.raise_errorf ~loc:a.attr_loc
         "%s must be \"typing\", \"lambda\" or \"backend\"" name

  let compiler_pass = function
    | Typing -> Some Clflags.Compiler_pass.Typing
    | Lambda -> Some Clflags.Compiler_pass.Lambda
    | Backend | Never -> None
end

let instrument ~left_out (ss : Parsetree.structure) =
  let phrases = ref [] in
  let items = ref [] in
  let stop_after = ref None in
  let open Parsetree in
  (* Locations are as in the expect tool: no file name, and lines numbered
     from 1 at the first line of the item's group (see [go]). (Messages are
     attributed to groups by their character offsets, which stay as in the
     file.) *)
  let pos ~line (p : Lexing.position) =
    { p with pos_fname = ""; pos_lnum = p.pos_lnum - line + 1 }
  in
  let remap_locations ~line si =
    let open Location in
    let pos = pos ~line in
    let location _ l =
      { l with loc_start = pos l.loc_start; loc_end = pos l.loc_end }
    in
    let attribute m (a : attribute) =
      let a' = Ast_mapper.default_mapper.attribute m a in
      Builtin_attributes.relocate_attr a.attr_name a'.attr_name;
      a'
    in
    let mapper = { Ast_mapper.default_mapper with location; attribute } in
    mapper.structure_item mapper si
  in
  let rec collect_expectations ~line acc = function
    | { pstr_desc = Pstr_extension(({txt=ext_name; _}, _payload), _);
        pstr_loc = ext_loc } :: rest
         when String.starts_with ~prefix:"expect" ext_name ->
       let kind =
         match Expect_kind.of_string ext_name with
         | Ok t -> t
         | Error () ->
            (* FIXME: not this, it's not a fixedpoint *)
            let loc = { ext_loc with loc_start = pos ~line ext_loc.loc_start;
                                     loc_end = pos ~line ext_loc.loc_end } in
            raise (Syntaxerr.(Error (Not_expecting (loc, ext_name))))
       in
       let acc = (kind, ext_loc) :: acc in
       collect_expectations ~line acc rest
    | ss -> ss, List.rev acc
  in
  (* As in the expect tool, expectations are about the group of items
     since the previous expectations: the items of a group share a tag, and
     their messages, types and output go in the expectations after the
     group's last item. [group] is the tag, first line and start of the
     current group. *)
  let rec go ?group i ss =
    match ss with
    | [] -> []
    | si :: rest ->
       let tag, line, start =
         match group with
         | Some g -> g
         | None ->
            Printf.sprintf "<phrase_%d>" i, si.pstr_loc.loc_start.pos_lnum,
            si.pstr_loc.loc_start
       in
       let rest, expectations = collect_expectations ~line [] rest in
       let group =
         if expectations = [] && rest <> [] then Some (tag, line, start)
         else begin
           let loc = { si.pstr_loc with loc_start = start } in
           phrases := (loc, tag, expectations) :: !phrases;
           None
         end
       in
       let open Ast_helper in
       let log =
         let msg = oxpect_magic ^ "\n" ^ tag ^ "\n" in
         let lid x = Location.mknoloc (Longident.Lident x) in
         let app f x = Exp.apply (Exp.ident (lid f)) [ Nolabel, x ] in
         let cmd =
           Exp.sequence
             (app "print_string" (Exp.constant (Const.string msg)))
             (Exp.sequence
                (app "flush" (Exp.ident (lid "stdout")))
                (app "flush" (Exp.ident (lid "stderr"))))
         in
         Str.eval (Exp.open_ (Opn.mk (Mod.ident (lid "Stdlib"))) cmd)
       in
       let si = remap_locations ~line si in
       items := (tag, si) :: !items;
       (match si.pstr_desc with
        | Pstr_attribute a when a.attr_name.txt = Stop_after.name ->
           stop_after := Some a
        | _ -> ());
       let loc = si.pstr_loc in
       let si = Str.include_ ~loc (Incl.mk ~loc (Mod.structure ~loc [si])) in
       if List.mem tag left_out then log :: go ?group (i+1) rest
       else log :: si :: go ?group (i+1) rest
  in
  let ss = go 0 ss in
  File.of_phrases (List.rev !phrases) [], ss, !stop_after, List.rev !items

(* At [[@@@oxpect.stop_after "typing"]], the items are type-checked one by one
   as by the toplevel (each in the environment of the previous ones, and
   without the checks of a whole compilation unit, such as that its types
   generalize), and each one's response is printed as by the toplevel, but
   without values: [val x : t], [- : t]. *)
exception Type_as_toplevel of (string * Parsetree.structure_item) list

let print_response ppf env (str : Typedtree.structure) sg =
  Printtyp.wrap_printing_env ~error:false env (fun () ->
    (* As in [Topcommon.find_eval_phrase] *)
    match str.str_items with
    | [ { str_desc =
            ( Tstr_eval (exp, _, _)
            | Tstr_value
                (Nonrecursive, [ { vb_pat = { pat_desc = Tpat_any; _ };
                                   vb_expr = exp; _ } ]) ); _ } ] ->
       let ty =
         let base = Mode.With_locality.Const.legacy in
         Out_type.prepare_for_printing [exp.exp_type];
         Out_type.tree_of_typexp ~base Type_scheme exp.exp_type
       in
       Format.fprintf ppf "@[- : %a@]@." (Format_doc.compat !Oprint.out_type) ty
    | _ ->
       match Out_type.print_items (fun _ _ -> None) env sg with
       | [] -> ()
       | items -> !Oprint.out_phrase ppf (Outcometree.Ophr_signature items))

(* What the compiler prints on stderr while [f] runs, e.g. [Misc.fatal_error]'s
   message, as the expect tool shows it with the phrase's output. *)
let capture_stderr f =
  let buf = Buffer.create 256 in
  let ppf = Format.err_formatter in
  Format.pp_print_flush ppf ();
  let saved = Format.pp_get_formatter_out_functions ppf () in
  Format.pp_set_formatter_out_functions ppf
    { saved with
      out_string = (fun s pos len -> Buffer.add_substring buf s pos len);
      out_flush = ignore };
  let restore () =
    Format.pp_print_flush ppf ();
    Format.pp_set_formatter_out_functions ppf saved
  in
  match f () with
  | x -> restore (); Buffer.contents buf, Ok x
  | exception exn -> restore (); Buffer.contents buf, Error exn

(* At ["lambda"], each item is also translated to Lambda, as by the native
   toplevel: a compilation unit [TOP<n>] per item, whose static data later
   items use. *)
let translate_as_toplevel =
  let count = ref 0 in
  let static_data = Compilation_unit.Tbl.create 16 in
  fun ~print_lambda oldenv str sg sg' ->
    incr count;
    let cu =
      Compilation_unit.create Compilation_unit.Prefix.empty
        (Compilation_unit.Name.of_string ("TOP" ^ Int.to_string !count))
    in
    let coercion =
      Includemod.signatures oldenv ~mark:false ~modes:Includemod.modes_toplevel
        sg sg'
    in
    let program =
      Translmod.transl_implementation cu
        (str, coercion, None) ~loc:Location.none
    in
    let data, rawlam =
      Slambda.eval ~cu_static_data:(Compilation_unit.Tbl.find_opt static_data)
        program.code
    in
    Compilation_unit.Tbl.replace static_data cu data;
    print_lambda ~kind:Expect_kind.Rawlambda { program with code = rawlam };
    let lam =
      Simplif.simplify_lambda rawlam
        ~restrict_to_upstream_dwarf:!Clflags.restrict_to_upstream_dwarf
        ~gdwarf_may_alter_codegen:!Dwarf_flags.gdwarf_may_alter_codegen
    in
    print_lambda ~kind:Expect_kind.Lambda { program with code = lam }

let type_as_toplevel ~translate ~print_lambda file items =
  let env = ref (Compmisc.initial_env ()) in
  let sg = ref [] in
  items |> List.iter (fun (tag, si) ->
    File.current_tag := tag;
    let oldenv = !env in
    let snap = Btype.snapshot () in
    Location.reset ();
    let stderr_txt, result =
      capture_stderr @@ fun () ->
      Typecore.reset_delayed_checks ();
      let str, sg', names, _shape, newenv =
        Typemod.type_toplevel_phrase oldenv !sg [si]
      in
      let sg'' = Typemod.Signature_names.simplify newenv names sg' in
      Includemod.check_implementation oldenv ~modes:Includemod.modes_toplevel
        sg' sg'';
      Typecore.force_delayed_checks ();
      if translate then
        translate_as_toplevel ~print_lambda oldenv str sg' sg'';
      Warnings.check_fatal ();
      let txt =
        with_ppf_to_string (fun ppf -> print_response ppf oldenv str sg'')
      in
      sg'', newenv, txt
    in
    match result with
    | Ok (sg', newenv, txt) ->
       prerr_string stderr_txt;
       env := newenv;
       sg := List.rev_append sg' !sg;
       if txt <> "" then
         File.add_text file ~create:false ~tag ~kind:Type
           (Misc.delete_eol_spaces txt)
    | Error exn ->
       Warnings.reset_fatal ();
       (try
          Location.report_exception Format.std_formatter exn;
          prerr_string stderr_txt
        with exn ->
          File.add_text file ~create:true ~tag ~kind:Error
            (Printf.sprintf "%sUncaught exception: %s\n" stderr_txt
               (Printexc.to_string exn)));
       Btype.backtrack snap);
  File.current_tag := ""

(* Under [-principal], the type checker can give different types, or messages
   (e.g. warnings that some typing is not principal). Items are also checked
   with [-principal] (in a child process, from the same state), and where it
   prints something different, an expectation [[%%expect.principal]] has what
   it prints. *)
let type_as_toplevel_with_principal ~translate ~print_lambda file items =
  flush stdout;
  flush stderr;
  let tmp = Filename.temp_file "oxpect_principal" ".bin" in
  match Unix.fork () with
  | 0 ->
     Clflags.principal := true;
     StrTbl.reset File.transcripts;
     type_as_toplevel ~translate ~print_lambda:(fun ~kind:_ _ -> ())
       (File.empty ()) items;
     (* The items of a group share a tag *)
     let tags = List.sort_uniq String.compare (List.map fst items) in
     let tr = List.map (fun tag -> tag, File.transcript tag) tags in
     Out_channel.with_open_bin tmp (fun oc -> Marshal.to_channel oc tr []);
     Unix._exit 0
  | pid ->
     type_as_toplevel ~translate ~print_lambda file items;
     let principal =
       match Unix.waitpid [] pid with
       | _, WEXITED 0 ->
          Some (In_channel.with_open_bin tmp
            (fun ic -> (Marshal.from_channel ic : (string * string list) list)))
       | _ -> None
     in
     Sys.remove tmp;
     match principal with
     | None ->
        File.add_text file ~create:true ~tag:"" ~kind:Error
          "oxpect: the -principal pass failed\n"
     | Some principal ->
        principal |> List.iter (fun (tag, txts) ->
          if txts <> File.transcript tag then
            File.add_text file ~create:true ~tag ~kind:Principal
              (String.concat "\n" txts))

(* As in the expect tool *)
let keep_original_error_size = ref false

let run filename =
  Clflags.set_target Native;
  Clflags.continue_on_type_error := true;
  (* Long messages aren't truncated, as in the expect tool *)
  if not !keep_original_error_size then Clflags.error_size := 0;
  Clflags.zap_mliless_modality_to_id := true;
  Clflags.locations := false;
  Clflags.unique_ids := false;
  (* Tests have no interface files. *)
  ignore (Warnings.parse_options false "-missing-mli");
  let original = In_channel.with_open_bin filename In_channel.input_all in
  (* Messages are printed as by the expect tool: locations in items read
     "Line 1, characters 4-5:" and quote the source, inline code is in quotes,
     and messages are separated by blank lines. *)
  Clflags.color := Some Misc.Color.Never;
  Misc.Style.(set_styles { (get_styles ()) with
    inline_code = { ansi = []; text_open = {|"|}; text_close = {|"|} } });
  let file = ref (File.empty ()) in
  let stop_after = ref Stop_after.Never in
  (* Items left out of the program after an error in the backend, with their
     messages *)
  let failed = ref [] in
  let typed = ref false in
  Compiler_hooks.register Parse_tree_impl (fun ss ->
    (* Locations in items have no file name (see [instrument]); the source
       is quoted from [original]. *)
    Location.input_name := "";
    Location.input_lexbuf := Some (Lexing.from_string original);
    let new_file, ss, stop_after_attr, items =
      instrument ~left_out:(List.map fst !failed) ss
    in
    (* Keep any errors that arose before parsing *)
    File.copy_all new_file !file;
    file := new_file;
    Option.iter (fun a -> stop_after := Stop_after.of_attribute a)
      stop_after_attr;
    Clflags.stop_after := Stop_after.compiler_pass !stop_after;
    (match !stop_after with
     | Typing | Lambda -> raise (Type_as_toplevel items)
     | Backend | Never -> ());
    ss);

  let reporter : Location.report_printer =
    let super = Location.batch_mode_printer in
    { super with
      pp = (fun self _ppf report ->
        let kind : Expect_kind.t = match report.kind with
          | Report_warning_as_error _
          | Report_alert_as_error _
          | Report_error -> Error
          | Report_warning _
          | Report_alert _ -> Warn
        in
        File.add_ppf !file
          ~sep:"\n"
          ~create:true
          ~tag:(File.tag_of_loc !file report.main.loc)
          ~kind
          (fun ppf -> super.pp self ppf report)) }
  in
  Location.report_printer := (fun () -> Location.reset (); reporter);
  Compiler_hooks.register Typed_tree_impl
    (fun (tt : Typedtree.implementation) ->
    typed := true;
    if File.has_kind !file Type then begin
      tt.structure.str_items
      |> List.iter (fun (si : Typedtree.structure_item) ->
        let loc = si.str_loc in
        match si.str_desc with
        | Tstr_include incl ->
           File.add_ppf !file ~create:false ~tag:(File.tag_of_loc !file loc)
             ~kind:Type
             (fun ppf ->
               Printtyp.wrap_printing_env ~error:false incl.incl_mod.mod_env
                 (fun () ->
                   Format.fprintf ppf "%a@."
                     (Printtyp.printed_signature "_") incl.incl_type))
        | _ -> ())
      end);
  (* Disassemble module-block Lambda terms *)
  let rec walk_lambda =
    let open Lambda in
    function
    | Llet (_, _, id, uid, e, l)
         when Ident.name id = "include" && uid = Lambda.debug_uid_none ->
       walk_lambda e @ walk_lambda l
    | Llet (_, _, _, _, Lprim (_, [Lvar incl], _), l)
         when Ident.name incl = "include" ->
       (* The included structure's fields *)
       walk_lambda l
    | Llet (_, _, id, _, e, l) -> ([id],None,e) :: walk_lambda l
    | Lletrec (fns, l) ->
       List.map (fun (f : rec_binding) -> ([f.id], None, Lfunction f.def)) fns
       @ walk_lambda l
    | Lstaticcatch (e, (lbl, ids), l, _, _) ->
       let ids = List.map (fun (id,_,_) -> id) ids in
       (ids, Some lbl, e) :: walk_lambda l
    | Lsequence (e, l) ->
       ([], None, e) :: walk_lambda l
    | _ -> []
  in
  let print_lambda ~kind (lprog : Lambda.program) =
    walk_lambda lprog.code |> List.iter (fun (ids, lbl, e) ->
      let loc =
        Lambda.try_to_find_location e
        |> Debuginfo.Scoped_location.to_location
      in
      File.add_ppf !file ~create:false ~tag:(File.tag_of_loc !file loc) ~kind
        (fun ppf ->
          let names =
            ((Option.to_list lbl |> List.map Static_label.to_string) @
             List.map Ident.name ids)
            |> String.concat " "
          in
          Format.fprintf ppf "@[<2>%s =@ %a@]@." names Printlambda.lambda e))
  in
  Compiler_hooks.register Raw_lambda (fun lprog ->
    if File.has_kind !file Rawlambda then print_lambda ~kind:Rawlambda lprog);
  Compiler_hooks.register Lambda (fun lprog ->
    if File.has_kind !file Lambda then print_lambda ~kind:Lambda lprog);

  let (module Compiler : Optcompile.S) =
    Optcompile.native
      (module Unix_for_owee : Compiler_owee.Unix_intf.S)
      ~flambda2:Flambda2.lambda_to_cmm
  in
  (* An error in the backend about an item (e.g. from the zero_alloc checks)
     stops the compilation of the whole file. The items with errors are left
     out, as the toplevel leaves out a phrase that fails, and the file is
     compiled again. Returns whether the compilation succeeded. *)
  let rec compile () =
    typed := false;
    match
      Compiler.implementation
        ~start_from:Clflags.Compiler_pass.Parsing
        ~source_file:filename
        ~output_prefix:"program"
        ~keep_symbol_tables:false
    with
    | () -> true
    | exception Type_as_toplevel items ->
       let print_lambda ~kind lprog =
         if File.has_kind !file kind then print_lambda ~kind lprog
       in
       type_as_toplevel_with_principal
         ~translate:(!stop_after = Stop_after.Lambda) ~print_lambda !file items;
       false
    | exception exn when !typed ->
       (match Location.error_of_exn exn with
        | Some (`Ok report) ->
           Location.print_report Format.std_formatter report;
           let failed_now =
             File.tags_with_errors !file
             |> List.filter (fun tag -> not (List.mem_assoc tag !failed))
           in
           failed_now <> [] && begin
             failed :=
               List.map (fun tag -> tag, File.messages !file tag) failed_now
               @ !failed;
             file := File.empty ();
             compile ()
           end
        | Some `Already_displayed | None -> raise exn)
  in
  begin try
    if compile () && !stop_after = Stop_after.Never then begin
      let exe_name = Filename.temp_file "oxpect_program" ".exe" in
      Compmisc.with_ppf_dump ~file_prefix:exe_name (fun ppf_dump ->
        Compiler.link ~ppf_dump ["./program" ^ Compiler.ext_flambda_obj]
          exe_name);
      let open Unix in
      let input_rd, input_wr = pipe ~cloexec:true () in
      let output_rd, output_wr = pipe ~cloexec:true () in
      close input_wr;
      let pid =
        create_process exe_name [| exe_name |] input_rd output_wr output_wr
      in
      close input_rd;
      close output_wr;
      let ch = in_channel_of_descr output_rd in
      let rec read_all ~tag () =
        match input_line ch with
        | s when String.ends_with ~suffix:oxpect_magic s ->
           if String.length s > String.length oxpect_magic then
             (* No trailing newline on previous line *)
             File.add_text !file ~create:true ~tag ~kind:Output
               (String.sub s 0 (String.length s - String.length oxpect_magic));
           let tag = input_line ch in
           read_all ~tag ()
        | s ->
           File.add_text !file ~create:true ~tag ~kind:Output (s ^ "\n");
           read_all ~tag ()
        | exception End_of_file -> tag
      in
      let tag = read_all ~tag:"" () in
      close_in ch;
      let _, st = waitpid [] pid in
      let status_msg =
        let strsig n =
          Printf.sprintf "%s (%d)"
            (Sys.signal_to_string n) (Sys.signal_to_int n)
        in
        match st with
        | WEXITED 0 -> None
        | WEXITED n ->
           Some (Printf.sprintf "[Process exit %d]\n" n)
        | WSIGNALED n ->
           Some (Printf.sprintf "[Process killed by %s]\n" (strsig n))
        | WSTOPPED n ->
           Some (Printf.sprintf "[Process stopped by %s]\n" (strsig n))
      in
      status_msg
      |> Option.iter (File.add_text !file ~create:true ~tag ~kind:Output)
    end
  with x ->
    Location.report_exception Format.std_formatter x
  end;
  (* Left-out items have the messages from when they failed. *)
  !failed |> List.iter (fun (tag, messages) ->
    File.set_messages !file tag messages);
  File.reassemble !file original stdout;
  if !File.misc_failed then exit 1

  

(* The native compiler's options (e.g. -nostdlib -I, -extension, -O3), which
   ocamltest passes, apply to the test. *)
module Options = Oxcaml_args.Make_optcomp_options (Oxcaml_args.Default.Optmain)

let () =
  let usage = "Usage: oxpect <options> <file>\nOptions are:" in
  let files = ref [] in
  Clflags.Opt_flag_handler.set Oxcaml_flags.opt_flag_handler;
  let options =
    ("-keep-original-error-size", Arg.Set keep_original_error_size,
     " Truncate long error messages as the compiler would")
    :: Options.list
  in
  (* Objects that the expect tool would load: at "typing", only their
     interfaces matter, which are found in the load path. *)
  let is_object f =
    List.exists (Filename.check_suffix f)
      [".cmo"; ".cma"; ".cmx"; ".cmxa"; ".cmxs"]
  in
  Arg.parse (Arg.align options)
    (fun f -> if not (is_object f) then files := f :: !files) usage;
  match !files with
  | [ filename ] -> run filename
  | _ ->
    Arg.usage (Arg.align options) usage;
    exit 2
