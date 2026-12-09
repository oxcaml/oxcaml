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

module Expect_kind = struct
  type t =
    | Error
    | Warn
    | Type
    | Lambda
    | Rawlambda
    | Output
    | Dump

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
    | "expect.dump" -> Ok Dump
    | _ -> Result.Error ()

  let to_string = function
    | Error -> "expect.error"
    | Warn -> "expect.warn"
    | Type -> "expect.type"
    | Lambda -> "expect.lambda"
    | Rawlambda -> "expect.rawlambda"
    | Output -> "expect.output"
    | Dump -> "expect.dump"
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
    (* The errors and warnings of each item, in the order they came, with
       what separates them from the previous ones *)
    messages: (Expect_kind.t * string * string) list ref StrTbl.t;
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
    { phrase_list; phrase_table; misc; kinds_present;
      messages = StrTbl.create 10 }

  let empty () = of_phrases [] []

  let has_kind (t : t) k = List.mem k t.kinds_present

  (* The tag of the item a location is in (in the item or in its
     expectations), or "" if it isn't in an item. *)
  let tag_of_loc (t : t) (loc : Location.t) =
    let pos = loc.loc_start in
    if pos.pos_fname <> "" then ""
    else
      List.fold_left (fun tag (p : phrase) ->
        if p.loc.loc_start.pos_cnum <= pos.pos_cnum then p.tag else tag)
        "" t.phrase_list

  (* [sep] separates [txt_fn ()] from the expectation's previous text. *)
  let add_text' ?(sep = "") (t : t) ~create ~tag ~kind txt_fn =
    let phrase =
      Option.value (StrTbl.find_opt t.phrase_table tag) ~default:t.misc
    in
    let txt_fn =
      match (kind : Expect_kind.t) with
      | Error | Warn ->
         let txt = txt_fn () in
         (match StrTbl.find_opt t.messages phrase.tag with
          | Some l -> l := (kind, sep, txt) :: !l
          | None -> StrTbl.add t.messages phrase.tag (ref [kind, sep, txt]));
         fun () -> txt
      | _ -> txt_fn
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

  let copy_all (dst : t) (src : t) =
    let copy_phrase (p : phrase) =
      p.expectations |> List.iter (fun (e : expectation) ->
        e.body_rev |> List.rev |> List.iter (fun txt ->
          add_text dst ~create:true ~tag:p.tag ~kind:e.kind txt))
    in
    List.iter copy_phrase src.phrase_list;
    copy_phrase src.misc

  let misc_failed = ref false

  (* When an item's messages include an error, they all go in its
     [[%%expect.error]], in the order they came, as in an expect test (and
     its [[%%expect.warn]] is empty). *)
  let single_blocks (t : t) =
    t.phrase_list |> List.iter (fun (p : phrase) ->
      match StrTbl.find_opt t.messages p.tag with
      | Some l when List.exists (fun (k, _, _) -> k = Expect_kind.Error) !l ->
         let body_rev =
           List.mapi (fun i (_, sep, txt) ->
             if i = List.length !l - 1 then txt else sep ^ txt) !l
         in
         p.expectations |> List.iter (fun (e : expectation) ->
           match e.kind with
           | Error -> e.body_rev <- body_rev
           | Warn -> e.body_rev <- []
           | _ -> ())
      | _ -> ())

  let reassemble t original oc =
    single_blocks t;
    let output_exps pos exps =
      let pos = ref pos in
      (* Existing expectations are replaced where they are, and what is
         between them and the item (;;, comments) is kept. New ones go
         before the first existing one, or else after the item. *)
      let first = List.find_map (fun (e : expectation) -> e.loc) exps in
      let upto (l : Location.t) =
        let s = String.sub original !pos (l.loc_start.pos_cnum - !pos) in
        pos := l.loc_start.pos_cnum;
        s
      in
      let txt =
        exps
        |> List.map
          (fun (e : expectation) ->
            let block =
              Printf.sprintf "[%%%%%s {|\n%s|}]"
                (Expect_kind.to_string e.kind)
                (String.concat "" (List.rev e.body_rev))
            in
            (* An existing expectation that is now empty stays, empty *)
            match e.body_rev, e.loc, first with
            | [], None, _ -> ""
            | _, Some l, _ ->
               let before = upto l in
               pos := l.loc_end.pos_cnum;
               before ^ block
            | _, None, Some l -> upto l ^ block ^ "\n"
            | _, None, None -> "\n" ^ block)
        |> String.concat ""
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
         let pos' = p.loc.loc_end.pos_cnum in
         output_orig pos pos';
         let pos', txt = output_exps pos' p.expectations in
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

(* An item's response, as the toplevel prints it but without values:
   [val x : t], and [- : t] for an expression. It is empty for an item that
   defines nothing, e.g. [let () = ...]. *)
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

(* The dumps that the test asks for with -dparsetree, -dsource, -dtypedtree
   and -dshape are printed for each item, as by the expect tool, into an
   expectation [[%%expect.dump]], with the test's -dno-locations and
   -dno-unique-ids. With -dlambda or -drawlambda, the items' Lambda code is
   in [[%%expect.lambda]] or [[%%expect.rawlambda]] (as if the test had
   such expectations). The compiler itself doesn't dump the whole
   program. *)
module Dumps = struct
  type t = {
    parsetree : bool;
    source : bool;
    typedtree : bool;
    shape : bool;
    lambda : bool;
    rawlambda : bool;
    locations : bool;
    unique_ids : bool;
  }

  let requested =
    ref { parsetree = false; source = false; typedtree = false;
          shape = false; lambda = false; rawlambda = false;
          locations = true; unique_ids = true }

  (* Takes the dumps of the command line over from the compiler *)
  let take () =
    let open Clflags in
    requested :=
      { parsetree = !dump_parsetree; source = !dump_source;
        typedtree = !dump_typedtree; shape = !dump_shape;
        lambda = !dump_lambda; rawlambda = !dump_rawlambda;
        locations = !locations; unique_ids = !unique_ids };
    List.iter (fun r -> r := false)
      [ dump_parsetree; dump_source; dump_typedtree; dump_shape;
        dump_lambda; dump_rawlambda ]

  let any () =
    let r = !requested in
    r.parsetree || r.source || r.typedtree || r.shape

  (* [f ppf] with the test's -dno-locations and -dno-unique-ids *)
  let print f ppf =
    let l = !Clflags.locations and u = !Clflags.unique_ids in
    Clflags.locations := !requested.locations;
    Clflags.unique_ids := !requested.unique_ids;
    Fun.protect (fun () -> f ppf)
      ~finally:(fun () -> Clflags.locations := l; Clflags.unique_ids := u)

  (* The items, with their tags, as [instrument] gives them to the
     compiler *)
  let items : (string * Parsetree.structure_item) list ref = ref []

  let print_item ppf si =
    let phr = Parsetree.Ptop_def [ si ] in
    if !requested.parsetree then Printast.top_phrase ppf phr;
    if !requested.source then Pprintast.top_phrase ppf phr

  (* An item's shape, as the toplevel prints it: a structure of the
     components that the item defines (their shapes are found in [env], the
     environment after all the items), whose uids have no unit name ([<.1>]
     rather than [<Program.1>]) *)
  let print_shape env ppf (sg : Types.signature) =
    let item : Types.signature_item -> Shape.Item.t = function
      | Sig_value (id, _, _) -> Shape.Item.value id
      | Sig_type (id, _, _, _) -> Shape.Item.type_ id
      | Sig_typext (id, _, _, _) -> Shape.Item.extension_constructor id
      | Sig_module (id, _, _, _, _, _) -> Shape.Item.module_ id
      | Sig_modtype (id, _, _) -> Shape.Item.module_type id
      | Sig_class (id, _, _, _) -> Shape.Item.class_ id
      | Sig_class_type (id, _, _, _) -> Shape.Item.class_type id
      | Sig_jkind (id, _, _) -> Shape.Item.jkind id
    in
    let map =
      List.fold_left (fun map si ->
        let item = item si in
        let path = Path.Pident (Types.signature_item_id si) in
        Shape.Map.add map item
          (Env.shape_of_path ~namespace:(Shape.Item.kind item) env path))
        Shape.Map.empty sg
    in
    let shape = Shape_reduce.local_reduce Env.empty (Shape.str map) in
    let txt = Format.asprintf "%a" Shape.print shape in
    let prefix = "<" ^ Env.get_current_unit_name () ^ "." in
    let n = String.length prefix in
    let buf = Buffer.create (String.length txt) in
    let rec go i =
      if i < String.length txt then
        if i + n <= String.length txt && String.sub txt i n = prefix then begin
          Buffer.add_string buf "<.";
          go (i + n)
        end else begin
          Buffer.add_char buf txt.[i];
          go (i + 1)
        end
    in
    go 0;
    Format.pp_print_string ppf (Buffer.contents buf)
end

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

let instrument (ss : Parsetree.structure) =
  let phrases = ref [] in
  Dumps.items := [];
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
     current group. A [[@@@oxpect.stop_after]], which isn't in the expect
     test, isn't in a group. *)
  let alone (si : structure_item) =
    match si.pstr_desc with
    | Pstr_attribute a -> a.attr_name.txt = "oxpect.stop_after"
    | _ -> false
  in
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
         if expectations = [] && rest <> [] && not (alone si) then
           Some (tag, line, start)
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
       (* [[@@@oxpect.stop_after]] is for oxpect: it isn't compiled. *)
       let for_oxpect =
         match si.pstr_desc with
         | Pstr_attribute a when a.attr_name.txt = Stop_after.name ->
            stop_after := Some a;
            true
         | _ -> false
       in
       if Dumps.any () && not for_oxpect then
         Dumps.items := (tag, si) :: !Dumps.items;
       let loc = si.pstr_loc in
       let si = Str.include_ ~loc (Incl.mk ~loc (Mod.structure ~loc [si])) in
       if for_oxpect then log :: go ?group (i+1) rest
       else log :: si :: go ?group (i+1) rest
  in
  let ss = go 0 ss in
  File.of_phrases (List.rev !phrases) [], ss, !stop_after

(* As in the expect tool *)
let keep_original_error_size = ref false

let run filename =
  Dumps.take ();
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
  Compiler_hooks.register Parse_tree_impl (fun ss ->
    (* Locations in items have no file name (see [instrument]); the source
       is quoted from [original]. *)
    Location.input_name := "";
    Location.input_lexbuf := Some (Lexing.from_string original);
    let new_file, ss, stop_after_attr = instrument ss in
    (* Keep any errors that arose before parsing *)
    File.copy_all new_file !file;
    file := new_file;
    if !Dumps.requested.parsetree || !Dumps.requested.source then
      List.rev !Dumps.items |> List.iter (fun (tag, si) ->
        File.add_ppf !file ~create:true ~tag ~kind:Dump
          (Dumps.print (fun ppf -> Dumps.print_item ppf si)));
    Option.iter (fun a -> stop_after := Stop_after.of_attribute a)
      stop_after_attr;
    Clflags.stop_after := Stop_after.compiler_pass !stop_after;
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
    tt.structure.str_items
    |> List.iter (fun (si : Typedtree.structure_item) ->
      let loc = si.str_loc in
      match si.str_desc with
      | Tstr_include
          ({ incl_mod = { mod_desc = Tmod_structure str; mod_env; _ }; _ }
           as incl) ->
         let tag = File.tag_of_loc !file loc in
         if !Dumps.requested.typedtree then
           File.add_ppf !file ~create:true ~tag ~kind:Dump
             (Dumps.print (fun ppf -> Printtyped.implementation ppf str));
         if !Dumps.requested.shape then
           File.add_ppf !file ~create:true ~tag ~kind:Dump
             (Dumps.print (fun ppf ->
                Dumps.print_shape tt.structure.str_final_env ppf
                  incl.incl_type));
         if File.has_kind !file Type then begin
           let txt =
             with_ppf_to_string (fun ppf ->
               print_response ppf mod_env str incl.incl_type)
           in
           if txt <> "" then
             File.add_text !file ~create:false ~tag ~kind:Type
               (Misc.delete_eol_spaces txt)
         end
      | _ -> ()));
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
  let print_lambda ?(create = false) ~kind (lprog : Lambda.program) =
    walk_lambda lprog.code |> List.iter (fun (ids, lbl, e) ->
      let loc =
        Lambda.try_to_find_location e
        |> Debuginfo.Scoped_location.to_location
      in
      (* What belongs to no item (e.g. the lines that mark the items in the
         program's output) isn't shown *)
      let tag = File.tag_of_loc !file loc in
      if tag <> "" then
        File.add_ppf !file ~create ~tag ~kind (fun ppf ->
          let names =
            ((Option.to_list lbl |> List.map Static_label.to_string) @
             List.map Ident.name ids)
            |> String.concat " "
          in
          Format.fprintf ppf "@[<2>%s =@ %a@]@." names Printlambda.lambda e))
  in
  Compiler_hooks.register Raw_lambda (fun lprog ->
    let create = !Dumps.requested.rawlambda in
    if create || File.has_kind !file Rawlambda then
      print_lambda ~create ~kind:Rawlambda lprog);
  Compiler_hooks.register Lambda (fun lprog ->
    let create = !Dumps.requested.lambda in
    if create || File.has_kind !file Lambda then
      print_lambda ~create ~kind:Lambda lprog);

  let (module Compiler : Optcompile.S) =
    Optcompile.native
      (module Unix_for_owee : Compiler_owee.Unix_intf.S)
      ~flambda2:Flambda2.lambda_to_cmm
  in
  begin try
    Compiler.implementation
      ~start_from:Clflags.Compiler_pass.Parsing
      ~source_file:filename
      ~output_prefix:"program"
      ~keep_symbol_tables:false;
    if !stop_after = Stop_after.Never then begin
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
  Arg.parse (Arg.align options) (fun f -> files := f :: !files) usage;
  match !files with
  | [ filename ] -> run filename
  | _ ->
    Arg.usage (Arg.align options) usage;
    exit 2
