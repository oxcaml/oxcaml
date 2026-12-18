(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*       Fabrice Le Fessant, EPI Gallium, INRIA Paris-Rocquencourt        *)
(*                                                                        *)
(*   Copyright 2013 Institut National de Recherche en Informatique et     *)
(*     en Automatique.                                                    *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

open Clflags

exception Exit_with_status of int

let output_prefix name =
  let oname =
    match !output_name with
    | None -> name
    | Some n -> if !compile_only then (output_name := None; n) else name in
  Filename.remove_extension oname

let print_version_and_library compiler =
  Printf.printf "The OCaml %s, version " compiler;
  print_string Config.version; print_newline();
  print_string "Standard library directory: ";
  print_string Config.standard_library; print_newline();
  raise (Exit_with_status 0)

let print_version_string () =
  print_string Config.version; print_newline();
  raise (Exit_with_status 0)

let print_standard_library () =
  print_string Config.standard_library; print_newline();
  raise (Exit_with_status 0)

let fatal err =
  prerr_endline err;
  raise (Exit_with_status 2)

let fatalf fmt = Printf.ksprintf fatal fmt

let extract_output = function
  | Some s -> s
  | None ->
      fatal "Please specify the name of the output file, using option -o"

let warn_once =
  let seen = Hashtbl.create 7 in
  fun message ->
    if not (Hashtbl.mem seen message) then begin
      Hashtbl.add seen message ();
      prerr_endline ("Warning: " ^ message)
    end

let warn_jsir_ignore target what =
  warn_once ("ignoring " ^ what ^ " when targeting "
             ^ Jsir_target.program_name target)

(* The files given on the command line that are recorded like C stubs and
   passed to [js_of_ocaml build-runtime] or [wasm_of_ocaml build-runtime] (to
   [compile] with [-link-jsir]). *)
let is_jsir_stub name =
  match jsir_target () with
  | None -> false
  | Some Js -> Filename.check_suffix name ".js"
  | Some Wasm ->
    Filename.check_suffix name ".js"
    || Filename.check_suffix name ".wat"
    || Filename.check_suffix name ".wast"
    || Filename.check_suffix name ".wasm"

let default_output = function
  | Some s -> s
  | None -> Config.default_executable_name

let first_include_dirs = ref []
let last_include_dirs = ref []
let first_ccopts = ref []
let last_ccopts = ref []
let jsoo_opts =
  List.map (fun phase -> phase, (ref [], ref []))
    Clflags.Jsoo_phase.all
let first_jsoo_opts phase = fst (List.assoc phase jsoo_opts)
let last_jsoo_opts phase = snd (List.assoc phase jsoo_opts)
let add_first_jsoo_opt phase v =
  let r = first_jsoo_opts phase in
  r := v :: !r
let first_ppx = ref []
let last_ppx = ref []
let first_objfiles = ref []
let last_objfiles = ref []
let stop_early = ref false


type filename = string

type readenv_position =
  Before_args | Before_compile of filename | Before_link

(* Syntax of OCAMLPARAM: SEP?(name=VALUE SEP)* _ (SEP name=VALUE)*
   where VALUE should not contain SEP, and SEP is ',' if unspecified,
   or ':', '|', ';', ' ' or ',' *)
exception SyntaxError of string

let print_error ppf msg =
  Location.print_warning Location.none ppf
    (Warnings.Bad_env_variable ("OCAMLPARAM", msg))

let parse_args s =
  let args =
    let len = String.length s in
    if len = 0 then []
    else
      (* allow first char to specify an alternative separator in ":|; ," *)
      match s.[0] with
      | ( ':' | '|' | ';' | ' ' | ',' ) as c ->
         List.tl (String.split_on_char c s)
      | _ -> String.split_on_char ',' s
  in
  let rec iter is_after args before after =
    match args with
      [] ->
      if not is_after then
        raise (SyntaxError "no '_' separator found")
      else
        (List.rev before, List.rev after)
    | "" :: tail -> iter is_after tail before after
    | "_" :: _ when is_after -> raise (SyntaxError "too many '_' separators")
    | "_" :: tail -> iter true tail before after
    | arg :: tail ->
      let binding = try
        Misc.cut_at arg '='
      with Not_found ->
        raise (SyntaxError ("missing '=' in " ^ arg))
      in
      if is_after then
        iter is_after tail before (binding :: after)
      else
        iter is_after tail (binding :: before) after
  in
  iter false args [] []

let setter ppf f name options s =
  try
    let bool = match s with
      | "0" -> false
      | "1" -> true
      | _ -> raise Not_found
    in
    List.iter (fun b -> b := f bool) options
  with Not_found ->
    Printf.ksprintf (print_error ppf)
      "bad value %s for %s" s name

let int_setter ppf name option s =
  try
    option := int_of_string s
  with _ ->
    Printf.ksprintf (print_error ppf)
      "non-integer parameter %s for %S" s name

let int_option_setter ppf name option s =
  try
    option := Some (int_of_string s)
  with _ ->
    Printf.ksprintf (print_error ppf)
      "non-integer parameter %s for %S" s name

let int_option_with_none ppf name option s =
  if String.equal s "none"
  then option := None
  else
    try
      option := Some (int_of_string s)
    with _ ->
      Printf.ksprintf (print_error ppf)
        "non-integer parameter %s for %S (expected integer or 'none')" s name

(*
let float_setter ppf name option s =
  try
    option := float_of_string s
  with _ ->
    Location.print_warning Location.none ppf
      (Warnings.Bad_env_variable
         ("OCAMLPARAM", Printf.sprintf "non-float parameter for \"%s\"" name))
*)

let check_bool ppf name s =
  match s with
  | "0" -> false
  | "1" -> true
  | _ ->
    Printf.ksprintf (print_error ppf)
      "bad value %s for %s" s name;
    false

(* The alerts that the stdlib puts on functions that upstream OCaml has
   without them, such as [Sys.signal], [Domain.spawn] and [Effect.perform]. *)
let upstream_source_alerts =
  [ "unsafe_multidomain"; "do_not_spawn_domains"; "unsafe_effects" ]

(* The alerts that [set_upstream_source] turned off. *)
let upstream_source_alerts_turned_off = ref []

let set_upstream_source () =
  if not !upstream_source then begin
    upstream_source := true;
    syntax_quotations := false;
    Language_extension.(set_universe_and_enable_all No_extensions);
    let is_active kind =
      Warnings.alert_is_active
        { kind; message = ""; def = Location.none; use = Location.none }
    in
    let active = List.filter is_active upstream_source_alerts in
    List.iter (fun kind -> Warnings.parse_alert_option ("-" ^ kind)) active;
    upstream_source_alerts_turned_off := active
  end

(* Clears the flag and turns on again the alerts that the flag turned off, so
   that they do not stay off for the files that follow. It leaves the extension
   universe and the syntax quotations as they are. *)
let clear_upstream_source () =
  upstream_source := false;
  List.iter
    (fun kind -> Warnings.parse_alert_option ("+" ^ kind))
    !upstream_source_alerts_turned_off;
  upstream_source_alerts_turned_off := []

let check_int ppf name s =
  match int_of_string s with
  | i -> Some i
  | exception _ ->
      Printf.ksprintf (print_error ppf)
        "bad value %s for %s" s name;
      None

let check_relative_path ~on_error name s =
  if Filename.is_relative s then Some s
  else begin
    on_error (Printf.sprintf "%s path must be relative, got: %s" name s);
    None
  end

let uident_arg ~flag ~expected s =
  match Parse.simple_module_path (Lexing.from_string s) with
  | Lident name -> name
  | Ldot _ | Lapply _ | exception (Syntaxerr.Error _ | Lexer.Error _) ->
      raise (Arg.Bad (Printf.sprintf "%s expects %s, got %s" flag expected s))

let unit_arg ~flag s = uident_arg ~flag ~expected:"a compilation unit" s

let module_name_arg ~flag s = uident_arg ~flag ~expected:"a module name" s

let add_scope_args ppf v scope_arg =
  List.iter
    (fun s ->
       match scope_arg s with
       | arg -> scope_args := arg :: !scope_args
       | exception Arg.Bad msg -> print_error ppf msg)
    (String.split_on_char ',' v)

let decode_compiler_pass ppf v ~name ~filter =
  let module P = Clflags.Compiler_pass in
  let passes = P.available_pass_names ~filter ~native:(target_is_native ()) in
  begin match List.find_opt (String.equal v) passes with
  | None ->
    Printf.ksprintf (print_error ppf)
      "bad value %s for option \"%s\" (expected one of: %s)"
      v name (String.concat ", " passes);
    None
  | Some v -> P.of_string v
  end

let set_compiler_pass ppf ~name v flag ~filter =
  match decode_compiler_pass ppf v ~name ~filter with
  | None -> ()
  | Some pass ->
    match !flag with
    | None -> flag := Some pass
    | Some p ->
      if not (p = pass) then begin
        Printf.ksprintf (print_error ppf)
          "Please specify at most one %s <pass>." name
      end

let decode_flambda_invariants ppf v ~name =
  match v with
  | "0" -> Some No_checks
  | "1" -> Some Light_checks
  | "heavy" -> Some Heavy_checks
  | _ ->
    Printf.ksprintf (print_error ppf)
      "bad value %s for %s" v name;
    None

let set_flambda_invariants ppf ~name v flag =
  match decode_flambda_invariants ppf v ~name with
  | None -> ()
  | Some checks -> flag := checks

let handle_dump_option ppf v =
  let module D = Clflags.Dump_option in
  let value, key =
    (* "foo"  => true, "foo"
       "-foo" => false, "foo"
       "+foo" => true, "foo" *)
    let tail () = String.sub v 1 (String.length v - 1) in
    if String.starts_with ~prefix:"-" v
    then false, tail ()
    else if String.starts_with ~prefix:"+" v
    then true, tail ()
    else true, v
  in
  match D.of_string key with
  | None ->
      Printf.ksprintf (print_error ppf)
        "bad value %s for option \"dump\"." key
  | Some option ->
  match D.available option with
  | Error msg ->
      Printf.ksprintf (print_error ppf)
        "dump=%s: %s." key msg
  | Ok () ->
      D.flag option := value

(* 'can-discard=' specifies which arguments can be discarded without warning
   because they are not understood by some versions of OCaml. *)
let can_discard = ref []
let warnings_for_discarded_params = ref false

let extra_params = ref None
let set_extra_params params = extra_params := params

let parse_warnings error v =
  Option.iter Location.(prerr_alert none) @@ Warnings.parse_options error v

let read_one_param ppf position name v =
  let set name options s =  setter ppf (fun b -> b) name options s in
  let clear name options s = setter ppf (fun b -> not b) name options s in
  let save_ir ~filter ~setter =
    if target_is_native () then begin
      match decode_compiler_pass ppf v ~name ~filter with
      | None -> ()
      | Some pass -> setter pass true
    end
  in
  let compat name s =
    let error_if_unset = function
      | true -> true
      | false ->
        Printf.ksprintf (print_error ppf)
          "Unsetting %s is not supported anymore" name;
        true
    in
    setter ppf error_if_unset name [ ref true ] s
  in
  let handled =
    match !extra_params with
    | Some h -> h ppf position name v
    | None -> false
  in
  if not handled then
  match name with
  | "g" -> set "g" [ Clflags.debug ] v
  | "gupstream-dwarf" ->
      (match v with
      | "0" -> Clflags.no_restrict_to_upstream_dwarf ()
      | "1" -> Clflags.set_restrict_to_upstream_dwarf ()
      | _ -> Printf.ksprintf (print_error ppf) "bad value %s for %s" v name)
  | "bin-annot" -> set "bin-annot" [ Clflags.binary_annotations ] v
  | "bin-annot-cms" -> set "bin-annot-cms" [ Clflags.binary_annotations_cms ] v
  | "afl-instrument" -> set "afl-instrument" [ Clflags.afl_instrument ] v
  | "afl-inst-ratio" ->
      int_setter ppf "afl-inst-ratio" afl_inst_ratio v
  | "gated-trace-pc-guard" ->
      set "gated-trace-pc-guard" [ Clflags.gated_trace_pc_guard ] v
  | "gated-trace-pc-guard-define-gate" ->
      set "gated-trace-pc-guard-define-gate"
        [ Clflags.gated_trace_pc_guard_define_gate ] v
  | "annot" -> set "annot" [ Clflags.annotations ] v
  | "absname" -> set "absname" [ Clflags.absname ] v
  | "compat-32" -> set "compat-32" [ bytecode_compatible_32 ] v
  | "noassert" -> set "noassert" [ noassert ] v
  | "noautolink" -> set "noautolink" [ no_auto_link ] v
  | "nostdlib" -> set "nostdlib" [ no_std_include ] v
  | "no-auto-include-otherlibs" -> set "nostdlib" [ no_auto_include_otherlibs ] v
  | "nocwd" -> set "nocwd" [ no_cwd ] v
  | "upstream-source" ->
    if check_bool ppf name v
    then set_upstream_source ()
    else clear_upstream_source ()
  | "linkall" -> set "linkall" [ link_everything ] v
  | "llvm-backend" -> set "llvm-backend" [ Clflags.llvm_backend ] v
  | "nolabels" -> set "nolabels" [ classic ] v
  | "principal" -> set "principal"  [ principal ] v
  | "rectypes" -> set "rectypes" [ recursive_types ] v
  | "safe-string" -> compat "safe-string" v (* kept for compatibility *)
  | "strict-sequence" -> set "strict-sequence" [ strict_sequence ] v
  | "strict-formats" -> set "strict-formats" [ strict_formats ] v
  | "syntax-quotations" -> set "syntax-quotations" [ syntax_quotations ] v
  | "legacy-mode-syntax" ->
      set "legacy-mode-syntax" [ legacy_mode_syntax ] v
  | "thread" -> set "thread" [ use_threads ] v
  | "unboxed-types" -> set "unboxed-types" [ unboxed_types ] v
  | "unsafe" -> set "unsafe" [ unsafe ] v
  | "verbose" -> set "verbose" [ verbose ] v
  | "verbose-types" -> set "verbose_types" [ verbose_types ] v
  | "nopervasives" -> set "nopervasives" [ nopervasives ] v
  | "slash" -> set "slash" [ force_slash ] v (* for ocamldep *)
  | "no-slash" -> clear "no-slash" [ force_slash ] v (* for ocamldep *)
  | "keep-docs" -> set "keep-docs" [ Clflags.keep_docs ] v
  | "keep-locs" -> set "keep-locs" [ Clflags.keep_locs ] v
  | "probes" -> set "probes" [ Clflags.probes ] v
  | "probes_optimized" ->
    set "probes-optimized" [ Clflags.emit_optimized_probes ] v

  | "compact" -> clear "compact" [ optimize_for_speed ] v
  | "no-app-funct" -> clear "no-app-funct" [ applicative_functors ] v
  | "nodynlink" -> clear "nodynlink" [ dlcode ] v
  | "short-paths" -> clear "short-paths" [ real_paths ] v
  | "no-alias-deps" -> set "no-alias-deps" [ no_alias_deps ] v
  | "typing-recovery" -> set "typing-recovery" [ typing_recovery ] v
  | "opaque" -> set "opaque" [ opaque ] v

  | "pp" -> preprocessor := Some v
  | "runtime-variant" -> runtime_variant := v
  | "with-runtime" -> set "with-runtime" [ with_runtime ] v
  | "open" -> add_scope_args ppf v (fun n -> Open n)
  | "open-cmi" ->
      add_scope_args ppf v (fun path ->
        Open_cmi { path; cmx_guaranteed = false })
  | "open-cmi-x" ->
      add_scope_args ppf v (fun path ->
        Open_cmi { path; cmx_guaranteed = true })
  | "open-global" ->
      add_scope_args ppf v (fun s -> Open_global (unit_arg ~flag:name s))
  | "bind" ->
      add_scope_args ppf v (fun s ->
        match Misc.cut_at s '=' with
        | bound, intf ->
            Bind (module_name_arg ~flag:name bound, unit_arg ~flag:name intf)
        | exception Not_found ->
            raise (Arg.Bad (name ^ " expects <name>=<unit>, got " ^ s)))
  | "cc" -> c_compiler := Some v

  | "clambda-checks" -> set "clambda-checks" [ clambda_checks ] v

  | "function-sections" ->
    set "function-sections" [ Clflags.function_sections ] v
  (* assembly sources *)
  |  "s" ->
    set "s" [ Clflags.keep_asm_file ; Clflags.keep_startup_file ] v
  |  "S" -> set "S" [ Clflags.keep_asm_file ] v
  |  "dstartup" -> set "dstartup" [ Clflags.keep_startup_file ] v

  (* warn-errors *)
  | "we" | "warn-error" -> parse_warnings true v
  (* warnings *)
  |  "w"  ->               parse_warnings false v
  (* warn-errors *)
  | "wwe" ->               parse_warnings false v
  (* alerts *)
  | "alert" ->             Warnings.parse_alert_option v

  (* inlining *)
  | "inline" ->
      let module F = Float_arg_helper in
      begin match F.parse_no_error v inline_threshold with
      | F.Ok -> ()
      | F.Parse_failed exn ->
          Printf.ksprintf (print_error ppf)
            "bad syntax %s for \"inline\": %s" v (Printexc.to_string exn)
      end

  | "inline-toplevel" ->
    Int_arg_helper.parse v
      "Bad syntax in OCAMLPARAM for 'inline-toplevel'"
      inline_toplevel_threshold

  | "rounds" -> int_option_setter ppf "rounds" simplify_rounds v
  | "inline-max-unroll" ->
    Int_arg_helper.parse v "Bad syntax in OCAMLPARAM for 'inline-max-unroll'"
      inline_max_unroll
  | "inline-call-cost" ->
    Int_arg_helper.parse v
      "Bad syntax in OCAMLPARAM for 'inline-call-cost'"
      inline_call_cost
  | "inline-alloc-cost" ->
    Int_arg_helper.parse v
      "Bad syntax in OCAMLPARAM for 'inline-alloc-cost'"
      inline_alloc_cost
  | "inline-prim-cost" ->
    Int_arg_helper.parse v
      "Bad syntax in OCAMLPARAM for 'inline-prim-cost'"
      inline_prim_cost
  | "inline-branch-cost" ->
    Int_arg_helper.parse v
      "Bad syntax in OCAMLPARAM for 'inline-branch-cost'"
      inline_branch_cost
  | "inline-indirect-cost" ->
    Int_arg_helper.parse v
      "Bad syntax in OCAMLPARAM for 'inline-indirect-cost'"
      inline_indirect_cost
  | "inline-lifting-benefit" ->
    Int_arg_helper.parse v
      "Bad syntax in OCAMLPARAM for 'inline-lifting-benefit'"
      inline_lifting_benefit
  | "inline-branch-factor" ->
    Float_arg_helper.parse v
      "Bad syntax in OCAMLPARAM for 'inline-branch-factor'"
      inline_branch_factor
  | "inline-max-depth" ->
    Int_arg_helper.parse v
      "Bad syntax in OCAMLPARAM for 'inline-max-depth'"
      inline_max_depth
  | "type-to-shape-max-depth" ->
    int_option_with_none ppf "type-to-shape-max-depth"
      type_to_shape_max_depth v
  | "gdwarf-config-shape-reduce-depth" ->
    int_option_with_none ppf "gdwarf-config-shape-reduce-depth"
      gdwarf_config_shape_reduce_depth v
  | "gdwarf-config-shape-eval-depth" ->
    int_option_with_none ppf "gdwarf-config-shape-eval-depth"
      gdwarf_config_shape_eval_depth v
  | "gdwarf-config-max-cms-files-per-unit" ->
    int_option_with_none ppf "gdwarf-config-max-cms-files-per-unit"
      gdwarf_config_max_cms_files_per_unit v
  | "gdwarf-config-max-cms-files-per-variable" ->
    int_option_with_none ppf "gdwarf-config-max-cms-files-per-variable"
      gdwarf_config_max_cms_files_per_variable v
  | "gdwarf-config-max-shape-reduce-steps-per-variable" ->
    int_option_with_none ppf
      "gdwarf-config-max-shape-reduce-steps-per-variable"
      gdwarf_config_max_shape_reduce_steps_per_variable v
  | "gdwarf-config-max-evaluation-steps-per-variable" ->
    int_option_with_none ppf
      "gdwarf-config-max-evaluation-steps-per-variable"
      gdwarf_config_max_evaluation_steps_per_variable v
  | "gdwarf-config-shape-reduce-fuel" ->
    int_option_with_none ppf "gdwarf-config-shape-reduce-fuel"
      gdwarf_config_shape_reduce_fuel v
  | "Oclassic" -> if check_bool ppf "Oclassic" v then Clflags.set_oclassic ()
  | "O2" -> if check_bool ppf "O2" v then Clflags.set_o2 ()
  | "O3" -> if check_bool ppf "O3" v then Clflags.set_o3 ()
  | "O4" -> if check_bool ppf "O4" v then Clflags.set_o4 ()
  | "unbox-closures" ->
      set "unbox-closures" [ unbox_closures ] v
  | "unbox-closures-factor" ->
      int_setter ppf "unbox-closures-factor" unbox_closures_factor v
  | "remove-unused-arguments" ->
      set "remove-unused-arguments" [ remove_unused_arguments ] v

  | "inlining-report" ->
      if target_is_native () then
        set "inlining-report" [ inlining_report ] v

  | "flambda-verbose" ->
      set "flambda-verbose" [ dump_flambda_verbose ] v
  | "flambda-invariants" ->
    set_flambda_invariants ppf ~name v flambda_invariant_checks
  | "cmm-invariants" ->
      set "cmm-invariants" [ cmm_invariants ] v
  | "cmm-check-machtypes" -> set "cmm-check-machtypes" [ check_machtypes ] v
  | "linscan" ->
      set "linscan" [ use_linscan ] v
  | "insn-sched" -> set "insn-sched" [ insn_sched ] v
  | "no-insn-sched" -> clear "insn-sched" [ insn_sched ] v

  (* color output *)
  | "color" ->
      begin match color_reader.parse v with
      | None ->
        Printf.ksprintf (print_error ppf)
          "bad value %s for \"color\", (%s)" v color_reader.usage
      | Some setting -> color := Some setting
      end

  | "error-style" ->
      begin match error_style_reader.parse v with
      | None ->
          Printf.ksprintf (print_error ppf)
            "bad value %s for \"error-style\", (%s)" v error_style_reader.usage
      | Some setting -> error_style := Some setting
      end

  | "intf-suffix" -> Config.interface_suffix := v

  | "I" | "Ix" ->
    let cmx_guaranteed = String.equal name "Ix" in
    let entry : Clflags.include_dir = { path = v; cmx_guaranteed } in
    begin match position with
    | Before_args -> first_include_dirs := entry :: !first_include_dirs
    | Before_link | Before_compile _ ->
      last_include_dirs := entry :: !last_include_dirs
    end

  | "cclib" ->
    begin
      match position with
      | Before_compile _ -> ()
      | Before_link | Before_args ->
        ccobjs := Misc.rev_split_words v @ !ccobjs
    end

  | "ccopt"
  | "ccopts"
    ->
    begin
      match position with
      | Before_link | Before_compile _ ->
        last_ccopts := v :: !last_ccopts
      | Before_args ->
        first_ccopts := v :: !first_ccopts
    end

  | "jsoo-opt" | "jsoo-opt-compile" | "jsoo-opt-archive" | "jsoo-opt-runtime"
  | "jsoo-opt-link" ->
    let phase : Clflags.Jsoo_phase.t =
      match name with
      | "jsoo-opt" -> All
      | "jsoo-opt-compile" -> Compile
      | "jsoo-opt-archive" -> Archive
      | "jsoo-opt-runtime" -> Runtime
      | _ -> Link
    in
    begin
      match position with
      | Before_link | Before_compile _ ->
        let r = last_jsoo_opts phase in
        r := v :: !r
      | Before_args -> add_first_jsoo_opt phase v
    end

  | "ppx" ->
    begin
      match position with
      | Before_link | Before_compile _ ->
        last_ppx := v :: !last_ppx
      | Before_args ->
        first_ppx := v :: !first_ppx
    end


  | "cmo" | "cma" ->
    if not (target_is_native ()) then
    begin
      match position with
      | Before_link | Before_compile _ ->
        last_objfiles := v ::! last_objfiles
      | Before_args ->
        first_objfiles := v :: !first_objfiles
    end

  | "cmx" | "cmxa" ->
    if target_is_native () then
    begin
      match position with
      | Before_link | Before_compile _ ->
        last_objfiles := v ::! last_objfiles
      | Before_args ->
        first_objfiles := v :: !first_objfiles
    end

  | "pic" ->
    if target_is_native () then
      set "pic" [ pic_code ] v

  | "can-discard" ->
    can_discard := v ::!can_discard

  | "timings" | "counters" | "profile" ->
    let if_on = match name with
      | "timings" -> [ `Time ]
      | "counters" -> [ `Counters ]
      | "profile" -> Profile.all_columns
      | _ -> assert false
    in
     set_profile_columns (if check_bool ppf name v then if_on else [])

  | "profile-level" ->
    (match int_of_string_opt v with
     | Some n when n >= 0 -> set_profile_level n
     | _ ->
       Printf.ksprintf (print_error ppf)
         "bad value %s for %S" v name)

  | "timings-precision" ->
     int_setter ppf "timings-precision" timings_precision v

  | "granularity" -> Clflags.set_profile_granularity v

  | "stop-after" ->
    set_compiler_pass ppf v ~name Clflags.stop_after ~filter:(fun _ -> true)

  | "save-ir-after" ->
    save_ir
      ~filter:Clflags.Compiler_pass.can_save_ir_after
      ~setter:set_save_ir_after
  | "save-ir-before" ->
    save_ir
      ~filter:Clflags.Compiler_pass.can_save_ir_before
      ~setter:set_save_ir_before
  | "dump-into-file" -> Clflags.dump_into_file := true
  | "dump-into-csv" -> Clflags.dump_into_csv := true
  | "dump-dir" -> Clflags.dump_dir := Some v
  | "enable-action-trace" ->
      set "enable-action-trace" [ Clflags.enable_action_trace ] v
  | "debug-action-trace" ->
      set "debug-action-trace" [ Clflags.debug_action_trace ] v
  | "profile-action-trace" ->
      set_profile_action_trace (check_bool ppf name v)
  | "profile-output" ->
    (check_relative_path ~on_error:(print_error ppf) "profile-output" v)
    |> Option.iter (fun path -> Clflags.profile_output_name := Some path)

  | "extension" -> Language_extension.enable_of_string_exn v
  | "no-ikinds" -> clear "no-ikinds" [ Clflags.ikinds ] v
  | "ikinds-debug" -> set "ikinds-debug" [ Clflags.ikinds_debug ] v
  | "disable-all-extensions" ->
    if check_bool ppf name v then
      Language_extension.set_universe_and_enable_all No_extensions

  | "dump" ->
      handle_dump_option ppf v

  |  "keywords"  -> Clflags.keyword_edition := Some v

  | _ ->
    if !warnings_for_discarded_params &&
       not (List.mem name !can_discard) then begin
      can_discard := name :: !can_discard;
      Printf.ksprintf (print_error ppf)
        "Warning: discarding value of variable %S in OCAMLPARAM\n%!"
        name
    end

let read_OCAMLPARAM ppf position =
  try
    let s = Sys.getenv "OCAMLPARAM" in
    Warnings.parsed_ocamlparam := s;
    if s <> "" then
      let (before, after) =
        try
          parse_args s
        with SyntaxError s ->
          print_error ppf s;
          [],[]
      in
      List.iter (fun (name, v) -> read_one_param ppf position name v)
        (match position with
           Before_args -> before
         | Before_compile _ | Before_link -> after)
  with Not_found -> ()

(* OCAMLPARAM passed as file *)

type pattern =
  | Filename of string
  | Any

type file_option = {
  pattern : pattern;
  name : string;
  value : string;
}

let scan_line ic =
  Scanf.bscanf ic "%[0-9a-zA-Z_.*/] : %[a-zA-Z_-] = %s "
    (fun pattern name value ->
       let pattern =
         match pattern with
         | "*" -> Any
         | _ -> Filename pattern
       in
       { pattern; name; value })

let load_config ppf filename =
  match open_in_bin filename with
  | exception e ->
      Location.errorf ~loc:(Location.in_file filename)
        "Cannot open file %s" (Printexc.to_string e)
      |> Location.print_report ppf;
      raise Exit
  | ic ->
      let sic = Scanf.Scanning.from_channel ic in
      let rec read line_number line_start acc =
        match scan_line sic with
        | exception End_of_file ->
            close_in ic;
            acc
        | exception Scanf.Scan_failure error ->
            let position = Lexing.{
                pos_fname = filename;
                pos_lnum = line_number;
                pos_bol = line_start;
                pos_cnum = pos_in ic;
              }
            in
            let loc = Location.{
                loc_start = position;
                loc_end = position;
                loc_ghost = false;
              }
            in
            Location.errorf ~loc "Configuration file error %s" error
            |> Location.print_report ppf;
            close_in ic;
            raise Exit
        | line ->
            read (line_number + 1) (pos_in ic) (line :: acc)
      in
      let lines = read 0 0 [] in
      lines

let matching_filename filename { pattern } =
  match pattern with
  | Any -> true
  | Filename pattern ->
    let filename = String.lowercase_ascii filename in
    let pattern = String.lowercase_ascii pattern in
    filename = pattern

let apply_config_file ppf position =
  let config_file =
    Filename.concat Config.standard_library "ocaml_compiler_internal_params"
  in
  let config =
    if Sys.file_exists config_file then
      load_config ppf config_file
    else
      []
  in
  let config =
    match position with
    | Before_compile filename ->
      List.filter (matching_filename filename) config
    | Before_args | Before_link ->
      List.filter (fun { pattern } -> pattern = Any) config
  in
  List.iter (fun { name; value } -> read_one_param ppf position name value)
    config

let readenv ppf position =
  last_include_dirs := [];
  last_ccopts := [];
  List.iter (fun phase -> last_jsoo_opts phase := []) Clflags.Jsoo_phase.all;
  last_ppx := [];
  last_objfiles := [];
  apply_config_file ppf position;
  read_OCAMLPARAM ppf position;
  all_ccopts := !last_ccopts @ !first_ccopts;
  List.iter (fun phase ->
      Clflags.jsoo_opts phase :=
        !(last_jsoo_opts phase) @ !(first_jsoo_opts phase))
    Clflags.Jsoo_phase.all;
  (* [-target] is only known once the arguments have been parsed, so these
     checks are meaningful from [Before_compile] and [Before_link] on. *)
  (match position with
   | Before_args -> ()
   | Before_compile _ | Before_link ->
     (match Clflags.jsir_target () with
      | Some target when !all_ccopts <> [] ->
        warn_jsir_ignore target "-ccopt";
        all_ccopts := []
      | Some _ | None -> ());
     if not (Clflags.target_is_jsir ()) && !Clflags.link_jsir then
       warn_once "ignoring -link-jsir, which is only used when \
                  targeting js_of_ocaml or wasm_of_ocaml";
     if not (Clflags.target_is_jsir ()) then
       List.iter (fun phase ->
           if !(Clflags.jsoo_opts phase) <> [] then
             warn_once ("ignoring " ^ Clflags.Jsoo_phase.flag phase
                        ^ ", which is only used when targeting js_of_ocaml \
                           or wasm_of_ocaml"))
         Clflags.Jsoo_phase.all);
  all_ppx := !last_ppx @ !first_ppx

let get_objfiles ~with_ocamlparam =
  if with_ocamlparam then
    List.rev (!last_objfiles @ !objfiles @ !first_objfiles)
  else
    List.rev !objfiles

let has_linker_inputs = ref false





type deferred_action =
  | ProcessImplementation of string
  | ProcessInterface of string
  | ProcessCFile of string
  | ProcessOtherFile of string
  | ProcessObjects of string list
  | ProcessDLLs of bool * string list

let c_object_of_filename name =
  Filename.chop_suffix (Filename.basename name) ".c" ^ Config.ext_obj

let process_action
    (ppf, implementation, interface, ocaml_mod_ext, ocaml_lib_ext) action
    ~keep_symbol_tables =
  let impl ~start_from name =
    readenv ppf (Before_compile name);
    let opref = output_prefix name in
    implementation ~start_from ~source_file:name ~output_prefix:opref
      ~keep_symbol_tables;
    objfiles := (opref ^ ocaml_mod_ext) :: !objfiles
  in
  match action with
  | ProcessImplementation name ->
      impl ~start_from:Compiler_pass.Parsing name
  | ProcessInterface name ->
      readenv ppf (Before_compile name);
      let opref = output_prefix name in
      interface ~source_file:name ~output_prefix:opref;
      if !make_package then objfiles := (opref ^ ".cmi") :: !objfiles
  | ProcessCFile name ->
      readenv ppf (Before_compile name);
      begin match Clflags.jsir_target () with
      | Some target -> warn_jsir_ignore target ("C source file " ^ name)
      | None ->
        Location.input_name := name;
        let obj_name = match !output_name with
          | None -> c_object_of_filename name
          | Some n -> n
        in
        if Ccomp.compile_file ?output:!output_name name <> 0
        then raise (Exit_with_status 2);
        ccobjs := obj_name :: !ccobjs
      end
  | ProcessObjects names ->
      begin match Clflags.jsir_target () with
      | Some target ->
        List.iter (fun name -> warn_jsir_ignore target ("-cclib " ^ name))
          names
      | None ->
        ccobjs := names @ !ccobjs
      end
  | ProcessDLLs (suffixed, names) ->
      dllibs := (List.map (fun n -> (~suffixed, n)) names) @ !dllibs
  | ProcessOtherFile name ->
      if !Clflags.functorize then
        (* Anonymous args are module names, not filepaths. *)
        objfiles := name :: !objfiles
      else if Filename.check_suffix name ocaml_mod_ext
      || Filename.check_suffix name ocaml_lib_ext then
        objfiles := name :: !objfiles
      else if !Clflags.instantiate then
        (* Other anonymous args are the names of argument units. *)
        objfiles := name :: !objfiles
      else if Filename.check_suffix name ".cmi" && !make_package then
        objfiles := name :: !objfiles
      else if is_jsir_stub name then begin
        has_linker_inputs := true;
        ccobjs := name :: !ccobjs
      end
      else if Filename.check_suffix name Config.ext_obj
           || Filename.check_suffix name Config.ext_lib then begin
        match Clflags.jsir_target () with
        | Some target -> warn_jsir_ignore target ("object file " ^ name)
        | None ->
          has_linker_inputs := true;
          ccobjs := name :: !ccobjs
      end
      else if not (target_is_native ())
           && Filename.check_suffix name Config.ext_dll then
        dllibs := (~suffixed:false, name) :: !dllibs
      else
        match Compiler_pass.of_input_filename name with
        | Some start_from ->
          Location.input_name := name;
          impl ~start_from name
        | None -> raise(Arg.Bad("Don't know what to do with " ^ name))


let action_of_file name =
  if Filename.check_suffix name ".ml"
  || Filename.check_suffix name ".mlt" then
    ProcessImplementation name
  else if Filename.check_suffix name !Config.interface_suffix then
    ProcessInterface name
  else if Filename.check_suffix name ".c" then
    ProcessCFile name
  else
    ProcessOtherFile name

let deferred_actions = ref []
let defer action =
  deferred_actions := action :: !deferred_actions

let anonymous filename =
  Opt_fuel.add_arg filename;
  defer (action_of_file filename)
let impl filename =
  Opt_fuel.add_arg filename;
  defer (ProcessImplementation filename)
let intf filename =
  Opt_fuel.add_arg filename;
  defer (ProcessInterface filename)

let process_deferred_actions env =
  let final_output_name = !output_name in
  (* Make sure the intermediate products don't clash with the final one
     when we're invoked like: ocamlopt -o foo bar.c baz.ml. *)
  if not !compile_only then output_name := None;
  begin
    match final_output_name with
    | None -> ()
    | Some _output_name ->
        if !compile_only then begin
          if List.length (List.filter (function
              | ProcessCFile _
              | ProcessImplementation _
              | ProcessInterface _ -> true
              | _ -> false) !deferred_actions) > 1 then
            fatal "Options -c -o are incompatible with compiling multiple files"
        end;
  end;
  if !make_archive then begin
    if List.exists (function
        | ProcessOtherFile name -> Filename.check_suffix name ".cmxa"
        | _ -> false) !deferred_actions then
      fatal "Option -a cannot be used with .cmxa input files."
    end
  else if !deferred_actions = [] then
    fatal "No input files";
  let compiling_multiple_impls =
    List.length (List.filter (function
        | ProcessImplementation _ -> true
        | _ -> false) !deferred_actions) > 1
  in
  let keep_symbol_tables = compiling_multiple_impls in
  List.iter (process_action env ~keep_symbol_tables)
    (List.rev !deferred_actions);
  output_name := final_output_name;
  stop_early :=
    !compile_only ||
    !print_types ||
    match !stop_after with
    | None -> false
    | Some p -> Clflags.Compiler_pass.is_compilation_pass p

(* This function is almost the same as [Arg.parse_expand], except
   that [Arg.parse_expand] could not be used because it does not take a
   reference for [arg_spec].
   We use a marker \000 for Arg.parse_and_expand_argv_dynamic
   so we can split out error message from usage options, because
   it always concatenates
   error message with usage options *)
let parse_arguments ?(current=ref 0) argv f program =
    try
      Arg.parse_and_expand_argv_dynamic current argv Clflags.arg_spec f "\000"
    with
    | Arg.Bad err_msg ->
      let usage_msg = create_usage_msg program in
      let err_msg = err_msg
      |> String.split_on_char '\000'
      |> List.hd
      |> String.trim in
      Printf.eprintf "%s\n%s\n" err_msg usage_msg;
      raise (Exit_with_status 2)
    | Arg.Help msg ->
      let err_msg =
        msg
        |> String.split_on_char '\000'
        |> String.concat "" in
      let help_msg =
        Printf.sprintf "Usage: %s <options> <files>\nOptions are:" program in
      Printf.printf "%s\n%s" help_msg err_msg;
      raise (Exit_with_status 0)

let parse_runtime_parameter opt =
  let k, setting =
    try Misc.cut_at opt '='
    with Not_found ->
      fatalf "-set-runtime-default: invalid runtime parameter '%s'. \
              Expected <name>=<value>." opt in
    if k = "standard_library_default" then
      Clflags.standard_library_default := Some setting
    else
      fatalf "-set-runtime-default: unrecognized runtime parameter %s." k
