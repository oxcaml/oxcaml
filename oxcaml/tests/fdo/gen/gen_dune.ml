(* Generates dune.inc, the rules of the FDO tests. After changing this file, run
   the tests and promote dune.inc. *)

(* {2 S-expressions} *)

type sexp =
  | Atom of string
  | List of sexp list

let rec print ppf = function
  | Atom s -> Format.pp_print_string ppf s
  | List l ->
    let all_atoms =
      List.for_all (function Atom _ -> true | List _ -> false) l
    in
    Format.fprintf ppf
      (if all_atoms then "@[<hov 1>(%a)@]" else "@[<hv 1>(%a)@]")
      (Format.pp_print_list ~pp_sep:Format.pp_print_space print)
      l

let atoms = List.map (fun s -> Atom s)

let field name args = List (Atom name :: args)

(* {2 Actions} *)

let run args = field "run" (atoms args)

let progn = function [action] -> action | actions -> field "progn" actions

let without_ocamlparam actions =
  field "setenv" [Atom "OCAMLPARAM"; Atom "\"\""; progn actions]

(* The file for the dumps of a compile to [output]. It is in the directory of
   the rule, as dune requires of its targets. *)
let dump_file output =
  String.map (function '/' -> '.' | c -> c) output ^ ".dump"

(* [stderr] is the file for the dumps that [flags] ask for, which the compiler
   prints on stderr. *)
let compile ?output ?(flags = []) ?stderr source =
  let mkdir, output =
    match output with
    | None -> [], []
    | Some output ->
      let mkdir =
        match Filename.dirname output with
        | "." -> []
        | dir -> [run ["mkdir"; "-p"; dir]]
      in
      mkdir, ["-o"; output]
  in
  let compile =
    run
      (["%{bin:ocamlopt.opt}"; "-c"]
      @ flags @ ["-color"; "never"] @ output
      @ ["%{dep:" ^ source ^ "}"])
  in
  mkdir
  @ [ (match stderr with
      | None -> compile
      | Some file -> field "with-stderr-to" [Atom file; compile]) ]

type fexpr =
  { compile : sexp list;
    dump : string  (** The file that [compile] writes the fexpr to. *)
  }

(* Compile with counters and the fexpr dump after [pass]. *)
let fexpr ?output ?(flags = []) ?stderr ~pass source =
  let prefix = Filename.chop_extension (Option.value output ~default:source) in
  { compile =
      compile ?output ?stderr
        ~flags:
          (flags
          @ [ "-fdo-counters";
              "-fexpr-print-fdo-counters";
              "-fexpr-print-branch-annotations";
              "-dflambda-heavy-invariants";
              "-dfexpr-annot-after";
              pass ])
        source;
    dump = String.concat "." [prefix; pass; "fl"]
  }

let annotations args = run ("%{exe:tools/fdo_annotations.exe}" :: args)

(* Compile and list the annotations after [pass]. *)
let list_annotations ?output ?flags ~pass source =
  let { compile; dump } = fexpr ?output ?flags ~pass source in
  compile @ [annotations ["list"; dump]]

(* Compile to the directory [dir], dumping the fexpr after [pass] and the Cmm,
   and print the counters in only one of the dumps. Then list the counters of
   the Cmm, if [list]. *)
let compare_with_cmm ?(flags = []) ?(list = true) ~dir ~pass source =
  let output = dir ^ "/" ^ Filename.chop_extension source ^ ".cmx" in
  let cmm = dump_file output in
  let { compile; dump } =
    fexpr ~output ~flags:(flags @ ["-dcmm"]) ~stderr:cmm ~pass source
  in
  compile
  @ [annotations ["compare-sets"; dump; cmm]]
  @ if list then [annotations ["list"; cmm]] else []

(* {2 Tests} *)

let main_context = List (atoms ["="; "%{context_name}"; "\"main\""])

(* Run [actions] and compare what they print with [name ^ ".output"]. *)
let expect name actions =
  let output = name ^ ".output" and corrected = name ^ ".output.corrected" in
  [ field "rule"
      [ field "enabled_if" [main_context];
        field "action" [field "with-stdout-to" [Atom corrected; progn actions]]
      ];
    field "rule"
      [ field "alias" [Atom "runtest"];
        field "enabled_if" [main_context];
        field "deps" (atoms [output; corrected]);
        field "action" [field "diff" (atoms [output; corrected])] ] ]

(* Run each program [name ^ ".ml"]; its output is compared as in [expect]. The
   programs can use the module [Test_ir]. *)
let units names =
  field "executables"
    [ field "names" (atoms names);
      field "modules" (atoms ("test_ir" :: names));
      field "libraries" [Atom "ocamloptcomp"] ]
  :: List.concat_map
       (fun name -> expect name [run ["./" ^ name ^ ".exe"]])
       names

type named_flags =
  { name : string;
    flags : string list
  }

(* Check that counters do not change the code: compile each source with each
   named set of flags, with and without counters, and compare the
   disassembly. *)
let codegen ~sources ~(configs : named_flags list) =
  (* The test needs objdump. *)
  let enabled_if =
    field "enabled_if"
      [ List
          [ Atom "and";
            main_context;
            List (atoms ["="; "%{system}"; "\"linux\""]) ] ]
  in
  let codegen { name; flags } source =
    let module_ = Filename.chop_extension source in
    let code counters = String.concat "." [module_; name; counters; "code"] in
    let build counters counter_flags =
      let prefix = Printf.sprintf "codegen_%s_%s/%s" name counters module_ in
      compile ~output:(prefix ^ ".cmx") ~flags:(flags @ counter_flags) source
      @ [ field "with-stdout-to"
            [ Atom (code counters);
              field "pipe-stdout"
                [ run ["objdump"; "-dr"; prefix ^ ".o"];
                  (* The header names the file. *)
                  run ["sed"; "\"/file format/d\""] ] ] ]
    in
    [ field "rule"
        [ enabled_if;
          field "action"
            [progn (build "without" [] @ build "with" ["-fdo-counters"])] ];
      field "rule"
        [ field "alias" [Atom "runtest"];
          enabled_if;
          field "action" [field "diff" (atoms [code "without"; code "with"])] ]
    ]
  in
  List.concat_map
    (fun config -> List.concat_map (codegen config) sources)
    configs

(* For each config and source, compile with counters twice, dumping Cmm and then
   [ir_dump], and print the counters in only one of the dumps. Then list the
   counters of the first [ir_dump], so that the test cannot pass without
   counters. *)
let backend ~sources ~(configs : named_flags list) ~ir_dump =
  let output { name; _ } source stage =
    Printf.sprintf "backend_%s_%s/%s.cmx" name stage
      (Filename.chop_extension source)
  in
  let dump config source stage = dump_file (output config source stage) in
  let compile config source stage dump_flag =
    compile
      ~output:(output config source stage)
      ~flags:(config.flags @ ["-fdo-counters"; dump_flag])
      ~stderr:(dump config source stage) source
  in
  let compare config source =
    compile config source "cmm" "-dcmm"
    @ compile config source "ir" ir_dump
    @ [ annotations
          ["compare-sets"; dump config source "cmm"; dump config source "ir"] ]
  in
  (* [-dcfg] prints the CFG after each pass that runs, so optional passes set in
     CI's OCAMLPARAM (like [vectorize]) duplicate the listing. Command-line
     flags cannot override settings after [_] in OCAMLPARAM. *)
  expect "backend"
    [ without_ocamlparam
        (List.concat_map
           (fun config -> List.concat_map (compare config) sources)
           configs
        @ [annotations ["list"; dump (List.hd configs) (List.hd sources) "ir"]]
        ) ]

let tests =
  [ units
      [ "fdo_counters";
        "cmm_switch_counters";
        "selection_counters";
        "simplify_terminator_counters";
        "ssa_counters" ];
    expect "function_ids"
      (let original = fexpr ~pass:"raw" "function_ids.ml" in
       let edited =
         fexpr ~output:"function_ids.edited.cmx" ~pass:"raw"
           "function_ids_edited.ml"
       in
       original.compile @ edited.compile
       @ [annotations ["compare-entries"; original.dump; edited.dump]]);
    expect "body_hash"
      (let original = fexpr ~pass:"raw" "body_hash.ml" in
       let edited =
         fexpr ~output:"body_hash.edited.cmx" ~pass:"raw" "body_hash_edited.ml"
       in
       original.compile @ edited.compile
       @ [ annotations ["compare-entries"; original.dump; edited.dump];
           annotations ["compare-counters"; original.dump; edited.dump] ]);
    expect "instrumentation" (list_annotations ~pass:"raw" "instrumentation.ml");
    expect "simplify" (list_annotations ~pass:"simplify" "simplify.ml");
    (* Compile in a subdirectory so the module keeps its name.
       [-no-reaper-local-fields] keeps [R.step] even if CI enables reaper local
       fields by default. *)
    expect "simplify_o3_reaper"
      (list_annotations ~output:"o3_reaper/simplify.cmx"
         ~flags:["-O3"; "-flambda2-reaper"; "-no-reaper-local-fields"]
         ~pass:"reaper" "simplify.ml");
    (* The Cmm has the counters of the Flambda it is translated from. Also with
       the inline fast path of [caml_apply], whose two calls share the counter,
       and at -O3 with the reaper. *)
    expect "to_cmm"
      (compare_with_cmm ~dir:"to_cmm" ~pass:"simplify" "constructs.ml"
      @ compare_with_cmm ~dir:"to_cmm_fast_path"
          ~flags:["-caml-apply-inline-fast-path"]
          ~pass:"simplify" "constructs.ml"
      @ compare_with_cmm ~dir:"to_cmm_o3_reaper"
          ~flags:["-O3"; "-flambda2-reaper"; "-no-reaper-local-fields"]
          ~pass:"reaper" ~list:false "simplify.ml");
    (* The backend has the counters of the Cmm. *)
    backend
      ~sources:["constructs.ml"; "simplify.ml"]
      ~configs:
        [ { name = "default"; flags = [] };
          { name = "o3"; flags = ["-O3"] };
          { name = "o3_merge_blocks"; flags = ["-O3"; "-cfg-merge-blocks"] };
          (* [-ssa-validate] checks that the Cfg converted from SSA has the
             counters of the one selected from Cmm. *)
          { name = "ssa"; flags = ["-use-ssa"; "-ssa-validate"] };
          { name = "o3_ssa"; flags = ["-O3"; "-use-ssa"; "-ssa-validate"] } ]
      ~ir_dump:"-dcfg";
    codegen
      ~sources:
        [ "body_hash.ml";
          "constructs.ml";
          "function_ids.ml";
          "instrumentation.ml";
          "simplify.ml" ]
      ~configs:
        [ { name = "default"; flags = [] };
          { name = "o3"; flags = ["-O3"] };
          { name = "ssa"; flags = ["-use-ssa"] };
          { name = "o3_ssa"; flags = ["-O3"; "-use-ssa"] };
          { name = "o3_merge_blocks"; flags = ["-O3"; "-cfg-merge-blocks"] } ]
  ]

let () =
  (* Allow 80-column lines (Format breaks lines that reach the margin). *)
  Format.set_margin 81;
  Format.printf "@[<v>%a@]@."
    (Format.pp_print_list
       ~pp_sep:(fun ppf () -> Format.fprintf ppf "@,@,")
       print)
    (List.concat tests)
