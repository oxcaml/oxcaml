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

(* Traced test output depends on the generated code, so we disable features
   whose defaults vary across CI builds (poll insertion, ASan, Cfg stack
   checks). Pass these when compiling and linking (linking compiles startup
   code). *)
let fixed_flags =
  ["-disable-poll-insertion"; "-fno-asan"; "-no-cfg-stack-checks"]

(* Link with [fixed_flags] too, as linking compiles startup code. *)
let link ~exe flags objects =
  run (("%{bin:ocamlopt.opt}" :: fixed_flags) @ flags @ ["-o"; exe] @ objects)

(* Test program traced with the LBR emulator (tools/singlestep_profiler.c). *)
module Traced = struct
  type t =
    { dir : string;
      source : string
    }

  let path t ext = t.dir ^ "/" ^ Filename.chop_extension t.source ^ ext

  let exe t = path t ".exe"

  (* Trace file in [perf script] format. *)
  let lbr t = path t ".lbr"

  let cmx t source = t.dir ^ "/" ^ Filename.chop_extension source ^ ".cmx"

  let compile_without_metadata t source =
    compile ~output:(cmx t source) ~flags:(fixed_flags @ ["-O3"]) source

  let compile_with_metadata t =
    compile ~output:(cmx t t.source)
      ~flags:
        (fixed_flags
        @ ["-O3"; "-fdo-metadata"; "-fdo-metadata-names"; "-I"; t.dir])
      t.source

  (* Link the program, with the modules compiled without metadata first, and run
     it, printing its result. *)
  let trace ?(without_metadata = []) t =
    let objects =
      ("%{dep:tools/singlestep_profiler.o}" :: List.map (cmx t) without_metadata)
      @ [cmx t t.source]
    in
    [ link ~exe:(exe t) ["-ccopt"; "-no-pie"] objects;
      (* [run] would make the program a dependency, and no rule builds it. *)
      field "system" [Atom (Printf.sprintf "%S" ("./" ^ exe t ^ " " ^ lbr t))]
    ]

  let decode t args =
    run
      (("%{bin:oxcaml-fdo-decode}" :: args)
      @ ["-perf-script-output"; lbr t; "-binary"; exe t])

  (* Kept in the rule's directory so other rules can depend on it. *)
  let profile t = t.dir ^ ".fdo"

  let decode_profile t =
    [ decode t ["-o"; profile t];
      run ["%{bin:oxcaml-fdo-decode}"; "-dump"; profile t; "-binary"; exe t] ]

  (* Compile with the profile, [flags] and -dfdo, and print the lines of the
     dump that contain one of [lines], or all of it if [lines] is empty. *)
  let compile_with_profile t ~stage ~lines flags =
    let output =
      t.dir ^ "/" ^ stage ^ "/" ^ Filename.chop_extension t.source ^ ".cmx"
    in
    let dump = dump_file output in
    compile ~output
      ~flags:
        (fixed_flags @ ["-O3"; "-fdo-profile"; profile t] @ flags @ ["-dfdo"])
      ~stderr:dump t.source
    @ [ (match lines with
        | [] -> run ["cat"; dump]
        | lines ->
          run
            ("grep"
             :: List.concat_map (fun l -> ["-e"; Printf.sprintf "%S" l]) lines
            @ [dump])) ]
end

(* {2 Tests} *)

let main_context = List (atoms ["="; "%{context_name}"; "\"main\""])

(* [-fdo-metadata] and [-fdo-reorder-functions] are only supported on amd64 ELF
   targets. *)
let amd64_linux =
  [ List (atoms ["="; "%{system}"; "\"linux\""]);
    List (atoms ["="; "%{architecture}"; "\"amd64\""]) ]

let enabled_if requires =
  field "enabled_if"
    [ (match requires with
      | [] -> main_context
      | requires -> List (Atom "and" :: main_context :: requires)) ]

(* For each [name, actions] of [outputs], run [actions] and compare what they
   print with [name ^ ".output"]. The actions run in order in one rule, so that
   they can share files. [targets] are the files that the rule also writes for
   other rules. The tests only run where the conditions [requires] hold. *)
let expect_all ?(requires = []) ?(targets = []) outputs =
  let corrected name = name ^ ".output.corrected" in
  field "rule"
    ((match targets with
       | [] -> []
       | targets -> [field "targets" (atoms targets)])
    @ [ enabled_if requires;
        field "action"
          [ progn
              (List.map
                 (fun (name, actions) ->
                   field "with-stdout-to" [Atom (corrected name); progn actions])
                 outputs) ] ])
  :: List.map
       (fun (name, _) ->
         let output = name ^ ".output" in
         field "rule"
           [ field "alias" [Atom "runtest"];
             enabled_if requires;
             field "deps" (atoms [output; corrected name]);
             field "action" [field "diff" (atoms [output; corrected name])] ])
       outputs

let expect ?requires name actions = expect_all ?requires [name, actions]

(* Run each program [name ^ ".ml"]; its output is compared as in [expect]. The
   programs can use the module [Test_ir]. *)
let units names =
  field "executables"
    [ field "names" (atoms names);
      field "modules" (atoms ("test_ir" :: names));
      field "libraries" (atoms ["ocamloptcomp"; "fdo_decode"]) ]
  :: List.concat_map
       (fun name -> expect name [run ["./" ^ name ^ ".exe"]])
       names

type named_flags =
  { name : string;
    flags : string list
  }

(* Check that the metadata does not change the code: compile each source with
   each named set of flags, with and without the metadata, and compare the
   disassembly. *)
let codegen ~sources ~(configs : named_flags list) =
  let enabled_if = enabled_if amd64_linux in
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
            [progn (build "without" [] @ build "with" ["-fdo-metadata"])] ];
      field "rule"
        [ field "alias" [Atom "runtest"];
          enabled_if;
          field "action" [field "diff" (atoms [code "without"; code "with"])] ]
    ]
  in
  List.concat_map
    (fun config -> List.concat_map (codegen config) sources)
    configs

(* For each config and source, compile with the metadata twice, dumping Cmm and
   then [ir_dump], and print the counters in only one of the dumps. Then list
   the counters of the first [ir_dump], so that the test cannot pass without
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
      ~flags:(config.flags @ ["-fdo-metadata"; dump_flag])
      ~stderr:(dump config source stage) source
  in
  let compare config source =
    compile config source "cmm" "-dcmm"
    @ compile config source "ir" ir_dump
    @ [ annotations
          ["compare-sets"; dump config source "cmm"; dump config source "ir"] ]
  in
  expect ~requires:amd64_linux "backend"
    (List.concat_map
       (fun config -> List.concat_map (compare config) sources)
       configs
    @ [annotations ["list"; dump (List.hd configs) (List.hd sources) "ir"]])

(* Compare each source's Linear counters against its decoded ELF metadata, then
   print the decoded metadata for [print]. *)
let metadata ~sources ~print =
  let decoded source =
    "metadata." ^ Filename.chop_extension source ^ ".metadata"
  in
  let compare source =
    let path ext = "metadata/" ^ Filename.chop_extension source ^ ext in
    let linear = dump_file (path ".cmx") in
    compile ~output:(path ".cmx")
      ~flags:["-O3"; "-fdo-metadata"; "-fdo-metadata-names"; "-dlinear"]
      ~stderr:linear source
    @ [ run ["%{bin:ocamlopt.opt}"; "-o"; path ".exe"; path ".cmx"];
        field "with-stdout-to"
          [ Atom (decoded source);
            run
              [ "%{bin:oxcaml-fdo-decode}";
                "-dump-metadata";
                "-binary";
                path ".exe" ] ];
        annotations ["compare-sets"; linear; decoded source] ]
  in
  expect ~requires:amd64_linux "metadata"
    (List.concat_map compare sources
    @ List.map (fun source -> run ["cat"; decoded source]) print)

(* The stages of the traced program [name ^ ".ml"]. The output of a stage is
   compared with [<name>.<stage>.output].

   - [profile]: the profile decoded from the trace.

   - [counts]: the derived block and edge counts.

   - [layout]: the block layout of each function.

   - [call_graph]: the edges of the call graph profile.

   [counts] and [layout] print the blocks of the Cfg, which the flags that some
   CI builds set in OCAMLPARAM change. Command-line flags cannot override them,
   so the stages run without OCAMLPARAM. *)
let traced name =
  let traced = { Traced.dir = name; source = name ^ ".ml" } in
  let stage stage actions = name ^ "." ^ stage, [without_ocamlparam actions] in
  expect_all ~requires:amd64_linux
    ~targets:[Traced.profile traced]
    [ stage "profile"
        (Traced.compile_with_metadata traced
        @ Traced.trace traced
        @ Traced.decode_profile traced);
      stage "counts"
        (Traced.compile_with_profile traced ~stage:"counts" ~lines:[] []);
      stage "layout"
        (Traced.compile_with_profile traced ~stage:"layout"
           ~lines:["FDO block frequencies"; "layout:"]
           ["-fdo-reorder-blocks"]);
      stage "call_graph"
        (Traced.compile_with_profile traced ~stage:"call_graph"
           ~lines:["FDO block frequencies"; "call from"]
           ["-fdo-reorder-functions"]) ]

let tests =
  [ units
      [ "fdo_counters";
        "cmm_switch_counters";
        "selection_counters";
        "simplify_terminator_counters";
        "ssa_counters";
        "cfg_to_linear_counters";
        "metadata_format";
        "perf_script_parsing";
        "fdo_profile_queries" ];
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
      ~ir_dump:"-dlinear";
    (* The decoded metadata has every Linear counter, except for instructions
       deleted by peephole optimisation. [actions.ml] covers every action. *)
    metadata
      ~sources:["actions.ml"; "constructs.ml"; "simplify.ml"]
      ~print:["actions.ml"];
    (* The decisions of the decoder for each sample of a trace. *)
    expect ~requires:amd64_linux "decode_trace"
      (let traced =
         { Traced.dir = "decode_trace"; source = "decode_trace.ml" }
       in
       let fold = "decode_trace_fold.ml" in
       Traced.compile_without_metadata traced fold
       @ Traced.compile_with_metadata traced
       @ Traced.trace traced ~without_metadata:[fold]
       @ [Traced.decode traced ["-dump-trace"]]);
    traced "specialize";
    (* Link [specialize] with lld and the call graph profile, then print the
       resulting function order. lld sorts with its default cdsort algorithm.
       Like [specialize], whose profile this reads, it runs without
       OCAMLPARAM. *)
    (* CR yusumez for yusumez: Think about whether this needs to run without
       OCAMLPARAM. Running it with the OCAMLPARAM of CI on the profile of
       [specialize], which is compiled without OCAMLPARAM, is not tested. *)
    expect
      ~requires:(amd64_linux @ [Atom "%{bin-available:ld.lld}"])
      "function_order"
      (let cmx = "function_order/specialize.cmx"
       and exe = "function_order/specialize.exe" in
       [ without_ocamlparam
           (compile ~output:cmx
              ~flags:
                (fixed_flags
                @ [ "-O3";
                    "-fdo-profile";
                    "%{dep:specialize.fdo}";
                    "-fdo-reorder-blocks";
                    "-fdo-reorder-functions" ])
              "specialize.ml"
           @ [ link ~exe
                 ["-ccopt"; "-no-pie"; "-ccopt"; "-fuse-ld=lld"]
                 ["%{dep:tools/singlestep_profiler.o}"; cmx];
               field "pipe-stdout"
                 [ run ["nm"; "-n"; "--defined-only"; exe];
                   run ["grep"; "\" [tT] camlSpecialize\""];
                   run ["cut"; "\"-d \""; "-f3"] ] ]) ]);
    traced "jump_table";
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
