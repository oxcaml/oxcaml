(* Generates dune.inc, the rules of the FDO tests. After changing this file, run
   the tests and promote dune.inc. *)

(* {2 S-expressions} *)

type sexp =
  | Atom of string
  | List of sexp list

(* A list is on one line if it fits. Else, a list of atoms fills its lines, and
   any other list has its first element on the line of the parenthesis and each
   other element on a line of its own. *)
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

let atom s = Atom s

let atoms = List.map atom

let field name args = List (Atom name :: args)

(* {2 Tests} *)

type compile =
  { flags : string list;
    output : string option;
    source : string;
    dump : bool
  }

(* With [dump], the dumps that [flags] ask for, which the compiler prints on
   stderr, are written to [dump_file <output>]. *)
let compile ?output ?(dump = false) flags source =
  { flags; output; source; dump }

(* In the directory of the rule, as dune requires of its targets. *)
let dump_file cmx = String.map (function '/' -> '.' | c -> c) cmx ^ ".dump"

type step =
  | Annotations of string list  (** A command of [tools/fdo_annotations.exe]. *)
  | Decode of string list  (** A command of [oxcaml-fdo-decode]. *)
  | Link of
      { flags : string list;
        objects : string list;
        exe : string
      }
  | Run of string list
  | Shell of string
  | Compile of compile  (** After the compilations of the test. *)
  | Cat of string
  | To_file of string * step  (** The output of the step, in a file. *)

(** Where a test runs. *)
type platform =
  | Any
  | Linux
  | Linux_amd64
  | Linux_amd64_lld  (** Where [ld.lld] is installed. *)

type test =
  | Unit of
      { name : string;
        libraries : string
      }  (** An executable whose output is compared with [<name>.output]. *)
  | Dumps of
      { name : string;
        compiles : compile list;
        steps : step list;
        platform : platform;
        ci_flags : bool
      }
      (** Compiles sources with dumps, reads their FDO annotations with
          [tools/fdo_annotations.exe], and compares its output with
          [<name>.output]. *)
  | Codegen of
      { sources : string list;
        configs : (string * string list) list
      }
      (** Compiles each source with each named set of flags, with and without
          counters and the metadata, and checks that the code is the same. *)

let enabled_if ~platform =
  let equal var value = List (atoms ["="; var; "\"" ^ value ^ "\""]) in
  let main = equal "%{context_name}" "main" in
  let linux = equal "%{system}" "linux" in
  field "enabled_if"
    [ (match platform with
      | Any -> main
      | Linux -> List [Atom "and"; main; linux]
      | Linux_amd64 ->
        List [Atom "and"; main; linux; equal "%{architecture}" "amd64"]
      | Linux_amd64_lld ->
        List
          [ Atom "and";
            main;
            linux;
            equal "%{architecture}" "amd64";
            Atom "%{bin-available:ld.lld}" ]) ]

let diff ~platform name =
  let output = name ^ ".output" and corrected = name ^ ".output.corrected" in
  field "rule"
    [ field "alias" [Atom "runtest"];
      enabled_if ~platform;
      field "deps" (atoms [output; corrected]);
      field "action" [field "diff" (atoms [output; corrected])] ]

(* CI jobs set flags in OCAMLPARAM, which override the command line, and build
   the compiler with other defaults (poll insertion, AddressSanitizer, Cfg stack
   checks). The tests whose output depends on them clear OCAMLPARAM and turn the
   defaults off, when compiling and when linking (which compiles the startup
   code). The others ([ci_flags]) keep them, so that each CI configuration
   checks them. *)
let fixed_flags ~ci_flags =
  if ci_flags
  then []
  else ["-disable-poll-insertion"; "-fno-asan"; "-no-cfg-stack-checks"]

let without_ocamlparam ~ci_flags action =
  if ci_flags
  then action
  else field "setenv" [Atom "OCAMLPARAM"; Atom "\"\""; action]

let compile_action ~ci_flags { flags; output; source; dump } =
  let run =
    field "run"
      (atoms
         (["%{bin:ocamlopt.opt}"; "-c"]
         @ fixed_flags ~ci_flags @ flags @ ["-color"; "never"]
         @ (match output with None -> [] | Some output -> ["-o"; output])
         @ [source]))
  in
  let run =
    if dump
    then
      let cmx =
        match output with
        | Some output -> output
        | None -> Filename.chop_extension source ^ ".cmx"
      in
      field "with-stderr-to" [Atom (dump_file cmx); run]
    else run
  in
  without_ocamlparam ~ci_flags run

let mkdir = function
  | [] -> []
  | dirs -> [field "run" (atoms ("mkdir" :: "-p" :: dirs))]

let stanzas = function
  | Unit { name; libraries } ->
    [ field "executable"
        [ field "name" [Atom name];
          field "modules" [Atom name];
          field "libraries" [Atom libraries] ];
      field "rule"
        [ enabled_if ~platform:Any;
          field "action"
            [ field "with-stdout-to"
                [ Atom (name ^ ".output.corrected");
                  field "run" [Atom ("./" ^ name ^ ".exe")] ] ] ];
      diff ~platform:Any name ]
  | Codegen { sources; configs } ->
    List.concat_map
      (fun (config, flags) ->
        List.concat_map
          (fun source ->
            let module_ = Filename.chop_extension source in
            let dir counters = "codegen_" ^ config ^ "_" ^ counters in
            let code counters =
              String.concat "." [module_; config; counters; "code"]
            in
            let build counters counter_flags =
              let output ext = dir counters ^ "/" ^ module_ ^ ext in
              [ compile_action ~ci_flags:true
                  (compile ~output:(output ".cmx") (flags @ counter_flags)
                     source);
                field "with-stdout-to"
                  [ Atom (code counters);
                    field "pipe-stdout"
                      [ field "run" (atoms ["objdump"; "-dr"; output ".o"]);
                        field "run" [Atom "%{dep:tools/filter_objdump.sh}"] ] ]
              ]
            in
            [ field "rule"
                [ field "targets" (atoms [code "without"; code "with"]);
                  field "deps" [Atom source];
                  enabled_if ~platform:Linux;
                  field "action"
                    [ field "progn"
                        (mkdir [dir "without"; dir "with"]
                        @ build "without" []
                        @ build "with" ["-fdo-metadata"]) ] ];
              field "rule"
                [ field "alias" [Atom "runtest"];
                  enabled_if ~platform:Linux;
                  field "action"
                    [field "diff" (atoms [code "without"; code "with"])] ] ])
          sources)
      configs
  | Dumps { name; compiles; steps; platform; ci_flags } ->
    let dedup l =
      List.rev
        (List.fold_left
           (fun acc x -> if List.mem x acc then acc else x :: acc)
           [] l)
    in
    let all_compiles =
      compiles
      @ List.filter_map
          (function
            | Compile compile -> Some compile
            | Annotations _ | Decode _ | Link _ | Run _ | Shell _ | Cat _
            | To_file _ ->
              None)
          steps
    in
    let sources = dedup (List.map (fun { source; _ } -> source) all_compiles) in
    let dirs =
      dedup
        (List.filter_map
           (fun { output; _ } ->
             match Option.map Filename.dirname output with
             | None | Some "." -> None
             | Some dir -> Some dir)
           all_compiles)
    in
    let rec step = function
      | Annotations args ->
        field "run" (atoms ("%{exe:tools/fdo_annotations.exe}" :: args))
      | Decode args -> field "run" (atoms ("%{bin:oxcaml-fdo-decode}" :: args))
      | Link { flags; objects; exe } ->
        without_ocamlparam ~ci_flags
          (field "run"
             (atoms
                (["%{bin:ocamlopt.opt}"] @ fixed_flags ~ci_flags @ flags
               @ ["-o"; exe] @ objects)))
      | Run command ->
        (* Through the shell, as the program is not a target of a rule. *)
        field "system" [Atom ("\"./" ^ String.concat " " command ^ "\"")]
      | Shell command -> field "system" [Atom ("\"" ^ command ^ "\"")]
      | Compile c -> compile_action ~ci_flags c
      | Cat file -> field "run" (atoms ["cat"; file])
      | To_file (file, s) -> field "with-stdout-to" [Atom file; step s]
    in
    let steps =
      match List.map step steps with
      | [step] -> step
      | steps -> field "progn" steps
    in
    [ field "rule"
        [ field "targets" [Atom (name ^ ".output.corrected")];
          field "deps" (atoms sources);
          enabled_if ~platform;
          field "action"
            [ field "progn"
                (mkdir dirs
                @ List.map (compile_action ~ci_flags) compiles
                @ [ field "with-stdout-to"
                      [Atom (name ^ ".output.corrected"); steps] ]) ] ];
      diff ~platform name ]

let unit name = Unit { name; libraries = "ocamloptcomp" }

let dumps ?(platform = Any) ?(ci_flags = false) name compiles steps =
  Dumps { name; compiles; steps; platform; ci_flags }

let list file = Annotations ["list"; file]

let dropped file = Annotations ["dropped"; file]

let compare_sets a b = Annotations ["compare-sets"; a; b]

let check a b = Annotations ["check"; a; b]

(* Compiles [source] with the fexpr dump after [pass], whose annotations
   [fdo_annotations.exe] reads. [flags] come first, [dumps] last. *)
let fexpr ?output ?(flags = []) ?(dumps = []) ~pass source =
  compile ?output
    ~dump:(not (List.is_empty dumps))
    (flags
    @ [ "-fdo-counters";
        "-fexpr-print-fdo-counters";
        "-fexpr-print-branch-annotations";
        "-dflambda-heavy-invariants";
        "-dfexpr-annot-after";
        pass ]
    @ dumps)
    source

(* For each of [configs], a suffix and flags, compiles each of [sources] once
   for each of [stages], a name and dump flags, into [<name><suffix>_<stage>].
   Then, for each config and source, runs [checks ~dump source], where [dump
   stage] is the dump of the source at that stage. *)
let pipeline ?ci_flags ?(configs = ["", []]) name ~sources ~stages checks =
  let dir suffix stage = name ^ suffix ^ "_" ^ stage in
  let module_ source = Filename.chop_extension source in
  let for_each f =
    List.concat_map
      (fun (suffix, flags) -> List.concat_map (f suffix flags) sources)
      configs
  in
  dumps ?ci_flags name
    (for_each (fun suffix flags source ->
         List.map
           (fun (stage, dump_flags) ->
             compile
               ~output:(dir suffix stage ^ "/" ^ module_ source ^ ".cmx")
               ~dump:true
               (flags @ ["-fdo-counters"] @ dump_flags)
               source)
           stages))
    (for_each (fun suffix _ source ->
         checks
           ~dump:(fun stage ->
             dump_file (dir suffix stage ^ "/" ^ module_ source ^ ".cmx"))
           source))

(* For each of [sources], compiles it at -O3 with the metadata and the Linear
   dump, links it into an executable and decodes its metadata, which is compared
   with the dump. The metadata of the sources in [print] is printed. *)
let metadata name ~sources ~print =
  let module_ source = Filename.chop_extension source in
  let cmx source = name ^ "/" ^ module_ source ^ ".cmx" in
  let exe source = name ^ "/" ^ module_ source ^ ".exe" in
  let metadata source = name ^ "." ^ module_ source ^ ".metadata" in
  dumps name ~platform:Linux_amd64
    (List.map
       (fun source ->
         compile ~output:(cmx source) ~dump:true
           [ "-O3";
             "-fdo-metadata";
             "-fdo-metadata-names";
             "-fdo-metadata-dropped-counters";
             "-dlinear" ]
           source)
       sources)
    (List.concat_map
       (fun source ->
         [ Link { flags = []; objects = [cmx source]; exe = exe source };
           To_file
             (metadata source, Decode ["-dump-metadata"; "-binary"; exe source]);
           compare_sets (dump_file (cmx source)) (metadata source) ])
       sources
    @ List.map (fun source -> Cat (metadata source)) print)

(* A program that traces its hot part with the LBR emulator (see
   tools/singlestep_profiler.c), compiled at -O3 with the metadata, in a
   directory of its own. *)
module Traced = struct
  type t =
    { dir : string;
      source : string
    }

  let module_ t = Filename.chop_extension t.source

  let path t ext = t.dir ^ "/" ^ module_ t ^ ext

  let exe t = path t ".exe"

  (* The trace, in the format of perf script. *)
  let lbr t = path t ".lbr"

  let cmx t source = t.dir ^ "/" ^ Filename.chop_extension source ^ ".cmx"

  (* Another module of the program, without counters. *)
  let compile_without_metadata t source =
    compile ~output:(cmx t source) ["-O3"] source

  let compile t =
    compile ~output:(cmx t t.source)
      ["-O3"; "-fdo-metadata"; "-fdo-metadata-names"; "-I"; t.dir]
      t.source

  (* Links the program, with the modules compiled without metadata first, and
     runs it, printing its result. *)
  let run ?(without_metadata = []) t =
    [ Link
        { flags = ["-ccopt"; "-no-pie"];
          objects =
            "%{dep:tools/singlestep_profiler.o}"
            :: List.map (cmx t) without_metadata
            @ [cmx t t.source];
          exe = exe t
        };
      Run [exe t; lbr t] ]

  let decode t args =
    Decode (args @ ["-perf-script-output"; lbr t; "-binary"; exe t])

  let profile t = path t ".fdo"

  (* Decodes the trace into a profile and prints it. *)
  let decode_profile t =
    [decode t ["-o"; profile t]; Decode ["-dump"; profile t; "-binary"; exe t]]
end

(* Compiles [source] at -O3 with [profile], printing the -dfdo dump with each
   function's labels renumbered. *)
let with_profile ~profile ~output source =
  let compile =
    compile ~output ~dump:true
      [ "-O3";
        "-fdo-profile";
        profile;
        "-fdo-reorder-blocks";
        "-fdo-reorder-functions";
        "-dfdo" ]
      source
  in
  [Compile compile; Annotations ["renumber-blocks"; dump_file output]]

(* Runs a traced program, prints the profile decoded from its trace, and
   recompiles the program with it. *)
let traced_profile name =
  let traced = { Traced.dir = name; source = name ^ ".ml" } in
  dumps name ~platform:Linux_amd64
    [Traced.compile traced]
    (Traced.run traced
    @ Traced.decode_profile traced
    @ with_profile ~profile:(Traced.profile traced)
        ~output:(name ^ "/with_profile/" ^ name ^ ".cmx")
        traced.source)

let tests =
  [ Unit { name = "fdo_counters"; libraries = "ocamlcommon" };
    Unit { name = "metadata_format"; libraries = "ocamlcommon" };
    Unit { name = "perf_script_parsing"; libraries = "fdo_decode" };
    Unit { name = "fdo_profile_queries"; libraries = "ocamlcommon" };
    unit "cmm_switch_counters";
    unit "selection_counters";
    unit "simplify_terminator_counters";
    unit "ssa_counters";
    unit "cfg_to_linear_counters";
    unit "branch_relaxation_counters";
    unit "merge_blocks_counters";
    dumps "function_ids" ~ci_flags:true
      [ fexpr ~pass:"raw" "function_ids.ml";
        fexpr ~output:"function_ids.edited.cmx" ~pass:"raw"
          "function_ids_edited.ml" ]
      [ Annotations
          [ "compare-entries";
            "function_ids.raw.fl";
            "function_ids.edited.raw.fl" ] ];
    dumps "body_hash" ~ci_flags:true
      [ fexpr ~pass:"raw" "body_hash.ml";
        fexpr ~output:"body_hash.edited.cmx" ~pass:"raw" "body_hash_edited.ml"
      ]
      [ Annotations
          ["compare-entries"; "body_hash.raw.fl"; "body_hash.edited.raw.fl"];
        Annotations
          ["compare-counters"; "body_hash.raw.fl"; "body_hash.edited.raw.fl"] ];
    dumps "instrumentation" ~ci_flags:true
      [fexpr ~pass:"raw" "instrumentation.ml"]
      [list "instrumentation.raw.fl"];
    (* Compilation stops after the middle end, so that only its dropped counters
       are listed. *)
    dumps "simplify"
      [ fexpr ~pass:"simplify"
          ~dumps:["-dfdo-dropped-counters"; "-stop-after"; "middle_end"]
          "simplify.ml" ]
      [list "simplify.simplify.fl"; Cat "simplify.cmx.dump"];
    (* The same source at -O3 with the reaper, in a directory of its own so that
       the module keeps its name: the reaper and To_cmm keep the counters that
       Simplify leaves. Without local value slots, which CI may enable by
       default and which remove the code of [R.step]. *)
    dumps "simplify_reaper"
      [ fexpr ~output:"reaper/simplify.cmx"
          ~flags:["-O3"; "-flambda2-reaper"; "-no-reaper-local-fields"]
          ~pass:"simplify"
          ~dumps:["-dfexpr-annot-after"; "reaper"; "-dcmm"]
          "simplify.ml" ]
      [ compare_sets "reaper/simplify.simplify.fl" "reaper/simplify.reaper.fl";
        compare_sets "reaper/simplify.reaper.fl" "reaper.simplify.cmx.dump" ];
    (* [to_cmm.ml] is also compiled with the inline fast path of [caml_apply],
       whose two calls share the counter. *)
    (let cmm = ["-dcmm"] in
     dumps "to_cmm"
       [ fexpr ~output:"to_cmm.cmx" ~pass:"simplify" ~dumps:cmm "to_cmm.ml";
         fexpr ~output:"to_cmm_fast_path/to_cmm.cmx"
           ~flags:["-caml-apply-inline-fast-path"]
           ~pass:"simplify" ~dumps:cmm "to_cmm.ml" ]
       [ compare_sets "to_cmm.simplify.fl" "to_cmm.cmx.dump";
         list "to_cmm.cmx.dump";
         compare_sets "to_cmm_fast_path/to_cmm.simplify.fl"
           "to_cmm_fast_path.to_cmm.cmx.dump";
         list "to_cmm_fast_path.to_cmm.cmx.dump" ]);
    dumps "to_cmm_reaper"
      [ fexpr
          ~flags:["-O3"; "-flambda2-reaper"]
          ~pass:"reaper"
          ~dumps:["-dcmm"; "-dfdo-dropped-counters"]
          "to_cmm_reaper.ml" ]
      [ compare_sets "to_cmm_reaper.reaper.fl" "to_cmm_reaper.cmx.dump";
        list "to_cmm_reaper.cmx.dump";
        dropped "to_cmm_reaper.cmx.dump" ];
    (* Only x86-64 Linux has optimized probes: elsewhere a probe is a
       conditional call of its handler, with counters of its own. *)
    dumps "to_cmm_probe" ~platform:Linux_amd64
      [ compile ~dump:true
          ["-fdo-counters"; "-dcmm"; "-dfdo-dropped-counters"]
          "to_cmm_probe.ml" ]
      [list "to_cmm_probe.cmx.dump"; dropped "to_cmm_probe.cmx.dump"];
    (* End to end through the backend and the emission of the metadata, at the
       default level and at -O3, with the SSA pipeline and with the merging of
       identical blocks, and with the flags of CI. -use-ssa also checks, by
       -ssa-validate, that the Cfg converted from SSA has the counters of the
       one selected from Cmm, on the same edges and calls. *)
    pipeline "backend" ~ci_flags:true
      ~configs:
        [ "", ["-fdo-metadata"];
          "_o3", ["-O3"; "-fdo-metadata"];
          "_o3_ssa", ["-O3"; "-use-ssa"; "-fdo-metadata"];
          "_o3_merge_blocks", ["-O3"; "-cfg-merge-blocks"; "-fdo-metadata"] ]
      ~sources:
        ["linear.ml"; "cfg.ml"; "to_cmm.ml"; "to_cmm_reaper.ml"; "simplify.ml"]
      ~stages:
        ["cmm", ["-dcmm"]; "linear", ["-dlinear"; "-dfdo-dropped-counters"]]
      (fun ~dump _ -> [check (dump "cmm") (dump "linear")]);
    (* The decoded metadata has every counter that reaches Linear, except those
       dropped by peephole optimization. That of [actions.ml], which has every
       action, is printed. *)
    metadata "metadata"
      ~sources:["actions.ml"; "linear.ml"; "cfg.ml"; "to_cmm.ml"; "simplify.ml"]
      ~print:["actions.ml"];
    (* The decisions of the decoder for each sample of a trace. *)
    (let traced = { Traced.dir = "decode_trace"; source = "decode_trace.ml" } in
     let fold = "decode_trace_fold.ml" in
     dumps "decode_trace" ~platform:Linux_amd64
       [Traced.compile_without_metadata traced fold; Traced.compile traced]
       (Traced.run traced ~without_metadata:[fold]
       @ [Traced.decode traced ["-dump-trace"]]));
    (* The profiles of traced programs. *)
    traced_profile "specialize";
    (* The order of the functions of an executable linked by lld, by the call
       graph profile of its compilation with a profile (see
       backend/fdo_call_graph.ml), with lld's default algorithm (cdsort), by
       address. *)
    (let traced = { Traced.dir = "function_order"; source = "specialize.ml" } in
     let cmx = "function_order/with_profile/specialize.cmx" in
     let exe = "function_order/specialize_lld.exe" in
     dumps "function_order" ~platform:Linux_amd64_lld
       [Traced.compile traced]
       (Traced.run traced
       @ [ Traced.decode traced ["-o"; Traced.profile traced];
           Compile
             (compile ~output:cmx
                [ "-O3";
                  "-fdo-profile";
                  Traced.profile traced;
                  "-fdo-reorder-blocks";
                  "-fdo-reorder-functions" ]
                "specialize.ml");
           Link
             { flags = ["-ccopt"; "-no-pie"; "-ccopt"; "-fuse-ld=lld"];
               objects = ["%{dep:tools/singlestep_profiler.o}"; cmx];
               exe
             };
           Shell
             ("nm -n --defined-only " ^ exe
            ^ " | grep ' [tT] camlSpecialize' | cut -d' ' -f3") ]));
    traced_profile "jump_table";
    (* A profile written by hand, from the body hashes of the -dfdo dump. *)
    dumps "hot_cold" ~platform:Linux_amd64 []
      (Annotations ["profile"; "%{dep:hot_cold_profile.txt}"; "hot_cold.fdo"]
      :: with_profile ~profile:"hot_cold.fdo" ~output:"hot_cold.cmx"
           "hot_cold.ml");
    Codegen
      { sources =
          [ "body_hash.ml";
            "cfg.ml";
            "function_ids.ml";
            "instrumentation.ml";
            "linear.ml";
            "simplify.ml";
            "to_cmm.ml";
            "to_cmm_probe.ml";
            "to_cmm_reaper.ml" ];
        configs =
          [ "default", [];
            "o3", ["-O3"];
            "ssa", ["-use-ssa"];
            "o3_ssa", ["-O3"; "-use-ssa"];
            "o3_merge_blocks", ["-O3"; "-cfg-merge-blocks"] ]
      } ]

let () =
  (* Format breaks lines that reach the margin. *)
  Format.set_margin 81;
  Format.printf "@[<v>%a@]@."
    (Format.pp_print_list
       ~pp_sep:(fun ppf () -> Format.fprintf ppf "@,@,")
       print)
    (List.concat_map stanzas tests)
