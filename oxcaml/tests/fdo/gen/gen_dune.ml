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

let compile ?output ?(flags = []) source =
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
  mkdir
  @ [ run
        (["%{bin:ocamlopt.opt}"; "-c"]
        @ flags @ ["-color"; "never"] @ output
        @ ["%{dep:" ^ source ^ "}"]) ]

type fexpr =
  { compile : sexp list;
    dump : string  (** The file that [compile] writes the fexpr to. *)
  }

(* Compile with counters and the fexpr dump after [pass]. *)
let fexpr ?output ?(flags = []) ~pass source =
  let prefix = Filename.chop_extension (Option.value output ~default:source) in
  { compile =
      compile ?output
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

(* Run the program [name ^ ".ml"]; its output is compared as in [expect]. *)
let unit name =
  field "executable"
    [ field "name" [Atom name];
      field "modules" [Atom name];
      field "libraries" [Atom "ocamlcommon"] ]
  :: expect name [run ["./" ^ name ^ ".exe"]]

type codegen_config =
  { name : string;
    flags : string list
  }

(* Check that counters do not change the code: compile each source with each
   named set of flags, with and without counters, and compare the
   disassembly. *)
let codegen ~sources ~(configs : codegen_config list) =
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

let tests =
  [ unit "fdo_counters";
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
    codegen
      ~sources:
        ["body_hash.ml"; "function_ids.ml"; "instrumentation.ml"; "simplify.ml"]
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
