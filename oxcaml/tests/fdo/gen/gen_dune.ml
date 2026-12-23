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

(* {2 Tests} *)

type compile =
  { flags : string list;
    output : string option;
    source : string
  }

type step =
  | Compile of compile
  | Annotations of string list  (** A command of [tools/fdo_annotations.exe]. *)

type test =
  | Unit of
      { name : string;
        libraries : string
      }  (** An executable whose output is compared with [<name>.output]. *)
  | Steps of
      { name : string;
        steps : step list
      }  (** Steps whose output is compared with [<name>.output]. *)

let enabled_if =
  field "enabled_if" [List (atoms ["="; "%{context_name}"; "\"main\""])]

let diff name =
  let output = name ^ ".output" and corrected = name ^ ".output.corrected" in
  field "rule"
    [ field "alias" [Atom "runtest"];
      enabled_if;
      field "deps" (atoms [output; corrected]);
      field "action" [field "diff" (atoms [output; corrected])] ]

let step = function
  | Compile { flags; output; source } ->
    field "run"
      (atoms
         (["%{bin:ocamlopt.opt}"; "-c"]
         @ flags @ ["-color"; "never"]
         @ (match output with None -> [] | Some output -> ["-o"; output])
         @ [source]))
  | Annotations args ->
    field "run" (atoms ("%{exe:tools/fdo_annotations.exe}" :: args))

let stanzas = function
  | Unit { name; libraries } ->
    [ field "executable"
        [ field "name" [Atom name];
          field "modules" [Atom name];
          field "libraries" [Atom libraries] ];
      field "rule"
        [ enabled_if;
          field "action"
            [ field "with-stdout-to"
                [ Atom (name ^ ".output.corrected");
                  field "run" [Atom ("./" ^ name ^ ".exe")] ] ] ];
      diff name ]
  | Steps { name; steps } ->
    let compiles =
      List.filter_map
        (function Compile compile -> Some compile | Annotations _ -> None)
        steps
    in
    let sources =
      List.sort_uniq String.compare
        (List.map (fun { source; _ } -> source) compiles)
    in
    let mkdir =
      match
        List.filter_map
          (fun { output; _ } ->
            match Option.map Filename.dirname output with
            | None | Some "." -> None
            | Some dir -> Some dir)
          compiles
        |> List.sort_uniq String.compare
      with
      | [] -> []
      | dirs -> [field "run" (atoms ("mkdir" :: "-p" :: dirs))]
    in
    [ field "rule"
        [ field "targets" [Atom (name ^ ".output.corrected")];
          field "deps" (atoms sources);
          enabled_if;
          field "action"
            [ field "with-stdout-to"
                [ Atom (name ^ ".output.corrected");
                  field "progn" (mkdir @ List.map step steps) ] ] ];
      diff name ]

let fexpr ?output ?(flags = []) ~pass source =
  Compile
    { flags =
        flags
        @ [ "-fdo-counters";
            "-fexpr-print-fdo-counters";
            "-fexpr-print-branch-annotations";
            "-dflambda-heavy-invariants";
            "-dfexpr-annot-after";
            pass ];
      output;
      source
    }

let list dump = Annotations ["list"; dump]

let tests =
  [ Unit { name = "fdo_counters"; libraries = "ocamlcommon" };
    Steps
      { name = "function_ids";
        steps =
          [ fexpr ~pass:"raw" "function_ids.ml";
            fexpr ~output:"function_ids.edited.cmx" ~pass:"raw"
              "function_ids_edited.ml";
            Annotations
              [ "compare-entries";
                "function_ids.raw.fl";
                "function_ids.edited.raw.fl" ] ]
      };
    Steps
      { name = "body_hash";
        steps =
          [ fexpr ~pass:"raw" "body_hash.ml";
            fexpr ~output:"body_hash.edited.cmx" ~pass:"raw"
              "body_hash_edited.ml";
            Annotations
              ["compare-entries"; "body_hash.raw.fl"; "body_hash.edited.raw.fl"];
            Annotations
              ["compare-counters"; "body_hash.raw.fl"; "body_hash.edited.raw.fl"]
          ]
      };
    Steps
      { name = "instrumentation";
        steps =
          [fexpr ~pass:"raw" "instrumentation.ml"; list "instrumentation.raw.fl"]
      };
    Steps
      { name = "simplify";
        steps =
          [fexpr ~pass:"simplify" "simplify.ml"; list "simplify.simplify.fl"]
      };
    (* Compile in a subdirectory so the module keeps its name.
       [-no-reaper-local-fields] keeps [R.step] even if CI enables reaper local
       fields by default. *)
    Steps
      { name = "simplify_o3_reaper";
        steps =
          [ fexpr ~output:"o3_reaper/simplify.cmx"
              ~flags:["-O3"; "-flambda2-reaper"; "-no-reaper-local-fields"]
              ~pass:"reaper" "simplify.ml";
            list "o3_reaper/simplify.reaper.fl" ]
      } ]

let () =
  (* Allow 80-column lines (Format breaks lines that reach the margin). *)
  Format.set_margin 81;
  Format.printf "@[<v>%a@]@."
    (Format.pp_print_list
       ~pp_sep:(fun ppf () -> Format.fprintf ppf "@,@,")
       print)
    (List.concat_map stanzas tests)
