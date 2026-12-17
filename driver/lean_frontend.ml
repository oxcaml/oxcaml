(******************************************************************************
 *                                  OxCaml                                    *
 *                                Jane Street                                 *
 * -------------------------------------------------------------------------- *
 *                               MIT License                                  *
 *                                                                            *
 * Copyright (c) 2026 Jane Street Group LLC                                   *
 * opensource-contacts@janestreet.com                                         *
 *                                                                            *
 * Permission is hereby granted, free of charge, to any person obtaining a    *
 * copy of this software and associated documentation files (the "Software"), *
 * to deal in the Software without restriction, including without limitation  *
 * the rights to use, copy, modify, merge, publish, distribute, sublicense,   *
 * and/or sell copies of the Software, and to permit persons to whom the      *
 * Software is furnished to do so, subject to the following conditions:       *
 *                                                                            *
 * The above copyright notice and this permission notice shall be included    *
 * in all copies or substantial portions of the Software.                     *
 *                                                                            *
 * THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR *
 * IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,   *
 * FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL    *
 * THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER *
 * LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING    *
 * FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER        *
 * DEALINGS IN THE SOFTWARE.                                                  *
 ******************************************************************************)

let fatal fmt =
  Printf.ksprintf
    (fun msg ->
      prerr_endline msg;
      raise (Compenv.Exit_with_status 2))
    fmt

let run command = if Ccomp.command command <> 0 then fatal "%s: failed" command
let ( / ) = Filename.concat
let quote = Filename.quote

let read_lines file =
  if Sys.file_exists file then
    In_channel.with_open_text file In_channel.input_lines
  else []

let write_lines file lines =
  Out_channel.with_open_text file (fun out ->
      List.iter
        (fun line ->
          Out_channel.output_string out line;
          Out_channel.output_char out '\n')
        lines)

let rec make_directory dir =
  if not (Sys.file_exists dir) then (
    make_directory (Filename.dirname dir);
    Sys.mkdir dir 0o777)

(* The file that marks the directory of [-lean-dir] as one that the driver
   made, or found empty, to keep what it makes from Lean: it writes, replaces
   and removes files there, and nowhere else but in the outputs of the units
   that it is asked to compile. *)
let owner_marker = "MADE-BY-OCAMLOPT"

let owner_text =
  [
    "ocamlopt keeps here what it makes when it compiles Lean files (see \
     -lean-dir).";
    "It writes, replaces and removes files in this directory: keep no others \
     in it.";
  ]

let is_owned dir = Sys.file_exists (dir / owner_marker)

let not_owned dir =
  fatal
    "The Lean directory %s (named by -lean-dir, by default _lean) is not \
     empty, and has no file %s to show that ocamlopt made it. ocamlopt writes, \
     replaces and removes files in that directory, so it does not use one that \
     may hold other files. Name with -lean-dir a directory that does not exist \
     yet or is empty, or remove %s if it only holds what an earlier ocamlopt \
     made from Lean."
    dir owner_marker dir

(** Makes [dir], the directory of [-lean-dir], or checks that it may be used as
    such: the driver made it, or it is empty. *)
let claim_directory dir =
  if not (Sys.file_exists dir) then (
    let parent = Filename.dirname dir in
    make_directory parent;
    (* The directory appears with the marker in it, so that another compiler
        running at the same time never sees it without. *)
    let temporary =
      Filename.temp_file ~temp_dir:parent (Filename.basename dir) ".new"
    in
    Sys.remove temporary;
    Sys.mkdir temporary 0o777;
    write_lines (temporary / owner_marker) owner_text;
    try Sys.rename temporary dir
    with Sys_error _ ->
      (* Another compiler made it first. *)
      Sys.remove (temporary / owner_marker);
      Sys.rmdir temporary);
  if not (Sys.is_directory dir) then
    fatal "The Lean directory %s (named by -lean-dir) is not a directory" dir
  else if is_owned dir then ()
  else if Array.length (Sys.readdir dir) = 0 then
    write_lines (dir / owner_marker) owner_text
  else not_owned dir

(** Fails if [file] is there and is not what the driver or the exporter
    generated, which starts with [header]: it is not replaced. *)
let is_hand_written file ~header =
  Sys.file_exists file
  && not
       (In_channel.with_open_bin file (fun channel ->
            match
              In_channel.really_input_string channel (String.length header)
            with
            | Some start -> String.equal start header
            | None -> false))

let check_generated file ~header =
  if is_hand_written file ~header then
    fatal
      "%s was not generated by ocamlopt (it does not start with %S), and \
       ocamlopt would replace it: move it out of the Lean directory"
      file header

(** The components of the Lean module that [file] defines: its path below
    [root], which is by default the directory that holds it. *)
let rec without_current_directory path =
  match String.starts_with ~prefix:"./" path with
  | true ->
      without_current_directory (String.sub path 2 (String.length path - 2))
  | false -> path

let module_components file =
  let base = Filename.remove_extension (Filename.basename file) in
  match !Oxcaml_flags.lean_root with
  | None -> (Filename.dirname file, [ base ])
  | Some root ->
      let file = without_current_directory file in
      let prefix =
        match without_current_directory root with
        | "" | "." -> ""
        | root -> if String.ends_with ~suffix:"/" root then root else root ^ "/"
      in
      if not (String.starts_with ~prefix file) then
        fatal "%s is not below the Lean root directory %s" file root;
      let below =
        String.sub file (String.length prefix)
          (String.length file - String.length prefix)
      in
      ( root,
        String.split_on_char '/' (Filename.remove_extension below)
        |> List.filter (fun component -> not (String.equal component "")) )

(* The exporter finds Lean's libraries by running [lean], so the directory of
   the executable has to be on the path. *)
let lean ~dir arguments =
  let executable = !Oxcaml_flags.lean_executable in
  let path =
    if
      Filename.is_implicit executable
      && String.equal (Filename.basename executable) executable
    then ""
    else
      Printf.sprintf "PATH=%s:\"$PATH\" " (quote (Filename.dirname executable))
  in
  Printf.sprintf "%sLEAN_PATH=%s %s %s" path (quote dir) (quote executable)
    arguments

(** The directory that holds the exporter, a Lean program: one of the include
    directories, or the one it is installed in. *)
let export_directory () =
  let installed = Config.standard_library / "lean_export" in
  let candidates =
    List.map
      (fun ({ path; _ } : Clflags.include_dir) ->
        Misc.expand_directory Config.standard_library path)
      (List.rev !Clflags.include_dirs)
    @ [ installed ]
  in
  match
    List.find_opt
      (fun dir -> Sys.file_exists (dir / "LcnfExport.lean"))
      candidates
  with
  | Some dir -> dir
  | None ->
      fatal "Cannot find LcnfExport.lean in the include directories or in %s"
        installed

(** What is in [dir] depends on the versions of Lean and of this compiler. *)
let check_versions ~dir =
  let found = dir / "VERSION.new" in
  run (lean ~dir (Printf.sprintf "--version > %s" (quote found)));
  let versions = Config.cmx_magic_number :: read_lines found in
  let recorded = dir / "VERSION" in
  if not (Sys.file_exists recorded) then write_lines recorded versions
  else if not (List.equal String.equal (read_lines recorded) versions) then
    fatal
      "%s was made by another version of Lean or of this compiler: remove it, \
       or name another directory with -lean-dir"
      dir

let add_include_directory path =
  if
    not
      (List.exists
         (fun (dir : Clflags.include_dir) -> String.equal dir.path path)
         !Clflags.include_dirs)
  then
    let dir : Clflags.include_dir = { path; cmx_guaranteed = false } in
    Clflags.include_dirs := dir :: !Clflags.include_dirs

let unit_of_module name =
  String.capitalize_ascii (String.concat "__" (String.split_on_char '.' name))

(** The units that a unit depends on, as the exporter recorded them: first those
    of the modules with initialisers that Lean initialises before the unit's
    module, in the order of its imports, then the others that it refers to. *)
let dependencies ~dir unit =
  List.filter_map
    (fun name ->
      if String.equal name "" then None else Some (unit_of_module name))
    (read_lines (dir / (unit ^ ".deps")))

(** The order in which the given units are archived, and so initialised: each
    after those among them that it depends on. It is a function of the set of
    units and of their dependencies only, not of the order in which they were
    compiled: the units are taken in alphabetical order, each preceded by its
    dependencies in the order of {!dependencies}. *)
let archive_order ~dir units =
  let units = List.sort_uniq String.compare units in
  let archived = Hashtbl.create 64 in
  List.iter (fun unit -> Hashtbl.replace archived unit false) units;
  let rec visit order unit =
    match Hashtbl.find_opt archived unit with
    | None | Some true -> order
    | Some false ->
        Hashtbl.replace archived unit true;
        unit :: List.fold_left visit order (dependencies ~dir unit)
  in
  List.rev (List.fold_left visit [] units)

(** Adds to the library units recorded in [dir] those of [units] that are new.
    Returns all of them, and whether the record changed. *)
let record_library_units ~dir units =
  let file = dir / "LIBRARY" in
  let recorded = read_lines file in
  let all = List.sort_uniq String.compare (recorded @ units) in
  let changed = not (List.equal String.equal recorded all) in
  if changed then write_lines file all;
  (all, changed)

(** Whether the unit has initialisers of its own to run. Lean runs those of
    every module that a program imports, so such a unit has to be linked even
    when no code refers to it. *)
let has_initialisers lcnf =
  List.exists
    (fun line ->
      String.starts_with ~prefix:"(init-order" line && String.contains line '"')
    (read_lines lcnf)

type main = { arguments : bool; exit_code : bool }

(* How a program runs the [main] of a Lean module, or [None] if the module
   declares none, in the words of the exporter (see [entryPoint] in
   LcnfInterface.lean): [none], or [args] or [no-args] then [exit-code] or
   [no-exit-code]. *)
let main_of_words ~file words =
  let flag word ~set ~unset =
    if String.equal word set then true
    else if String.equal word unset then false
    else fatal "%s: %s is neither %s nor %s" file word set unset
  in
  match words with
  | [ "none" ] -> None
  | [ arguments; exit_code ] ->
      Some
        {
          arguments = flag arguments ~set:"args" ~unset:"no-args";
          exit_code = flag exit_code ~set:"exit-code" ~unset:"no-exit-code";
        }
  | _ ->
      fatal
        "%s: %S does not say how to run main (expected none, or args or \
         no-args then exit-code or no-exit-code)"
        file (String.concat " " words)

let words_of_main = function
  | None -> "none"
  | Some { arguments; exit_code } ->
      (if arguments then "args" else "no-args")
      ^ if exit_code then " exit-code" else " no-exit-code"

(* The exporter says how a program runs the [main] of each module that it
   exports in this file, and always names the value for that declaration
   [main] in the interface of the unit. That the interface has a value of
   that name does not tell: in a module without [main] it is another
   declaration that has it, [Main] for one. *)
let main_of_unit ~dir unit =
  let file = dir / (unit ^ ".main") in
  match read_lines file with
  | [ line ] -> main_of_words ~file (String.split_on_char ' ' line)
  | [] when not (Sys.file_exists file) ->
      fatal "%s is missing: the Lean exporter writes it for each module" file
  | _ -> fatal "%s: not one line, which is what the Lean exporter writes" file

(* Marks a unit of [dir] as made from a module of the user, not of Lean's
   libraries. Once the unit is compiled, it holds the digests of the files
   made, the [.cmx] and the object file, and how to run the module's [main]:
   what is linked is checked against both files, because under -opaque two
   modules with different [main]s can have the same [.cmx]. *)
let user_marker ~dir unit = dir / (unit ^ ".user")
let digest file = Digest.to_hex (Digest.file file)

(* The units that Lean initialises before [unit] and that have initialisers
   of their own: a program with [unit] has to be linked with them, whether or
   not its code refers to them. *)
let initialised_imports ~dir =
  let initialised = Hashtbl.create 16 in
  let has_initialisers unit =
    match Hashtbl.find_opt initialised unit with
    | Some result -> result
    | None ->
        let result = has_initialisers (dir / (unit ^ ".lcnf")) in
        Hashtbl.add initialised unit result;
        result
  in
  fun unit ->
    let seen = Hashtbl.create 16 in
    let rec visit found unit =
      if Hashtbl.mem seen unit then found
      else (
        Hashtbl.add seen unit ();
        let deps = dir / (unit ^ ".deps") in
        if not (Sys.file_exists deps) then found
        else
          List.fold_left
            (fun found name ->
              let import = unit_of_module name in
              let found = visit found import in
              if has_initialisers import && not (List.mem import found) then
                import :: found
              else found)
            found (read_lines deps))
    in
    List.filter (fun import -> not (String.equal import unit)) (visit [] unit)

let with_required_units units f =
  Oxcaml_flags.lean_required_units := units;
  Fun.protect f ~finally:(fun () -> Oxcaml_flags.lean_required_units := [])

(* What the interfaces that the exporter generates start with. *)
let interface_header = "(* The Lean module "

(* Fails if there is a hand-written interface for the Lean module of [file],
   beside it or where the interface of its unit would be: the driver would
   ignore it. *)
let check_no_interface ~file ~output_prefix =
  List.iter
    (fun mli ->
      if is_hand_written mli ~header:interface_header then
        fatal
          "%s: there is an interface %s for this Lean module. ocamlopt \
           generates the interface of a Lean module from the Lean code, and \
           does not yet check a hand-written interface against it: it would \
           ignore %s and replace %s. Remove or rename %s."
          file mli mli (output_prefix ^ ".cmi") mli)
    (List.sort_uniq String.compare
       [ Filename.remove_extension file ^ ".mli"; output_prefix ^ ".mli" ])

let compile ~interface ~implementation ~create_archive ~obj_ext ~lib_ext file =
  let dir = !Oxcaml_flags.lean_dir in
  let root, components = module_components file in
  let module_name = String.concat "." components in
  let unit = String.capitalize_ascii (String.concat "__" components) in
  let export = export_directory () in
  let output_prefix = Compenv.output_prefix (root / (unit ^ ".lean")) in
  check_no_interface ~file ~output_prefix;
  claim_directory dir;
  check_versions ~dir;
  add_include_directory dir;
  List.iter add_include_directory [ "+unix"; "+lean_runtime" ];
  if not (Sys.file_exists (dir / "LcnfInterface.olean")) then
    run
      (lean ~dir
         (Printf.sprintf "--root=%s -o %s %s" (quote export)
            (quote (dir / "LcnfInterface.olean"))
            (quote (export / "LcnfInterface.lean"))));
  let olean = List.fold_left ( / ) dir components ^ ".olean" in
  make_directory (Filename.dirname olean);
  run
    (lean ~dir
       (Printf.sprintf "%s --root=%s -o %s %s"
          (String.concat " " (List.rev_map quote !Oxcaml_flags.lean_options))
          (quote root) (quote olean) (quote file)));
  (* The exporter skips a module whose [.deps] file is there. *)
  let deps = dir / (unit ^ ".deps") in
  check_generated (dir / (unit ^ ".mli")) ~header:interface_header;
  if Sys.file_exists deps then Sys.remove deps;
  let main_file = dir / (unit ^ ".main") in
  if Sys.file_exists main_file then Sys.remove main_file;
  write_lines (user_marker ~dir unit) [];
  run
    (lean ~dir
       (Printf.sprintf "--run %s --closure %s %s"
          (quote (export / "LcnfExport.lean"))
          (quote dir) (quote module_name)));
  let main = main_of_unit ~dir unit in
  let library_units =
    List.filter
      (fun unit -> not (Sys.file_exists (dir / (unit ^ ".user"))))
      (read_lines (dir / "ORDER"))
  in
  let initialised_imports = initialised_imports ~dir in
  let compile_unit ~output_prefix unit =
    interface ~source_file:(dir / (unit ^ ".mli")) ~output_prefix;
    with_required_units (initialised_imports unit) (fun () ->
        implementation ~source_file:(dir / (unit ^ ".lcnf")) ~output_prefix)
  in
  let compiled = ref false in
  let compile_if_missing unit =
    let output_prefix = dir / unit in
    if not (Sys.file_exists (output_prefix ^ obj_ext)) then (
      compile_unit ~output_prefix unit;
      compiled := true)
  in
  List.iter compile_if_missing library_units;
  let all_library_units, changed = record_library_units ~dir library_units in
  let archived_units = archive_order ~dir all_library_units in
  (* The archive also holds the units that other programs needed: their
     object files may have been removed since. *)
  List.iter compile_if_missing archived_units;
  let archive = dir / ("lean_lib" ^ lib_ext) in
  if changed || !compiled || not (Sys.file_exists archive) then (
    (* The archiver finds its inputs through the load path, which has not been
       set up if nothing was compiled above. *)
    Compmisc.init_path ();
    create_archive
      (List.map (fun unit -> (dir / unit) ^ obj_ext) archived_units)
      archive);
  compile_unit ~output_prefix unit;
  let object_file = output_prefix ^ obj_ext in
  write_lines (user_marker ~dir unit)
    [
      "cmx " ^ digest object_file;
      "object " ^ digest (output_prefix ^ Config.ext_obj);
      "main " ^ words_of_main main;
    ];
  object_file

(* The unit of a [.cmx] file that this compiler made from a Lean module, with
   how to run the module's [main], if the record of the unit says that the
   [.cmx] and the object file beside it are the files made. *)
let lean_unit ~dir ~obj_ext file =
  if not (Filename.check_suffix file obj_ext && Sys.file_exists file) then None
  else
    let unit =
      String.capitalize_ascii
        (Filename.basename (Filename.chop_suffix file obj_ext))
    in
    let marker = user_marker ~dir unit in
    let object_file = Filename.chop_suffix file obj_ext ^ Config.ext_obj in
    match List.map (String.split_on_char ' ') (read_lines marker) with
    | [] when not (Sys.file_exists marker) -> None
    | [] ->
        fatal
          "Cannot link %s: %s records that ocamlopt started to compile the \
           Lean module of unit %s and did not finish. Compile the module \
           again. If %s was not made from Lean, remove %s."
          file marker unit file marker
    | [ [ "cmx"; cmx ]; [ "object"; obj ]; "main" :: main ] ->
        let main = main_of_words ~file:marker main in
        if
          String.equal cmx (digest file)
          && Sys.file_exists object_file
          && String.equal obj (digest object_file)
        then Some (unit, main)
        else
          fatal
            "Cannot link %s: %s records how to run the Lean module of unit %s \
             as ocamlopt last compiled it, and %s and %s are not the files \
             that it made then. Compile the module again, and link the files \
             that this makes. If %s was not made from Lean, remove %s."
            file marker unit file object_file file marker
    | _ :: _ ->
        fatal
          "%s: not what ocamlopt writes (expected the lines cmx DIGEST, object \
           DIGEST and main, then how to run main)"
          marker

let entry_point_header = "(* The entry point of a program, made by ocamlopt"

let entry_point unit { arguments; exit_code } =
  [
    Printf.sprintf "%s for the Lean module of unit %s. *)" entry_point_header
      unit;
    "let () =";
    "  Lean_types.Program.start ();";
    Printf.sprintf "  match %s.main %s() with" unit
      (if arguments then "(Lean_types.Program.arguments ()) " else "");
    (if exit_code then "  | Ok code -> exit code" else "  | Ok () -> ()");
    "  | Error error ->";
    "    prerr_endline";
    "      (\"uncaught exception: \"";
    "      ^ Init__System__IOError.io_error_to_string error);";
    "    exit 1";
  ]

let check_link_flags ~linking =
  match !Oxcaml_flags.lean_task_fibers with
  | Some (_ : bool) when not linking ->
      fatal
        "-lean-task-fibers and -no-lean-task-fibers only apply when a program \
         is linked"
  | Some _ | None -> ()

(* The stack of a fiber, in words: that of the main stack unless the limit
   on stack size was raised. *)
let task_fiber_stack = "Xfiber_stack_size=1M"

let set_task_fibers () =
  match !Oxcaml_flags.lean_task_fibers with
  | Some false -> ()
  | Some true | None ->
      let given = !Clflags.ocamlrunparam in
      let is_set =
        List.exists
          (String.starts_with ~prefix:"Xfiber_stack_size=")
          (String.split_on_char ',' given)
      in
      if not is_set then
        Clflags.ocamlrunparam :=
          if String.equal given "" then task_fiber_stack
          else given ^ "," ^ task_fiber_stack

let link_inputs ~implementation ~obj_ext ~lib_ext objects =
  let dir = !Oxcaml_flags.lean_dir in
  let found =
    List.map (fun file -> (file, lean_unit ~dir ~obj_ext file)) objects
  in
  match List.filter_map snd found with
  | [] -> objects
  | _ :: _ ->
      if not (is_owned dir) then not_owned dir;
      List.iter add_include_directory [ dir; "+unix"; "+lean_runtime" ];
      set_task_fibers ();
      let given library =
        List.exists
          (fun file ->
            String.equal (Filename.basename file) (Filename.basename library))
          objects
      in
      let libraries =
        List.filter
          (fun library -> not (given library))
          [
            "unix" ^ lib_ext;
            "lean_runtime" ^ lib_ext;
            dir / ("lean_lib" ^ lib_ext);
          ]
      in
      (* The libraries go just before the first unit made from Lean. *)
      let rec with_libraries = function
        | [] -> libraries
        | (_, Some _) :: _ as found -> libraries @ List.map fst found
        | (file, None) :: rest -> file :: with_libraries rest
      in
      let entry =
        match List.rev found with
        | (_, Some (unit, Some main)) :: _ ->
            let output_prefix = dir / ("Lean_main_of_" ^ unit) in
            let source_file = output_prefix ^ ".ml" in
            check_generated source_file ~header:entry_point_header;
            write_lines source_file (entry_point unit main);
            implementation ~source_file ~output_prefix;
            [ output_prefix ^ obj_ext ]
        | (_, (None | Some (_, None))) :: _ | [] -> []
      in
      with_libraries found @ entry
