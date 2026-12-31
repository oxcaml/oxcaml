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

(*= OxCaml-Written-By: ai:fable-5.2, ai:opus-5.5, ai:opus-5.6
    OxCaml-Review-Status: ai:astra-6.3:high, ai:fable-5.2:xhigh *)

let ( / ) = Filename.concat

type error =
  | Not_enabled of string
  | Needed_unit_not_found of { file : string; unit : string; cmx : string }
  | Needed_unit_unfinished of { file : string; unit : string; record : string }
  | Needed_unit_stale of {
      file : string;
      unit : string;
      found : string;
      record : string;
      name : string;
    }
  | Foreign_library_unit of {
      file : string;
      unit : string;
      found : string;
      expected : string;
    }
  | Parent_in_output of { file : string; output : string }
  | Output_in_library of { file : string; output : string; library : string }
  | Colon_in_search_path of { file : string; dir : string }
  | Toolchain_root_in_search_path of {
      file : string;
      dir : string option;
      root : string;
    }
  | Module_files_exist of { file : string; files : string list }
  | Undeclared_module of { file : string; files : string list }
  | Not_a_module of { file : string; files : string list }
  | Incomplete_module_files of {
      file : string;
      written : string list;
      missing : string list;
    }
  | Classic_mode of string
  | Jsir_target of { file : string; program : string }
  | Print_types of string
  | Disabled_extension of {
      file : string;
      extension : string;
      needed_for : string;
    }
  | Parameters of string
  | Stop_after of { file : string; pass : string }
  | Output_not_named_after_unit of {
      file : string;
      name : string;
      unit : string;
      output : string;
    }
  | System_error of { file : string; message : string }
  | Library_without_modules of { option : string; dir : string }
  | Library_not_empty of { option : string; dir : string }
  | Not_a_unit_of_export of { file : string; unit : string; exported : string }
  | Unit_output_name of { file : string; unit : string; output : string }
  | Not_an_lcnf_file of string
  | Unit_not_compiled of { file : string; unit : string; missing : string }
  | Library_unit_without_compile_only
  | Missing_unit_file of { exported : string; unit : string; missing : string }
  | Unfinished_unit of { unit : string; record : string }
  | Unit_of_another_export of {
      exported : string;
      unit : string;
      record : string;
    }
  | Stale_unit of { unit : string; record : string; files : string list }
  | Not_compiled_together of {
      unit : string;
      file : string;
      dependency : string;
      other_file : string;
    }
  | From_export_without_make_library
  | No_files_for_deps
  | Not_a_lean_file of string
  | Oxcaml_file_for_deps of string
  | Missing_file of string
  | Incompatible_options of { flag : string; other : string; why : string }
  | Files_with_make_library of { option : string; inputs : string list }
  | Modules_without_library
  | Modules_with_from_export
  | Module_without_library
  | Task_fibers_without_link

exception Error of error

type compilers = {
  interface : source_file:string -> output_prefix:string -> unit;
  implementation : source_file:string -> output_prefix:string -> unit;
  lcnf_implementation :
    required_units:string list ->
    library_unit:bool ->
    source_file:string ->
    output_prefix:string ->
    unit;
  create_archive : string list -> string -> unit;
  obj_ext : string;
  lib_ext : string;
}

let compilers unix (module Compiler : Optcompile.S) ~lcnf_to_cmm ~argv =
  {
    interface = Compiler.interface;
    implementation =
      (fun ~source_file ~output_prefix ->
        Compiler.implementation ~start_from:Clflags.Compiler_pass.Parsing
          ~source_file ~output_prefix ~keep_symbol_tables:true);
    lcnf_implementation =
      Lean_compile.implementation unix ~lcnf_to_cmm
        ~backend_flags:(Lean_compile.backend_flags ~argv);
    create_archive = Compiler.create_archive;
    obj_ext = Compiler.ext_flambda_obj;
    lib_ext = Compiler.ext_flambda_lib;
  }

(* Calls [f], which compiles a file that the driver or the exporter generated.
   The options that change how OxCaml source is read (-open and the other
   options that bring names into scope, -nopervasives, -pp and -ppx) are
   given for the OxCaml files of the command. They would change the meaning
   of a generated file, so they do not apply to it. Neither does -keywords:
   the names of a generated interface are chosen among the identifiers that
   are not keywords of the default edition (see [Lean_interface]). Neither
   does -unboxed-types, with which a type that has one constructor with one
   field, or is a record with one field, is represented by that field. In a
   generated interface, only a type marked as [[@@unboxed]] is so
   represented.

   The options that select the language extensions are not among these:
   they apply to every file of the command, and a command that disables an
   extension that a generated interface needs is rejected (see
   [check_supported]). *)
let with_options_of_generated_files f =
  Misc.protect_refs
    [
      R (Clflags.scope_args, []);
      R (Clflags.nopervasives, false);
      R (Clflags.preprocessor, None);
      R (Clflags.all_ppx, []);
      R (Clflags.keyword_edition, None);
      R (Clflags.unboxed_types, false);
    ]
    f

(* Writes the interface of [unit], whose files the exporter wrote at
   [source_prefix]. The text is rendered from the description of the
   interface of the unit (see [Lean_interface]), which must be that of a
   module of this unit. The descriptions of the other units whose types the
   interface names are looked up in [search].
   The driver writes the interface of a unit when the unit has been
   exported, before any unit that the exporter exported with it is
   compiled. *)
let write_interface ~search ~unit ~source_prefix =
  let text =
    Lean_interface.render
      ~find:(Lean_records.description_file ~search)
      ~unit
      (source_prefix ^ Lean_records.ext_deps)
  in
  Misc.output_to_file_via_temporary (source_prefix ^ ".mli")
    (fun (_ : string) channel -> Out_channel.output_string channel text)

(* Compiles a unit from its generated interface (see [write_interface]) and
   from the code that the exporter wrote, which are [source_prefix] followed
   by [.mli] and [.lcnf]. Warnings are disabled for the interface, since the
   user cannot act on a warning about a generated file.

   The interface can name a type of a unit that the module does not import,
   where Lean infers the type of a declaration. A build system passes the
   directory of such a unit with -H. A name that occurs in a source file is
   not looked up in the directories of -H, unless it is bound as with -bind.
   Each unit on which the unit depends is therefore bound for the
   interface. *)
let compile_unit compilers ~search ~library_unit ~source_prefix ~output_prefix
    unit =
  let bindings =
    List.map
      (fun dependency -> Clflags.Bind (dependency, dependency))
      (Lean_records.dependencies ~search unit)
  in
  with_options_of_generated_files (fun () ->
      Misc.protect_refs
        [ R (Clflags.scope_args, bindings) ]
        (fun () ->
          Warnings.without_warnings (fun () ->
              compilers.interface ~source_file:(source_prefix ^ ".mli")
                ~output_prefix));
      compilers.lcnf_implementation
        ~required_units:(Lean_records.initialised_imports ~search unit)
        ~library_unit
        ~source_file:(source_prefix ^ Lean_records.ext_lcnf)
        ~output_prefix)

(* Calls [f], which compiles a unit of Lean's libraries or creates the archive
   of these units. Later commands that use their directory reuse the unit and
   the archive. The following are given for the user's own units, or for the
   link of the command, and do not apply to them:

   - -for-pack. The units are not members of the pack.
   - -linkall, -requires-metaprogramming and -rectypes, which OxCaml records
     in the files that it writes. With -linkall, every later program would
     contain every unit of the archive, and its link would fail if one of
     them called a C function that the program does not define. With
     -requires-metaprogramming, the link of a later program without
     -uses-metaprogramming would be rejected. With -rectypes, a later command
     without -rectypes could not import the unit.
   - The C objects and the C options of the command: its object files and
     the arguments of -cclib and -ccopt. OxCaml records them in an archive,
     and by default a link that reads the archive adds them to its own. The
     command itself would link twice an object file given before the Lean
     file, and every later link would add it again. *)
let with_options_of_library_units f =
  Misc.protect_refs
    [
      R (Clflags.for_package, None);
      R (Clflags.link_everything, false);
      R (Clflags.requires_metaprogramming, false);
      R (Clflags.recursive_types, false);
      R (Clflags.ccobjs, []);
      R (Clflags.all_ccopts, []);
    ]
    f

(* Compiles the units of Lean's libraries that the exporter wrote to [dir]
   and that have not been compiled yet, and adds them to the record of
   library units in [dir]. The archive of all the recorded units is rebuilt
   if the record changed, if a unit was compiled or if the archive is
   missing.

   If one of the compiled files of a unit is missing from [dir], for example
   because it was deleted, the unit is compiled again, and so is every unit
   that depends on it, directly or through other units. Two compilations
   of one unit do not produce the same interface, nor the same symbols: both
   depend on what the compiler process has compiled before. A unit compiled
   against the earlier files can therefore not be linked with the new ones.

   The units are compiled, and the archive is created, as described for
   [with_options_of_library_units]. *)
let compile_library_units compilers ~dir units =
  let search = [ dir ] in
  (* The units that this call has compiled. *)
  let compiled = Hashtbl.create 16 in
  let depends_on_compiled unit =
    Hashtbl.length compiled > 0
    && List.exists (Hashtbl.mem compiled)
         (Lean_records.dependencies ~search unit)
  in
  (* Each list of units given to this function has the dependencies of a unit
     before the unit. *)
  let compile_if_needed unit =
    let output_prefix = dir / unit in
    let is_complete =
      List.for_all
        (fun extension -> Sys.file_exists (output_prefix ^ extension))
        [ ".cmi"; compilers.obj_ext; Config.ext_obj ]
    in
    if
      (not (Hashtbl.mem compiled unit))
      && ((not is_complete) || depends_on_compiled unit)
    then (
      with_options_of_library_units (fun () ->
          compile_unit compilers ~search ~library_unit:true
            ~source_prefix:output_prefix ~output_prefix unit);
      Hashtbl.replace compiled unit ())
  in
  List.iter compile_if_needed units;
  let all_library_units, changed =
    Lean_directory.record_library_units ~dir units
  in
  let archived_units = Lean_directory.archive_order ~search all_library_units in
  (* The archive also contains the units needed by other programs, whose
     object files may since have been removed. *)
  List.iter compile_if_needed archived_units;
  let archive = dir / (Lean_directory.library_archive ^ compilers.lib_ext) in
  if
    changed
    || Hashtbl.length compiled > 0
    || not
         (Sys.file_exists archive
         && Sys.file_exists
              (dir / (Lean_directory.library_archive ^ Config.ext_lib)))
  then (
    (* The archiver finds its inputs through the load path, which has not been
       set up if nothing was compiled above. *)
    Compmisc.init_path ();
    with_options_of_library_units (fun () ->
        compilers.create_archive
          (List.map
             (fun unit ->
               Lean_paths.explicit ((dir / unit) ^ compilers.obj_ext))
             archived_units)
          archive))

(* Checks the units of the user's modules that the module of [file] needs,
   directly or through other modules. Each was compiled by an earlier
   command, or earlier in this one, which recorded the digest of its [.cmx]
   file in [dir]. OxCaml must find that [.cmx] file in its search path, so
   that the unit being compiled records the version of each unit that it was
   compiled against, and a link with another version is rejected. Lean finds
   the module itself in [dir], whatever the search path of OxCaml.

   The [.cmi] file that OxCaml finds for such a unit must be the one that
   the same compilation wrote. OxCaml takes the types of the unit from that
   file. A directory that comes first in the search path can have a [.cmi]
   file of another compilation and no [.cmx] file. No link would reject the
   result if the unit only declares types, since its [.cmx] file is then
   not linked.

   The files of each of these units in [dir] must also be those of its last
   compilation, and that compilation must have read the compilations of the
   other units that [dir] has now (see [Lean_records.check_directory_unit]).
   The function returns the units, each with the digest that identifies its
   compilation. *)
let check_needed_units ~file ~dir ~obj_ext units =
  Compmisc.init_path ();
  List.map
    (fun unit ->
      let record = dir / (unit ^ Lean_records.ext_record) in
      let cmx = unit ^ obj_ext in
      let found =
        match Load_path.find_normalized cmx with
        | found -> found
        | exception Not_found ->
            raise (Error (Needed_unit_not_found { file; unit; cmx }))
      in
      let stale ~found name =
        raise (Error (Needed_unit_stale { file; unit; found; record; name }))
      in
      match
        List.map (String.split_on_char ' ') (Lean_paths.read_lines record)
      with
      | [ "cmx"; recorded ] :: _
        when String.equal recorded (Lean_records.digest found) ->
          let compilation = Lean_records.check_directory_unit ~file ~dir unit in
          (* OxCaml does not read a file that it does not find. *)
          let name = unit ^ ".cmi" in
          (match Load_path.find_normalized name with
          | cmi
            when not
                   (String.equal compilation
                      (Lean_records.directory_compilation ~dir ~cmi ~cmx:found
                         unit)) ->
              stale ~found:cmi name
          | (_ : string) | (exception Not_found) -> ());
          (unit, compilation)
      | [] -> raise (Error (Needed_unit_unfinished { file; unit; record }))
      | _ :: _ -> stale ~found cmx)
    units

(* Checks the unit of a user's module that Lean loaded for the module of
   [file], and that the export names nowhere else: Lean inlined all the code
   of the module that is used. OxCaml reads no file of such a unit, so its
   [.cmx] file is not looked up as [check_needed_units] does. The compilation
   of the module must have finished, and the rest is as for the other units
   (see [Lean_records.check_directory_unit]). The function returns the unit
   with the digest that identifies its compilation. *)
let check_loaded_unit ~file ~dir unit =
  let record = dir / (unit ^ Lean_records.ext_record) in
  (match Lean_paths.read_lines record with
  | [] -> raise (Error (Needed_unit_unfinished { file; unit; record }))
  | _ :: _ -> ());
  (unit, Lean_records.check_directory_unit ~file ~dir unit)

(* Checks the [.cmi] file that OxCaml finds for each of [units]: the units
   of Lean's libraries that the module of [file] needs, directly or through
   other units. [dir] is the Lean directory or the Lean library, which has
   the compiled files of these units. OxCaml takes the types of a unit from
   the [.cmi] file that its search path gives. A directory that comes before
   [dir] can have a file of that name that describes other types. The
   archive of [dir] records the interfaces of its units, so a link that
   includes it rejects a unit compiled against such a file. A link of
   archives of the user alone need not include it. The file must therefore
   be the one in [dir], or a copy of it. A file found for a unit that [dir]
   does not have yet is in another directory, and is rejected.

   A build can keep, in a directory of the search path, a symbolic link to
   the file in [dir]. The link has no target until the unit is compiled.
   [resolved] is given for the check that precedes the compilation of the
   units, and returns the components of a path with its symbolic links
   resolved. That check also accepts a file found whose resolved path is
   that of the file in [dir]. The check that follows the compilation
   compares the two files. *)
let check_library_units ?resolved ~file ~dir units =
  Compmisc.init_path ();
  List.iter
    (fun unit ->
      let name = unit ^ ".cmi" in
      let expected = dir / name in
      match Load_path.find_normalized name with
      | exception Not_found -> ()
      | found ->
          let is_copy () =
            Sys.file_exists expected && Sys.file_exists found
            && String.equal
                 (Lean_records.digest found)
                 (Lean_records.digest expected)
          in
          let is_link () =
            match resolved with
            | None -> false
            | Some resolved ->
                List.equal String.equal (resolved found) (resolved expected)
          in
          if not (String.equal found expected || is_copy () || is_link ()) then
            raise (Error (Foreign_library_unit { file; unit; found; expected })))
    units

(* The units of the Lean library [library] that the unit [unit] needs,
   directly or through other units, with -lean-library. A unit of the
   library is one whose [.lean-deps] file is found in a directory of
   [search] for which [is_library] holds (see
   [Lean_records.check_imported_units]), or one that a unit of the library
   needs. The units of the library were compiled against one another. The
   dependencies of a unit of the library are therefore read in [library]
   alone: another directory of [search] can have a [.lean-deps] file with
   the name of one of them. A unit can be visited both as a unit of the
   user and as a unit of the library. *)
let needed_library_units ~search ~library ~is_library unit =
  let seen = Hashtbl.create 64 in
  let rec visit ~in_library found unit =
    if Hashtbl.mem seen (unit, in_library) then found
    else (
      Hashtbl.add seen (unit, in_library) ();
      if in_library then
        unit
        :: List.fold_left (visit ~in_library) found
             (Lean_records.dependencies ~search:[ library ] unit)
      else
        match Lean_records.description_file ~search unit with
        | Some deps when is_library (Filename.dirname deps) ->
            visit ~in_library:true found unit
        | Some _ | None ->
            List.fold_left (visit ~in_library) found
              (Lean_records.dependencies ~search unit))
  in
  visit ~in_library:false [] unit

(* Compiles the user's unit [unit] from the files that the exporter wrote at
   [source_prefix], checks that it imports the runtime's [Lean_from_lcnf], and
   writes its record [record], which describes how to run [main].
   [compilation] is called once the unit is compiled, and returns the lines
   of the record that identify compilations (see
   [Lean_records.compilation_lines]). *)
let finish_unit compilers ~file ~search ~source_prefix ~output_prefix ~record
    ~compilation unit main =
  compile_unit compilers ~search ~library_unit:false ~source_prefix
    ~output_prefix unit;
  Lean_records.check_marker ~file ~output_prefix ~obj_ext:compilers.obj_ext
    ~lib_ext:compilers.lib_ext;
  let compilation = compilation () in
  Lean_records.write_record record ~output_prefix ~obj_ext:compilers.obj_ext
    ~compilation main

(* Runs Lean on [file], to write [olean] and, for a file under [module]
   (Lean's module system), [module_files] beside it. None of these files
   exists when the function is called. Lean can fail after it has written
   some of them, as it does when it cannot write a file that an option of
   -leanopt names. The files that it wrote are then removed. Such a file is
   not a complete output of a compilation, and where it is not a declared
   output, the next command would reject it as a file of the user. *)
let elaborate ~file ~components ~path ~root ~olean module_files =
  Misc.try_finally
    ~exceptionally:(fun () ->
      List.iter
        (fun file -> if Sys.file_exists file then Sys.remove file)
        (olean :: module_files))
    (fun () -> Lean_command.elaborate ~file ~components ~path ~root olean)

(* Whether Lean wrote, beside [olean], the files that it writes for a file
   under [module] (Lean's module system), which are [module_files]. None of
   these files existed before Lean ran, so Lean wrote those that exist. Lean
   writes only some of them when its option [compiler.postponeCompile] is
   true at the end of the file. Such a compilation is rejected, and the files
   that Lean wrote are removed with [olean]. A later command would otherwise
   read them with files that are missing, or that another compilation
   wrote. *)
let wrote_module_files ~file ~olean module_files =
  match List.partition Sys.file_exists module_files with
  | [], _ -> false
  | _ :: _, [] -> true
  | (_ :: _ as written), (_ :: _ as missing) ->
      List.iter
        (fun file -> if Sys.file_exists file then Sys.remove file)
        (olean :: written);
      raise (Error (Incomplete_module_files { file; written; missing }))

(* Compiles the module of [file] into the unit [unit] at [output_prefix],
   using the Lean directory as a cache. The units compiled from Lean's
   libraries, and the files generated by the exporter for the module, are
   written to the Lean directory. *)
let compile_with_cache ~realpath ~readlink compilers ~export ~file ~root
    ~components ~unit ~output_prefix =
  let dir = Lean_directory.lean_dir () in
  Lean_paths.check_no_colon ~what:"The Lean directory" dir;
  Lean_directory.claim_directory dir;
  Lean_records.check_versions ~dir ~export ~record:true;
  Lean_paths.add_include_directory dir;
  Lean_paths.add_runtime_directories ();
  Lean_command.compile_exporter_modules ~dir ~export;
  let olean = List.fold_left ( / ) dir components ^ Lean_paths.ext_olean in
  Compmisc.make_directory (Filename.dirname olean);
  (* A module whose unit is that of another module is rejected before its
     record is cleared. The other module, which may be one of Lean's
     libraries, would otherwise be left with an empty record. *)
  Lean_records.check_generated (dir / (unit ^ ".mli")) ~file ~unit ~components;
  let record = dir / (unit ^ Lean_records.ext_record) in
  Lean_records.clear_record record;
  (* The files that Lean can write for the module are removed before Lean
     runs. Lean does not write all of them in every compilation: it writes
     four only for a file under [module]. A file of an earlier compilation
     that was left in place would be read, with the new [.olean] file, by
     the compilation of a module that imports this one. *)
  let module_files =
    List.map
      (( ^ ) (Filename.remove_extension olean))
      Lean_paths.module_extensions
  in
  List.iter
    (fun file -> if Sys.file_exists file then Sys.remove file)
    (olean :: module_files);
  elaborate ~file ~components ~path:[ dir ] ~root ~olean module_files;
  ignore (wrote_module_files ~file ~olean module_files : bool);
  (* The exporter skips a module whose [.lean-deps] file already exists. *)
  let deps = dir / (unit ^ Lean_records.ext_deps) in
  if Sys.file_exists deps then Sys.remove deps;
  let main_file = dir / (unit ^ Lean_records.ext_main) in
  if Sys.file_exists main_file then Sys.remove main_file;
  (* The file must be the one that this export writes. *)
  let loaded_file = dir / (unit ^ Lean_records.ext_loaded) in
  if Sys.file_exists loaded_file then Sys.remove loaded_file;
  let export_what = Lean_command.exporting ~file components in
  (* The exporter imports the module by name. Lean searches [dir] before its
     own libraries, and no other directory. [dir] has the root of the module,
     since [olean] is in it, so the module is loaded from [olean]. *)
  Lean_command.run_exporter ~what:export_what ~path:[ dir ] ~export
    [ "--closure"; dir; String.concat "." components ];
  let main = Lean_records.read_main main_file in
  (* The units that the module needs. Those with a record are units of the
     user's modules, and the others are units of Lean's libraries. *)
  let users, libraries =
    List.partition
      (fun unit -> Sys.file_exists (dir / (unit ^ Lean_records.ext_record)))
      (Lean_command.read_made ~what:export_what (dir / "ORDER"))
  in
  (* The check is made before the units of Lean's libraries are compiled, so
     that none is compiled against a file of another directory. It is made
     again afterwards: a unit that is compiled again has a new [.cmi] file,
     and a copy of the earlier one is then another file. Only the first
     check accepts a symbolic link to a file of [dir] that does not exist
     yet. *)
  check_library_units
    ~resolved:(Lean_paths.resolved_path ~realpath ~readlink)
    ~file ~dir libraries;
  (* The exporter has exported the module, and the modules of Lean's
     libraries that it needs and that no earlier command exported. A unit of
     Lean's libraries that an earlier command exported has its interface,
     and has been compiled. *)
  List.iter
    (fun library ->
      let source_prefix = dir / library in
      if
        not
          (Sys.file_exists (source_prefix ^ ".mli")
          && Sys.file_exists (source_prefix ^ ".cmi"))
      then write_interface ~search:[ dir ] ~unit:library ~source_prefix)
    libraries;
  write_interface ~search:[ dir ] ~unit ~source_prefix:(dir / unit);
  compile_library_units compilers ~dir libraries;
  check_library_units ~file ~dir libraries;
  let users =
    List.filter (fun needed -> not (String.equal needed unit)) users
  in
  let needed = check_needed_units ~file ~dir ~obj_ext:compilers.obj_ext users in
  (* Lean can inline all the code of a module that the unit uses. The export
     then names the module nowhere else than among the modules that Lean
     loaded and found in the Lean directory, although the unit contains code
     of the [.olean] file that Lean read. The unit needs the compilation of
     each of these modules too. As above, those with a record are the user's
     modules. *)
  let inlined =
    Lean_command.read_made ~what:export_what loaded_file
    |> List.filter (fun name -> not (String.equal name ""))
    |> List.map Lean_paths.unit_of_module
    |> List.filter (fun loaded ->
        Sys.file_exists (dir / (loaded ^ Lean_records.ext_record))
        && not (String.equal loaded unit || List.mem loaded users))
  in
  let needed = needed @ List.map (check_loaded_unit ~file ~dir) inlined in
  finish_unit compilers ~file ~search:[ dir ] ~source_prefix:(dir / unit)
    ~output_prefix ~record
    ~compilation:(fun () ->
      Lean_records.directory_lines ~dir ~components ~output_prefix
        ~obj_ext:compilers.obj_ext unit needed)
    unit main

(* Compiles the module of [file] against a library. The files of the module
   are written beside [output_prefix], and nothing else is written except in
   a temporary directory. *)
let compile_with_library ~realpath ~readlink ~symlink compilers ~library ~export
    ~file ~root ~components ~unit ~output_prefix =
  Lean_directory.check_library library;
  Lean_paths.check_no_colon ~what:"The Lean library" library;
  Lean_records.check_versions ~dir:library ~export ~record:false;
  let output_dir = Filename.dirname output_prefix in
  let module_path = List.fold_left ( / ) output_dir components in
  (* The outputs of the command are the files of the unit, and the files that
     Lean writes for the module beside its [.olean] file. Before anything is
     written, their paths are compared with that of the library, with
     symbolic links resolved both in their parents and in the files
     themselves. *)
  (* [resolved_path] drops [..] before it resolves links: an output path
     with [..] after a link to the library would escape the check. *)
  if List.exists (String.equal "..") (String.split_on_char '/' output_prefix)
  then raise (Error (Parent_in_output { file; output = output_prefix }));
  let library_path =
    Lean_paths.real_path_components ~realpath ~readlink library
  in
  let unit_outputs =
    List.map (( ^ ) output_prefix)
      [
        Lean_records.ext_lcnf;
        ".mli";
        Lean_records.ext_deps;
        Lean_records.ext_record;
        ".cmi";
        compilers.obj_ext;
        Config.ext_obj;
      ]
    (* The unit is not compiled from OxCaml source, so no [.cmt] file is
       written for it. *)
    @ (if !Clflags.binary_annotations then [ output_prefix ^ ".cmti" ] else [])
    @ if !Clflags.keep_asm_file then [ output_prefix ^ ".s" ] else []
  in
  let module_outputs =
    List.map (( ^ ) module_path)
      (Lean_paths.ext_olean :: Lean_paths.module_extensions)
  in
  List.iter
    (fun output ->
      if
        Lean_paths.is_below
          (Lean_paths.resolved_path ~realpath ~readlink output)
          ~dir:library_path
      then raise (Error (Output_in_library { file; output; library })))
    (unit_outputs @ module_outputs);
  (* The directories in which Lean, the exporter and the driver look for the
     user's modules that the module imports. A manifest names files. If Lean
     searched the directories of the load path, Lean and OxCaml could each
     use a different compilation of a module. With a manifest, the modules
     are therefore looked up in a directory of links, and in no other
     directory. The directory has a link for each name that the manifests
     list, to the file that the load path of OxCaml gives for that name. In
     that load path, a directory can come before a hidden entry of a
     manifest, so the file is not always the one that the manifest names
     (see [Lean_manifest]). *)
  let with_manifest = Lean_manifest.given () in
  let known =
    if with_manifest then
      [
        Lean_manifest.directory ~symlink ~file ~components ~output_prefix
          ~obj_ext:compilers.obj_ext;
      ]
    else output_dir :: Lean_paths.include_directories ()
  in
  List.iter
    (fun dir ->
      if String.contains dir ':' then
        raise (Error (Colon_in_search_path { file; dir })))
    known;
  let search = known @ [ library ] in
  (* A directory of [known] can be the library, given with -I. With a
     manifest, an error names the listed file and not the link to it. *)
  let real dir = Option.value (realpath dir) ~default:dir in
  let is_library dir = String.equal (real dir) (real library) in
  (* Lean takes all the modules of a root from the first directory of its
     search path that has the root, and searches its toolchain last. A
     directory of [known] that has a root of the toolchain would hide the
     modules of the toolchain from Lean, or give Lean another build of them
     than the one from which the units of the library were compiled. No
     module of the user has such a root (see
     [Lean_paths.check_module_name]). *)
  List.iter
    (fun dir ->
      if not (is_library dir) then
        List.iter
          (fun root ->
            if Lean_paths.has_root ~dir root then
              let dir = if with_manifest then None else Some dir in
              raise (Error (Toolchain_root_in_search_path { file; dir; root })))
          Lean_paths.toolchain_roots)
    known;
  (* The search path of Lean, for the elaboration and for the exporter. The
     modules that the exporter imports are compiled in the library. A
     directory of [known] can contain a directory or a file named after one
     of their roots: the directory of the sources of the exporter does, when
     it is given with -I or is the directory of the output. Lean would look
     in that directory, and not in the library, for the compiled modules of
     the exporter. The search path of Lean then starts with a directory that
     only contains those modules of the library. No directory of [known] is
     left out: Lean, the driver and OxCaml must find the modules of the user
     in the same directories. No module that the driver compiles has one of
     these roots (see [Lean_paths.check_module_name]). *)
  let lean_path =
    if
      List.exists
        (fun dir -> Lean_command.has_exporter_root dir && not (is_library dir))
        known
    then Lean_command.exporter_modules_directory ~symlink ~library :: search
    else search
  in
  List.iter Lean_paths.add_include_directory
    (library :: (if with_manifest then [] else [ output_dir ]));
  Lean_paths.add_runtime_directories ();
  (* The files that Lean writes for a file under [module] are outputs only
     with -lean-module. Without that option, an existing file of this kind is
     not touched. It may belong to the user, or have been left by a
     compilation of the file when the file was under [module], in which case
     an importing module would read it. A symbolic link is such a file, also
     where its target does not exist: Lean would replace the link, and the
     target can come to exist while the command runs. *)
  let olean = module_path ^ Lean_paths.ext_olean in
  let module_files =
    List.map (( ^ ) module_path) Lean_paths.module_extensions
  in
  (* [Sys.file_exists] follows links. *)
  let is_present path =
    Sys.file_exists path || Option.is_some (readlink path)
  in
  (if not !Oxcaml_flags.Lean.module_system then
     match List.filter is_present module_files with
     | [] -> ()
     | there -> raise (Error (Module_files_exist { file; files = there })));
  (* Existing outputs are removed before anything is written, so that each
     output is a new file. Nothing is written through an existing name, which
     could for example be a hard link to a file of the library, or a link to
     a file that does not exist yet. *)
  List.iter
    (fun file -> if is_present file then Sys.remove file)
    (unit_outputs
    @ (olean :: (if !Oxcaml_flags.Lean.module_system then module_files else []))
    );
  let record = output_prefix ^ Lean_records.ext_record in
  Lean_records.clear_record record;
  Compmisc.make_directory (Filename.dirname olean);
  let shown path =
    if with_manifest then Option.value (readlink path) ~default:path else path
  in
  (* The files of the modules that the file imports must not change while
     the command runs: Lean reads them now, and the exporter, the driver and
     OxCaml read them later. The [.lean-deps] files are therefore digested
     before Lean runs (see [Lean_records.check_imported_units]). *)
  let stamps = Lean_records.dependency_stamps ~search ~is_library in
  elaborate ~file ~components ~path:lean_path ~root ~olean module_files;
  (* The outputs of the command must be determined by its command line. A
     file under [module] makes Lean write more files, so -lean-module states
     whether the file is under [module], and this is checked here. A
     compilation in which Lean wrote only some of these files is rejected
     with or without the option. *)
  let is_module = wrote_module_files ~file ~olean module_files in
  if is_module && not !Oxcaml_flags.Lean.module_system then (
    (* These files did not exist before Lean wrote them. *)
    List.iter Sys.remove module_files;
    raise (Error (Undeclared_module { file; files = module_files })))
  else if !Oxcaml_flags.Lean.module_system && not is_module then
    raise (Error (Not_a_module { file; files = module_files }));
  (* The record of the files of the unit has the digests of the files that
     this command wrote. Another command that compiles the same module could
     replace them, so each digest is taken when the file is written. *)
  let written = Lean_records.module_digests ~components ~output_prefix in
  let exported = Lean_paths.temporary unit in
  let export_what = Lean_command.exporting ~file components in
  (* The exporter imports the module by name. It checks that the file that
     Lean finds under that name is [olean], which Lean has just written. *)
  Lean_command.run_exporter ~what:export_what ~path:lean_path ~export
    ([
       "--only";
       exported ^ Lean_records.ext_lcnf;
       "--olean";
       olean;
       "--library";
       library;
     ]
    @ List.concat_map (fun dir -> [ "--known"; dir ]) known
    @ [ String.concat "." components ]);
  let main = Lean_records.read_main (exported ^ Lean_records.ext_main) in
  (* The interface is rendered beside the files that the exporter wrote for
     this command alone, from the description among them, and is copied with
     them. OxCaml compiles the copy, which another command could replace, so
     the digest of the interface is kept with that of the [.lcnf] file. *)
  ignore
    (Lean_command.read_made ~what:export_what (exported ^ Lean_records.ext_deps)
      : string list);
  write_interface ~search ~unit ~source_prefix:exported;
  List.iter
    (fun extension ->
      ignore
        (Lean_command.read_made ~what:export_what (exported ^ extension)
          : string list);
      In_channel.with_open_bin (exported ^ extension) (fun source ->
          Out_channel.with_open_bin (output_prefix ^ extension) (fun target ->
              Misc.copy_file source target)))
    [ Lean_records.ext_lcnf; ".mli"; Lean_records.ext_deps ];
  let written =
    written
    @ List.map
        (fun extension ->
          (extension, Lean_records.digest (exported ^ extension)))
        [ Lean_records.ext_lcnf; ".mli" ]
  in
  let loaded_file = exported ^ Lean_records.ext_loaded in
  let loaded = Lean_command.read_made ~what:export_what loaded_file in
  let needed, inputs =
    Lean_records.check_imported_units ~file ~search ~is_library
      ~obj_ext:compilers.obj_ext ~shown ~stamps ~loaded unit
  in
  check_library_units ~file ~dir:library
    (needed_library_units ~search ~library ~is_library unit);
  (* The record of the unit is written last. It identifies the compilation by
     the [.lean-deps] file, which must therefore have its record of files.
     Before anything is recorded, the files of the imported modules are
     compared with what the command read. *)
  finish_unit compilers ~file ~search ~source_prefix:output_prefix
    ~output_prefix ~record
    ~compilation:(fun () ->
      Lean_records.check_unchanged ~file ~shown inputs;
      let compilation =
        Lean_records.record_files ~file ~components ~output_prefix
          ~obj_ext:compilers.obj_ext
          ~exported_deps:(exported ^ Lean_records.ext_deps)
          ~written ~needed
      in
      Lean_records.compilation_lines ~compilation needed)
    unit main

(* Requests that the driver cannot carry out for a Lean file are rejected
   before anything is run or written. *)
let check_supported file =
  if Oxcaml_flags.Flambda2.classic_mode_is_enabled () then
    raise (Error (Classic_mode file));
  (match Clflags.jsir_target () with
  | Some target ->
      raise
        (Error
           (Jsir_target
              { file; program = Clflags.Jsir_target.program_name target }))
  | None -> ());
  if !Clflags.print_types then raise (Error (Print_types file));
  (* A generated interface declares a type with a field that Lean stores
     unboxed as a type with a field of type [int#], [float#], [float32_u],
     [int64_u] or [nativeint_u], and OxCaml requires the language extension
     [layouts] for such a declaration. The types [float32] and [float32_u]
     are only in scope with [small_numbers]. Whether an interface has one of
     these depends on the module and on the units of Lean's libraries that it
     needs, so the command is rejected whatever the module contains.

     The types of an extension are in the initial environment of OxCaml only
     if the extension is enabled when that environment is first used, which
     is once for the command (see [Env.initial]). An extension therefore
     cannot be enabled for the generated files alone. *)
  List.iter
    (fun (enabled, extension, needed_for) ->
      let error = Disabled_extension { file; extension; needed_for } in
      if not enabled then raise (Error error))
    Language_extension.
      [
        ( is_at_least Layouts Stable,
          to_string Layouts,
          "a type with a field that is stored unboxed" );
        ( is_at_least Small_numbers Stable,
          to_string Small_numbers,
          "the types float32 and float32_u" );
      ];
  let has_parameters =
    match !Clflags.parameters with [] -> false | _ :: _ -> true
  in
  if
    !Clflags.as_parameter || has_parameters
    || Option.is_some !Clflags.as_argument_for
  then raise (Error (Parameters file));
  match !Clflags.stop_after with
  | Some pass ->
      raise
        (Error
           (Stop_after { file; pass = Clflags.Compiler_pass.to_string pass }))
  | None -> ()

(* The directories of -I as they were when the first Lean file of the command
   was compiled, and the directories added since by the compilations of Lean
   files of the command, the last added first (as in [Clflags.include_dirs]).
   The OxCaml files that follow a Lean file are compiled with both. *)
let given_include_dirs = ref None
let added_include_dirs = ref []

let compile_lean ~realpath ~readlink ~symlink compilers file =
  check_supported file;
  let root, components = Lean_paths.module_components file in
  let unit = Lean_paths.unit_of_components components in
  Lean_paths.check_module_name ~file ~unit components;
  let export = Lean_command.export_directory () in
  (* The output is named after the unit unless -o names it. OxCaml takes the
     unit of a file from the name of the file with its first letter in upper
     case, so the output can also be named with a lower-case first letter, as
     a build system that names object files as dune does names it. Every file
     of the unit that is written at the output prefix then has that name. *)
  let output_prefix = Compenv.output_prefix (root / (unit ^ ".lean")) in
  if
    not
      (String.equal
         (String.capitalize_ascii (Filename.basename output_prefix))
         unit)
  then
    raise
      (Error
         (Output_not_named_after_unit
            {
              file;
              name = String.concat "." components;
              unit;
              output = Filename.basename output_prefix;
            }));
  Lean_records.check_no_interface ~file ~components ~output_prefix;
  (* With -lean-library, a Lean file is compiled with the directories of -I
     and those added by its own compilation. The directories added for an
     earlier Lean file of the command are not used, since Lean and the
     exporter would then look for modules there. Without -lean-library, Lean
     only searches the Lean directory, and the directories added for the
     earlier Lean files are kept, so that OxCaml finds the units of those
     files (see [check_needed_units]). The OxCaml files that follow a Lean
     file are compiled with the directories of -I and all the added
     directories (the runtime, the Lean directory or library, and the
     directories of the Lean units compiled earlier), as described in
     lean/doc/LEAN-USER-GUIDE.md. *)
  let given =
    match !given_include_dirs with
    | Some given -> given
    | None ->
        given_include_dirs := Some !Clflags.include_dirs;
        !Clflags.include_dirs
  in
  (Clflags.include_dirs :=
     match !Oxcaml_flags.Lean.library with
     | None -> !added_include_dirs @ given
     | Some _ -> given);
  Misc.try_finally
    ~always:(fun () ->
      Lean_paths.add_include_directory (Filename.dirname output_prefix);
      let is_given (dir : Clflags.include_dir) =
        List.exists
          (fun (given : Clflags.include_dir) ->
            String.equal given.path dir.path)
          given
      in
      let is_added (dir : Clflags.include_dir) =
        List.exists
          (fun (added : Clflags.include_dir) ->
            String.equal added.path dir.path)
          !added_include_dirs
      in
      added_include_dirs :=
        List.filter
          (fun dir -> not (is_given dir || is_added dir))
          !Clflags.include_dirs
        @ !added_include_dirs;
      Clflags.include_dirs := !added_include_dirs @ given)
    (fun () ->
      try
        match !Oxcaml_flags.Lean.library with
        | None ->
            compile_with_cache ~realpath ~readlink compilers ~export ~file ~root
              ~components ~unit ~output_prefix
        | Some library ->
            compile_with_library ~realpath ~readlink ~symlink compilers ~library
              ~export ~file ~root ~components ~unit ~output_prefix
      with Sys_error message -> raise (Error (System_error { file; message })));
  Lean_paths.explicit (output_prefix ^ compilers.obj_ext)

(* The units of an export on which [unit] depends, directly or through other
   units. [units] is the list that [Lean_directory.read_units] returns, in
   which every dependency of a unit is itself listed. *)
let needed_units units unit =
  let dependencies = Hashtbl.of_seq (List.to_seq units) in
  let needed = Hashtbl.create 64 in
  let rec visit unit =
    List.iter
      (fun dependency ->
        if not (Hashtbl.mem needed dependency) then (
          Hashtbl.replace needed dependency ();
          visit dependency))
      (Hashtbl.find dependencies unit)
  in
  visit unit;
  List.filter (Hashtbl.mem needed) (List.map fst units)

(* The file that the load path gives for [name], under either name of a
   unit, if that file exists. A manifest can list a file that does not
   exist. *)
let find_in_load_path name =
  match Load_path.find_normalized name with
  | file when Sys.file_exists file -> Some file
  | (_ : string) | (exception Not_found) -> None

(* Compiles one unit of Lean's libraries from the files that
   -lean-export-library wrote for it, for -lean-library-unit. [file] is the
   [.lcnf] file of the unit in the export. The compiled files of the unit are
   written at the output prefix, with a record that identifies them and the
   files of the export from which they were compiled.

   The compiled interface and the [.cmx] file of every unit on which the unit
   depends, directly or through other units, must be in the load path. The
   compilation does not need all of them. It would succeed without a [.cmx]
   file, and inline less. The result would then depend on the files that are
   present, so they are all required.

   The unit is compiled as the command that makes a library in one process
   compiles it: as described for [with_options_of_library_units], and as a
   unit of Lean's libraries. *)
let compile_library_unit compilers file =
  check_supported file;
  if not (Filename.check_suffix file Lean_records.ext_lcnf) then
    raise (Error (Not_an_lcnf_file file));
  let exported = Filename.dirname file in
  let unit =
    Filename.chop_suffix (Filename.basename file) Lean_records.ext_lcnf
  in
  let units = Lean_directory.read_units exported in
  if not (List.mem_assoc unit units) then
    raise (Error (Not_a_unit_of_export { file; unit; exported }));
  let output_prefix = Compenv.output_prefix file in
  let output = Filename.basename output_prefix in
  if not (String.equal (String.capitalize_ascii output) unit) then
    raise (Error (Unit_output_name { file; unit; output }));
  (* A library has the files of an export, so the file can be in a library.
     Without -o, the outputs would then replace the compiled files of the
     library, which its archive would no longer match. *)
  let library = Filename.dirname output_prefix in
  if Lean_directory.is_library library then
    raise (Error (Output_in_library { file; output = output_prefix; library }));
  Lean_records.check_export_versions ~dir:exported
    ~export:(Lean_command.export_directory ())
    ~lean:false;
  try
    List.iter Lean_paths.add_include_directory
      (if Lean_manifest.given () then [] else [ Filename.dirname output_prefix ]);
    Lean_paths.add_runtime_directories ();
    Compmisc.init_path ();
    List.iter
      (fun needed ->
        List.iter
          (fun extension ->
            let missing = needed ^ extension in
            match find_in_load_path missing with
            | Some (_ : string) -> ()
            | None ->
                raise
                  (Error (Unit_not_compiled { file; unit = needed; missing })))
          [ ".cmi"; compilers.obj_ext ])
      (needed_units units unit);
    let record = output_prefix ^ Lean_records.ext_unit_record in
    Lean_records.clear_record record;
    with_options_of_library_units (fun () ->
        compile_unit compilers ~search:[ exported ] ~library_unit:true
          ~source_prefix:(exported / unit) ~output_prefix unit);
    let cmx = output_prefix ^ compilers.obj_ext in
    Lean_paths.write_lines record
      (Lean_records.unit_record ~exported ~cmi:(output_prefix ^ ".cmi") ~cmx
         ~object_file:(output_prefix ^ Config.ext_obj)
         unit);
    cmx
  with Sys_error message -> raise (Error (System_error { file; message }))

(* Fails for [input], a Lean file or an option that runs Lean, unless
   -experimental-lean is given. *)
let require_enabled input =
  if not (Lean_link.enabled ()) then raise (Error (Not_enabled input))

let compile ~realpath ~readlink ~symlink compilers file =
  require_enabled file;
  if !Oxcaml_flags.Lean.library_unit then compile_library_unit compilers file
  else if Filename.check_suffix file Lean_records.ext_lcnf then (
    let output_prefix = Compenv.output_prefix file in
    compilers.lcnf_implementation ~required_units:[] ~library_unit:false
      ~source_file:file ~output_prefix;
    output_prefix ^ compilers.obj_ext)
  else compile_lean ~realpath ~readlink ~symlink compilers file

(* The checks of a command that makes a library, or the export of a library,
   in [dir]. [option] is the option that names [dir]. *)
let check_new_library ~option dir =
  if
    Sys.file_exists dir
    && not (Sys.is_directory dir && Array.length (Sys.readdir dir) = 0)
  then raise (Error (Library_not_empty { option; dir }));
  check_supported (option ^ " " ^ dir);
  Lean_paths.check_no_colon ~what:"The Lean library" dir

(* Exports into [dir] the modules of -lean-modules and those that they
   import, and returns their units in the order of the exporter. The file
   that lists the units is written last. *)
let export_library ~option dir =
  let modules =
    match !Oxcaml_flags.Lean.modules with
    | [] -> raise (Error (Library_without_modules { option; dir }))
    | modules -> modules
  in
  check_new_library ~option dir;
  Lean_paths.check_no_manifest (option ^ " " ^ dir);
  let export = Lean_command.export_directory () in
  Lean_directory.claim_directory dir;
  Lean_records.check_versions ~dir ~export ~record:true;
  Lean_command.compile_exporter_modules ~dir ~export;
  let export_what =
    Printf.sprintf "the export of the modules of the library %s from Lean" dir
  in
  (* The command has compiled none of these modules. They are those that
     Lean finds under these names in its own libraries: [dir] was empty, and
     now only has the modules of the exporter. If -lean-modules names a
     module of the exporter, Lean finds the module that the command has just
     compiled into [dir], and its unit is made from that file. *)
  Lean_command.run_exporter ~what:export_what ~path:[ dir ] ~export
    ("--closure" :: dir :: "--imports" :: modules);
  let units = Lean_command.read_made ~what:export_what (dir / "ORDER") in
  List.iter
    (fun unit ->
      write_interface ~search:[ dir ] ~unit ~source_prefix:(dir / unit))
    units;
  Lean_directory.write_units ~dir units;
  units

let make_library compilers dir =
  let units = export_library ~option:"-lean-make-library" dir in
  Lean_paths.add_include_directory dir;
  Lean_paths.add_runtime_directories ();
  compile_library_units compilers ~dir units;
  Lean_directory.mark_complete dir

(* The compiled files of the unit [unit] of the export [exported], each with
   its extension. The files and the record of the unit are found in the load
   path, under either name of the unit. The record must show that they are
   the files that -lean-library-unit wrote for the unit of this export. *)
let compiled_unit_files compilers ~exported unit =
  let find extension =
    let missing = unit ^ extension in
    match find_in_load_path missing with
    | Some file -> file
    | None -> raise (Error (Missing_unit_file { exported; unit; missing }))
  in
  let record = find Lean_records.ext_unit_record in
  let cmi = find ".cmi" in
  let cmx = find compilers.obj_ext in
  let object_file = find Config.ext_obj in
  let expected =
    Lean_records.unit_record ~exported ~cmi ~cmx ~object_file unit
  in
  match (Lean_paths.read_lines record, expected) with
  | [], _ -> raise (Error (Unfinished_unit { unit; record }))
  | found, _ when List.equal String.equal found expected ->
      [ (".cmi", cmi); (compilers.obj_ext, cmx); (Config.ext_obj, object_file) ]
  | source :: _, expected_source :: _
    when not (String.equal source expected_source) ->
      raise (Error (Unit_of_another_export { exported; unit; record }))
  | _ :: _, _ ->
      raise
        (Error (Stale_unit { unit; record; files = [ cmi; cmx; object_file ] }))

(* Fails unless the compiled units of an export were compiled against each
   other. [compiled] is a list of each unit with the files that
   [compiled_unit_files] returns for it. A [.cmx] file records the digest of
   the interface and of the [.cmx] file of each unit that its compilation
   read. A unit that is compiled again with other options, after a unit that
   depends on it, has another [.cmx] file, and the archiver would reject the
   two files once they are in the library. *)
let check_compiled_together compilers compiled =
  let name import = Compilation_unit.Name.to_string (Import_info.name import) in
  let digest_of imports unit =
    Option.bind
      (List.find_opt (fun import -> String.equal (name import) unit) imports)
      Import_info.crc
  in
  let units =
    List.map
      (fun (unit, files) ->
        let file = List.assoc compilers.obj_ext files in
        let (info : Cmx_format.unit_infos), digest =
          Compilenv.read_unit_info file
        in
        (unit, file, info, digest))
      compiled
  in
  (* For each unit, its [.cmx] file, the digest of its interface, which the
     unit itself imports, and the digest of the [.cmx] file. *)
  let digests = Hashtbl.create 64 in
  List.iter
    (fun (unit, file, (info : Cmx_format.unit_infos), digest) ->
      Hashtbl.replace digests unit
        (file, digest_of info.ui_imports_cmi unit, Some digest))
    units;
  List.iter
    (fun (unit, file, (info : Cmx_format.unit_infos), _) ->
      let check imports digest_of_dependency =
        List.iter
          (fun import ->
            let dependency = name import in
            match
              (Hashtbl.find_opt digests dependency, Import_info.crc import)
            with
            | Some ((other_file, _, _) as found), Some recorded
              when not (String.equal dependency unit) -> (
                match digest_of_dependency found with
                | Some digest when not (String.equal digest recorded) ->
                    raise
                      (Error
                         (Not_compiled_together
                            { unit; file; dependency; other_file }))
                | Some _ | None -> ())
            | Some _, (Some _ | None) | None, (Some _ | None) -> ())
          imports
      in
      check info.ui_imports_cmi (fun (_, interface, _) -> interface);
      check info.ui_imports_cmx (fun (_, _, implementation) -> implementation))
    units

let make_library_from_export compilers ~exported dir =
  let option = "-lean-make-library" in
  check_new_library ~option dir;
  let units = List.map fst (Lean_directory.read_units exported) in
  Lean_records.check_export_versions ~dir:exported
    ~export:(Lean_command.export_directory ())
    ~lean:true;
  try
    (* The record of each unit, and the versions of the units against which
       each unit was compiled, are checked before anything is written. *)
    Compmisc.init_path ();
    let compiled =
      List.map
        (fun unit -> (unit, compiled_unit_files compilers ~exported unit))
        units
    in
    check_compiled_together compilers compiled;
    Lean_directory.claim_directory dir;
    Lean_directory.copy_export ~exported ~dir units;
    List.iter
      (fun (unit, files) ->
        List.iter
          (fun (extension, file) ->
            Lean_paths.copy_file file ((dir / unit) ^ extension))
          files)
      compiled;
    (* Every unit has its compiled files, so this only records the units and
       creates the archive. *)
    compile_library_units compilers ~dir units;
    Lean_directory.mark_complete dir
  with Sys_error message ->
    raise (Error (System_error { file = option ^ " " ^ dir; message }))

let print_dependencies inputs =
  (match inputs with [] -> raise (Error No_files_for_deps) | _ :: _ -> ());
  let files =
    List.map
      (fun ({ name = file; is_lean } : Compenv.input_file) ->
        if not (Filename.check_suffix file ".lean") then
          raise (Error (Not_a_lean_file file));
        if not is_lean then raise (Error (Oxcaml_file_for_deps file));
        if not (Sys.file_exists file) then raise (Error (Missing_file file));
        ignore (Lean_paths.module_components file : string * string list);
        file)
      inputs
  in
  Lean_command.print_imports files

let check_flags ~(inputs : Compenv.input_file list) =
  let given flag = function Some (_ : string) -> [ flag ] | None -> [] in
  let fail_with_others flag ~why others =
    match others with
    | [] -> ()
    | other :: _ -> raise (Error (Incompatible_options { flag; other; why }))
  in
  let flag name set = if set then [ name ] else [] in
  let other_modes =
    given "-lean-dir" !Oxcaml_flags.Lean.dir
    @ given "-lean-library" !Oxcaml_flags.Lean.library
    @ flag "-lean-deps" !Oxcaml_flags.Lean.deps
  in
  let only_makes option ~why =
    fail_with_others option ~why
      (other_modes @ flag "-lean-library-unit" !Oxcaml_flags.Lean.library_unit);
    match inputs with
    | [] -> ()
    | _ :: _ ->
        let inputs =
          List.map (fun (input : Compenv.input_file) -> input.name) inputs
        in
        raise (Error (Files_with_make_library { option; inputs }))
  in
  (match
     (!Oxcaml_flags.Lean.make_library, !Oxcaml_flags.Lean.export_library)
   with
  | Some _, Some _ ->
      fail_with_others "-lean-make-library"
        ~why:
          "the first builds a Lean library, and the second only exports its \
           units"
        [ "-lean-export-library" ]
  | Some _, None ->
      only_makes "-lean-make-library" ~why:"it only builds a Lean library"
  | None, Some _ ->
      only_makes "-lean-export-library"
        ~why:"it only exports the units of a Lean library"
  | None, None -> (
      match !Oxcaml_flags.Lean.modules with
      | [] -> ()
      | _ :: _ -> raise (Error Modules_without_library)));
  (match !Oxcaml_flags.Lean.from_export with
  | None -> ()
  | Some _ -> (
      if Option.is_none !Oxcaml_flags.Lean.make_library then
        raise (Error From_export_without_make_library);
      match !Oxcaml_flags.Lean.modules with
      | [] -> ()
      | _ :: _ -> raise (Error Modules_with_from_export)));
  if !Oxcaml_flags.Lean.library_unit then (
    fail_with_others "-lean-library-unit"
      ~why:"it compiles a unit of an export, which needs neither" other_modes;
    if not !Clflags.compile_only then
      raise (Error Library_unit_without_compile_only));
  fail_with_others "-lean-library"
    ~why:
      "they are alternative ways of compiling Lean files, against a library \
       built beforehand or with a Lean directory used as a cache. Give only \
       one"
    (match !Oxcaml_flags.Lean.library with
    | Some _ -> given "-lean-dir" !Oxcaml_flags.Lean.dir
    | None -> []);
  if
    !Oxcaml_flags.Lean.module_system
    && Option.is_none !Oxcaml_flags.Lean.library
  then raise (Error Module_without_library);
  (* The arguments of -leanopt are passed to Lean only when it elaborates a
     .lean file of the command. A command without such a file is therefore
     not rejected for them. [Lean_command.elaborate] makes the same check
     when it passes them. This one rejects the command before any file is
     compiled. *)
  if
    List.exists
      (fun ({ name; is_lean } : Compenv.input_file) ->
        is_lean && Filename.check_suffix name ".lean")
      inputs
  then ignore (Lean_command.lean_options () : string list);
  (* Whether the command links a program, as the driver decides once it has
     compiled the files. *)
  let linking =
    not
      (!Clflags.compile_only || !Clflags.print_types || !Clflags.make_archive
     || !Clflags.make_package || !Clflags.instantiate || !Clflags.functorize
     || !Clflags.shared || !Oxcaml_flags.Lean.deps
      || Option.is_some !Oxcaml_flags.Lean.make_library
      || Option.is_some !Oxcaml_flags.Lean.export_library
      ||
      match !Clflags.stop_after with
      | Some pass -> Clflags.Compiler_pass.is_compilation_pass pass
      | None -> false)
  in
  match !Oxcaml_flags.Lean.task_fibers with
  | Set (_ : bool) when not linking -> raise (Error Task_fibers_without_link)
  | Set _ | Default -> ()

let start ~realpath ~readlink ~symlink compilers =
  Compenv.compile_lean_file :=
    Some (compile ~realpath ~readlink ~symlink compilers);
  let inputs = Compenv.input_files () in
  if !Oxcaml_flags.Lean.deps then require_enabled "-lean-deps";
  if Option.is_some !Oxcaml_flags.Lean.export_library then
    require_enabled "-lean-export-library";
  if Option.is_some !Oxcaml_flags.Lean.make_library then
    require_enabled "-lean-make-library";
  check_flags ~inputs;
  if !Oxcaml_flags.Lean.deps then (
    print_dependencies inputs;
    raise (Compenv.Exit_with_status 0));
  (match !Oxcaml_flags.Lean.export_library with
  | None -> ()
  | Some dir ->
      ignore (export_library ~option:"-lean-export-library" dir : string list);
      raise (Compenv.Exit_with_status 0));
  match !Oxcaml_flags.Lean.make_library with
  | None -> ()
  | Some dir ->
      (match !Oxcaml_flags.Lean.from_export with
      | None -> make_library compilers dir
      | Some exported -> make_library_from_export compilers ~exported dir);
      raise (Compenv.Exit_with_status 0)

let link_inputs ~realpath ~readlink compilers objects =
  let compile_entry_point ~source_file ~output_prefix =
    with_options_of_generated_files (fun () ->
        Warnings.without_warnings (fun () ->
            compilers.implementation ~source_file ~output_prefix))
  in
  Lean_link.link_inputs ~realpath ~readlink ~compile_entry_point
    ~obj_ext:compilers.obj_ext ~lib_ext:compilers.lib_ext objects

let report_error_doc ppf = function
  | Not_enabled input ->
      Format_doc.fprintf ppf
        "%s: support for Lean is experimental, and requires -experimental-lean."
        input
  | Needed_unit_not_found { file; unit; cmx } ->
      Format_doc.fprintf ppf
        "%s: the module needs the Lean module of unit %s, and %s is in none of \
         the directories that OxCaml searches. Add -I DIR for the directory of \
         %s, or compile that module first."
        file unit cmx cmx
  | Needed_unit_unfinished { file; unit; record } ->
      Format_doc.fprintf ppf
        "%s: the module needs the Lean module of unit %s, whose last \
         compilation did not finish (%s is empty). Compile that module again \
         first."
        file unit record
  | Needed_unit_stale { file; unit; found; record; name } ->
      Format_doc.fprintf ppf
        "%s: the module needs the Lean module of unit %s, and %s, which OxCaml \
         finds in its search path, is not the file produced by the last \
         compilation of that module (recorded in %s). Compile that module \
         again, remove %s, or name the directory of its %s first with -I. The \
         current directory is searched before the directories of -I, unless \
         -nocwd is given."
        file unit found record found name
  | Foreign_library_unit { file; unit; found; expected } ->
      Format_doc.fprintf ppf
        "%s: the module needs the unit %s of Lean's libraries, and %s, which \
         OxCaml finds in its search path, is neither %s nor a copy of it. \
         OxCaml would take the types of the unit from that file. Remove %s, or \
         do not search its directory. The current directory is searched unless \
         -nocwd is given."
        file unit found expected found
  | Parent_in_output { file; output } ->
      Format_doc.fprintf ppf
        "%s: the output %s has a .. component, which is not allowed with \
         -lean-library (a link before it could lead into the library): name \
         the output without .."
        file output
  | Output_in_library { file; output; library } ->
      Format_doc.fprintf ppf
        "%s: the output %s would be in the Lean library %s, which is never \
         changed once complete: write it elsewhere."
        file output library
  | Colon_in_search_path { file; dir } ->
      Format_doc.fprintf ppf
        "%s: the directory %s, searched for compiled modules, has a colon in \
         its name, which LEAN_PATH cannot hold: Lean would search other \
         directories than OxCaml. Rename it, or name it through a link."
        file dir
  | Toolchain_root_in_search_path { file; dir = Some dir; root } ->
      Format_doc.fprintf ppf
        "%s: the directory %s, which is searched for Lean modules, has a \
         directory or an .olean file named %s. Lean would look there, and not \
         in its own toolchain, for the modules of the toolchain whose names \
         start with %s. Rename it, or do not search that directory: the \
         current directory is searched unless -nocwd is given."
        file dir root root
  | Toolchain_root_in_search_path { file; dir = None; root } ->
      Format_doc.fprintf ppf
        "%s: a manifest lists the .olean file of a module whose name starts \
         with %s. Lean would look among the files that the manifests list, and \
         not in its own toolchain, for the modules of the toolchain whose \
         names start with %s. Remove the entry."
        file root root
  | Module_files_exist { file; files } ->
      Format_doc.fprintf ppf
        "%s: %s already %s. Lean writes such files for a file that starts with \
         module (Lean's module system), and reads them when another module \
         imports that module. Without -lean-module, they are not outputs of \
         this command, so they are not replaced. If they were left by an \
         earlier compilation, remove them. If %s starts with module, give \
         -lean-module."
        file (String.concat ", " files)
        (match files with [ _ ] -> "exists" | _ -> "exist")
        file
  | Undeclared_module { file; files } ->
      Format_doc.fprintf ppf
        "%s starts with module (Lean's module system), so Lean also wrote %s, \
         which are needed by any module that imports it. Give -lean-module, \
         which declares these files as outputs of the command."
        file (String.concat ", " files)
  | Not_a_module { file; files } ->
      Format_doc.fprintf ppf
        "%s: -lean-module is given, but the file does not start with module \
         (Lean's module system), and Lean wrote none of %s: remove \
         -lean-module."
        file (String.concat ", " files)
  | Incomplete_module_files { file; written; missing } ->
      Format_doc.fprintf ppf
        "%s starts with module (Lean's module system), and Lean wrote %s but \
         not %s. A module that imports this one would read these files without \
         the others, so the file is not compiled, and the files that Lean \
         wrote for it are removed. Lean does not write the .ir files when its \
         option compiler.postponeCompile is true at the end of the file: check \
         that neither the file nor an option of -leanopt sets it."
        file
        (String.concat ", " written)
        (String.concat ", " missing)
  | Classic_mode file ->
      Format_doc.fprintf ppf
        "%s: Lean files cannot be compiled in classic mode (-Oclassic): use \
         the normal Flambda 2 mode, as with -O3."
        file
  | Jsir_target { file; program } ->
      Format_doc.fprintf ppf
        "%s: %s cannot compile Lean files: use ocamlopt for native code, in \
         the normal Flambda 2 mode."
        file program
  | Disabled_extension { file; extension; needed_for } ->
      Format_doc.fprintf ppf
        "%s: the interface that ocamlopt generates for a Lean module, or for a \
         unit of Lean's libraries that the module needs, can have %s, for \
         which OxCaml requires the language extension %s. The options of the \
         command disable that extension (-no-extension or \
         -extension-universe), and they apply to every file of a command: \
         compile the Lean file with a command that leaves %s enabled."
        file needed_for extension extension
  | Print_types file ->
      Format_doc.fprintf ppf
        "%s: -i is not supported for Lean files: the interface of a Lean \
         module is generated from it, as UNIT.mli in the Lean directory or \
         beside the output with -lean-library."
        file
  | Parameters file ->
      Format_doc.fprintf ppf
        "%s: -as-parameter, -parameter and -as-argument-for are not supported \
         for Lean files: the unit of a Lean module is neither a parameter nor \
         an argument, and has no parameters."
        file
  | Stop_after { file; pass } ->
      Format_doc.fprintf ppf
        "%s: -stop-after %s is not supported for Lean files, which are always \
         compiled to the end."
        file pass
  | Output_not_named_after_unit { file; name; unit; output } ->
      Format_doc.fprintf ppf
        "%s: the output of the Lean module %s must be named after its unit %s \
         (with -o %s.cmx or -o %s.cmx, or no -o), not %s: the unit of a file \
         is named after its output, and the files that the exporter makes for \
         the module are named after the unit."
        file name unit unit
        (String.uncapitalize_ascii unit)
        output
  | System_error { file; message } ->
      Format_doc.fprintf ppf "%s: %s" file message
  | Library_without_modules { option; dir } ->
      Format_doc.fprintf ppf
        "%s %s: name the modules of the library with -lean-modules M1,M2,..."
        option dir
  | Library_not_empty { option; dir } ->
      Format_doc.fprintf ppf
        "%s %s: %s exists and is not an empty directory. A library is made \
         once, into a directory that does not exist yet or is empty: remove it \
         first."
        option dir dir
  | Not_an_lcnf_file file ->
      Format_doc.fprintf ppf
        "%s: -lean-library-unit compiles the .lcnf file of a unit of an \
         export, as written by -lean-export-library: give that file, and \
         compile other files in a separate command."
        file
  | Not_a_unit_of_export { file; unit; exported } ->
      Format_doc.fprintf ppf
        "%s: %s is not a unit of the export %s (see %s/UNITS). \
         -lean-library-unit compiles the file UNIT.lcnf of a unit that \
         -lean-export-library wrote."
        file unit exported exported
  | Unit_output_name { file; unit; output } ->
      Format_doc.fprintf ppf
        "%s: the output of the unit %s must be named after it (with -o %s.cmx \
         or -o %s.cmx), not %s: the unit of a file is named after its output."
        file unit unit
        (String.uncapitalize_ascii unit)
        output
  | Unit_not_compiled { file; unit; missing } ->
      Format_doc.fprintf ppf
        "%s: the unit depends on the unit %s, and %s is in none of the \
         directories that OxCaml searches, nor listed by a manifest as a file \
         that exists. Compile %s.lcnf first, and name the directory of its \
         output with -I."
        file unit missing unit
  | Library_unit_without_compile_only ->
      Format_doc.fprintf ppf
        "-lean-library-unit compiles one unit of a Lean library, which is not \
         a program: give -c."
  | Missing_unit_file { exported; unit; missing } ->
      Format_doc.fprintf ppf
        "The unit %s of the export %s is not compiled: %s is in none of the \
         directories that OxCaml searches, nor listed by a manifest as a file \
         that exists. Compile %s/%s.lcnf with -lean-library-unit, and name the \
         directory of its output with -I."
        unit exported missing exported unit
  | Unfinished_unit { unit; record } ->
      Format_doc.fprintf ppf
        "The last compilation of the unit %s did not finish (%s is empty): \
         compile the unit again."
        unit record
  | Unit_of_another_export { exported; unit; record } ->
      Format_doc.fprintf ppf
        "The unit %s was not compiled from the export %s: its record %s \
         identifies other files, or another compiler. A library is made from \
         the units of one export: compile %s/%s.lcnf with -lean-library-unit."
        unit exported record exported unit
  | Stale_unit { unit; record; files } ->
      Format_doc.fprintf ppf
        "The files %s of the unit %s are not the files that its compilation \
         wrote, according to its record %s: compile the unit again."
        (String.concat ", " files) unit record
  | Not_compiled_together { unit; file; dependency; other_file } ->
      Format_doc.fprintf ppf
        "The unit %s (%s) was compiled against a version of the unit %s other \
         than %s. A unit is compiled after the units on which it depends: \
         compile %s again."
        unit file dependency other_file unit
  | From_export_without_make_library ->
      Format_doc.fprintf ppf
        "-lean-from-export only applies with -lean-make-library, which then \
         builds the library from the compiled units of that export."
  | Modules_with_from_export ->
      Format_doc.fprintf ppf
        "-lean-modules cannot be given with -lean-from-export: the modules of \
         the library are those of the export."
  | No_files_for_deps ->
      Format_doc.fprintf ppf
        "-lean-deps prints the imports of .lean files: give at least one."
  | Not_a_lean_file file ->
      Format_doc.fprintf ppf
        "-lean-deps prints the imports of .lean files only: %s is not one." file
  | Oxcaml_file_for_deps file ->
      Format_doc.fprintf ppf
        "-lean-deps prints the imports of .lean files only: %s is given as an \
         OxCaml file, with -impl, -intf or -intf-suffix."
        file
  | Missing_file file ->
      Format_doc.fprintf ppf "-lean-deps: the file %s does not exist." file
  | Incompatible_options { flag; other; why } ->
      Format_doc.fprintf ppf "%s cannot be given with %s: %s." flag other why
  | Files_with_make_library { option; inputs } ->
      Format_doc.fprintf ppf
        "%s compiles no file given on the command line: give the files %s in a \
         separate command."
        option (String.concat " " inputs)
  | Modules_without_library ->
      Format_doc.fprintf ppf
        "-lean-modules only applies with -lean-make-library or \
         -lean-export-library, which build or export a library of those \
         modules."
  | Module_without_library ->
      Format_doc.fprintf ppf
        "-lean-module only applies with -lean-library, where the outputs of a \
         command are determined by its command line. Without -lean-library, \
         the files that Lean writes for a module go into the Lean directory."
  | Task_fibers_without_link ->
      Format_doc.fprintf ppf
        "-lean-task-fibers and -no-lean-task-fibers only apply when a program \
         is linked"

let () =
  Location.register_error_of_exn (function
    | Error err -> Some (Location.error_of_printer report_error_doc err)
    | _ -> None)

let report_error = Format_doc.compat report_error_doc
