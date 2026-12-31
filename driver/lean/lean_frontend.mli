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

(** Compilation of Lean source files passed to the driver.

    A file [Foo.lean] is elaborated by Lean, and its code, once compiled to LCNF
    by Lean's own compiler, is exported with a description of its interface (see
    [lean/tools]). The driver writes the interface from the description (see
    {!Lean_interface}). The interface and the code are compiled as the unit
    [Foo]. The modules of Lean's libraries used by the file are compiled in the
    same way, unless they have been compiled already. They are placed in the
    directory given by [-lean-dir], which also contains an archive of them to
    link against. With [-lean-library], these modules are instead taken from a
    library built beforehand by [-lean-make-library]. Nothing is then written
    except the outputs of the module, as a build system requires. *)

(** The errors of the compilation of a Lean file, of the commands that make or
    export a Lean library, and of the Lean options of a command. [file] is a
    file that the command is given, or the option that names a new library
    followed by its directory, unless the comment of the constructor says
    otherwise. The string of a constructor with one string is [file]. *)
type error =
  | Not_enabled of string
      (** The string is a Lean file, or one of the options [-lean-deps],
          [-lean-export-library] and [-lean-make-library], and
          [-experimental-lean] is not given. *)
  | Needed_unit_not_found of { file : string; unit : string; cmx : string }
      (** The module of [file] needs the Lean module of [unit], and the load
          path does not have [cmx], the [.cmx] file of that unit. *)
  | Needed_unit_unfinished of { file : string; unit : string; record : string }
      (** The last compilation of the Lean module of [unit], which the module of
          [file] needs, did not finish: its record [record] is empty. *)
  | Needed_unit_stale of {
      file : string;
      unit : string;
      found : string;
      record : string;
      name : string;
    }
      (** [found], the file that the load path has for [name], is not the file
          that [record] records for the last compilation of the Lean module of
          [unit], which the module of [file] needs. [name] is the name of the
          [.cmx] file or of the [.cmi] file of the unit. *)
  | Foreign_library_unit of {
      file : string;
      unit : string;
      found : string;
      expected : string;
    }
      (** The module of [file] needs the unit [unit] of Lean's libraries, and
          [found], the [.cmi] file that the load path has for it, is neither
          [expected], the file of the unit in the Lean directory or library, nor
          a copy of it. *)
  | Parent_in_output of { file : string; output : string }
      (** With [-lean-library], the output prefix [output] has a component [..].
      *)
  | Output_in_library of { file : string; output : string; library : string }
      (** The output [output] would be in the Lean library [library], which is
          never changed. *)
  | Colon_in_search_path of { file : string; dir : string }
      (** With [-lean-library], the directory [dir], which is searched for the
          user's modules, has a colon in its name. *)
  | Toolchain_root_in_search_path of {
      file : string;
      dir : string option;
      root : string;
    }
      (** The directory [dir], which is searched for the user's modules with
          [-lean-library], has a directory or an [.olean] file named [root], the
          first component of the names of modules of the Lean toolchain. Without
          [dir], the directory is that of the links to the files that the
          manifests list. *)
  | Module_files_exist of { file : string; files : string list }
      (** With [-lean-library] and without [-lean-module], the files [files]
          exist. Lean writes files of these names for a file that starts with
          [module]. *)
  | Undeclared_module of { file : string; files : string list }
      (** [file] starts with [module], so Lean wrote [files], and [-lean-module]
          is not given. *)
  | Not_a_module of { file : string; files : string list }
      (** [-lean-module] is given, and Lean wrote none of [files], which it
          writes for a file that starts with [module]. *)
  | Incomplete_module_files of {
      file : string;
      written : string list;
      missing : string list;
    }
      (** Lean wrote the files [written] and not the files [missing]. For a file
          that starts with [module], Lean writes all of them unless its option
          [compiler.postponeCompile] is true at the end of the file. *)
  | Classic_mode of string
      (** Flambda 2 is in classic mode, in which Lean code cannot be compiled.
      *)
  | Jsir_target of { file : string; program : string }
      (** The target of the compiler is JavaScript or WebAssembly. [program] is
          the name of the tool for that target. *)
  | Print_types of string  (** [-i] is given. *)
  | Disabled_extension of {
      file : string;
      extension : string;
      needed_for : string;
    }
      (** The command disables the language extension [extension], which a
          generated interface needs for [needed_for]. *)
  | Parameters of string
      (** [-as-parameter], [-parameter] or [-as-argument-for] is given. *)
  | Stop_after of { file : string; pass : string }
      (** [-stop-after] is given, with the pass [pass]. *)
  | Output_not_named_after_unit of {
      file : string;
      name : string;
      unit : string;
      output : string;
    }
      (** The output [output] is not named after [unit], the unit of the Lean
          module [name] of [file]. *)
  | System_error of { file : string; message : string }
      (** The system reports the error [message] while [file] is compiled or a
          library is made. *)
  | Library_without_modules of { option : string; dir : string }
      (** [option], which names the directory [dir] of a new library or export,
          is given and [-lean-modules] names no module. *)
  | Library_not_empty of { option : string; dir : string }
      (** [dir], which [option] names for a new library or export, exists and is
          not an empty directory. *)
  | Not_a_unit_of_export of { file : string; unit : string; exported : string }
      (** With [-lean-library-unit], [unit], the unit of [file], is not a unit
          of the export [exported], the directory of [file]. *)
  | Unit_output_name of { file : string; unit : string; output : string }
      (** With [-lean-library-unit], the output [output] is not named after
          [unit], the unit of [file]. *)
  | Not_an_lcnf_file of string
      (** With [-lean-library-unit], the file is not an [.lcnf] file. *)
  | Unit_not_compiled of { file : string; unit : string; missing : string }
      (** With [-lean-library-unit], the unit of [file] depends on [unit], and
          the load path does not have [missing], the [.cmi] or the [.cmx] file
          of [unit]. *)
  | Library_unit_without_compile_only
      (** [-lean-library-unit] is given without [-c]. *)
  | Missing_unit_file of { exported : string; unit : string; missing : string }
      (** The load path does not have [missing], a file that
          [-lean-library-unit] writes for the unit [unit] of the export
          [exported]. *)
  | Unfinished_unit of { unit : string; record : string }
      (** The last compilation of [unit] by [-lean-library-unit] did not finish:
          its record [record] is empty. *)
  | Unit_of_another_export of {
      exported : string;
      unit : string;
      record : string;
    }
      (** According to its record [record], [unit] was compiled from other files
          than those of the export [exported], or by another compiler. *)
  | Stale_unit of { unit : string; record : string; files : string list }
      (** [files], the compiled files found for [unit], are not the files that
          its record [record] records. *)
  | Not_compiled_together of {
      unit : string;
      file : string;
      dependency : string;
      other_file : string;
    }
      (** [file], the [.cmx] file of [unit], was compiled against another
          version of the unit [dependency] than that of [other_file], the [.cmx]
          file found for [dependency]. *)
  | From_export_without_make_library
      (** [-lean-from-export] is given without [-lean-make-library]. *)
  | No_files_for_deps  (** [-lean-deps] is given without a file. *)
  | Not_a_lean_file of string
      (** With [-lean-deps], the file is not a [.lean] file. *)
  | Oxcaml_file_for_deps of string
      (** With [-lean-deps], the [.lean] file is one that the driver compiles as
          OxCaml code: it is given with [-impl] or [-intf], or is an interface
          according to [-intf-suffix]. *)
  | Missing_file of string
      (** With [-lean-deps], the file does not exist or cannot be reached. *)
  | Incompatible_options of { flag : string; other : string; why : string }
      (** The options [flag] and [other] are both given. [why] is the reason for
          which they cannot be, as the message words it. *)
  | Files_with_make_library of { option : string; inputs : string list }
      (** [option], which is [-lean-make-library] or [-lean-export-library], is
          given with the files [inputs]. *)
  | Modules_without_library
      (** [-lean-modules] is given without [-lean-make-library] or
          [-lean-export-library]. *)
  | Modules_with_from_export
      (** [-lean-modules] is given with [-lean-from-export]. *)
  | Module_without_library
      (** [-lean-module] is given without [-lean-library]. *)
  | Task_fibers_without_link
      (** [-lean-task-fibers] or [-no-lean-task-fibers] is given to a command
          that does not link a program. *)

exception Error of error
(** Raised by the functions of this module, except {!compilers}, {!link_inputs}
    and {!report_error}. *)

val report_error : Format.formatter -> error -> unit
(** Prints the message of an error, for the user of the compiler. The driver
    prints the same message when {!Error} is raised. *)

type compilers
(** The functions of the driver that compile OxCaml code and LCNF files and that
    create a library, with the extensions of compiled units and of libraries. *)

val compilers :
  (module Compiler_owee.Unix_intf.S) ->
  (module Optcompile.S) ->
  lcnf_to_cmm:Lean_compile.lcnf_to_cmm ->
  argv:string array ->
  compilers
(** The functions of the given compiler, which compile the files that the driver
    and the exporter generate. An LCNF file is compiled by
    {!Lean_compile.implementation}, with the backend flags that
    {!Lean_compile.backend_flags} returns for [argv], the arguments of the
    command. *)

val compile :
  realpath:(string -> string option) ->
  readlink:(string -> string option) ->
  symlink:(target:string -> link:string -> (unit, string) result) ->
  compilers ->
  string ->
  string
(** [compile ~realpath ~readlink ~symlink compilers file] compiles the Lean
    source [file] and returns the name of the [.cmx] file of its unit.
    [realpath] and [readlink] are [Unix.realpath] and [Unix.readlink], which
    return [None] if the call fails. [symlink] is [Unix.symlink], which returns
    the system's description of the error if the call fails. They cannot be
    referenced from the compiler's library.

    With [-lean-library-unit], [file] is the [.lcnf] file of a unit of an export
    written by [-lean-export-library]. The unit is compiled from that file and
    the interface beside it, as a unit of Lean's libraries. Its [.cmi], [.cmx]
    and object files are written at the output prefix, with a record
    ([.lean-unit]) of their digests and of the digest of the files from which
    they were compiled. The compilation fails unless the load path has the
    [.cmi] and [.cmx] files of every unit on which the unit depends, directly or
    through other units. The export is not written to, unless the output prefix
    is in it. An output prefix in a complete library is rejected.

    Otherwise, if [file] is an LCNF file, it is compiled as it is, to the unit
    of its output prefix, whose compiled interface must exist. The rest of this
    description is about a Lean source file.

    Without [-lean-library], the function writes the [.cmi], [.cmx] and object
    files of the unit at its output prefix. In the Lean directory, it writes the
    module's [.olean] file and the unit's [.lcnf], [.mli], [.lean-main],
    [.lean-deps], [.lean-loaded] and [.lean-user] files. The [.lean-user] file
    records the digests of the [.cmx] and object files. Whether other files are
    written to the Lean directory (the units of Lean's libraries, their archive
    and their records) depends on its existing contents. With [-lean-library],
    the units of Lean's libraries are taken from that library. The module's
    [.olean] file and the unit's [.lcnf], [.mli], [.lean-deps], [.lean-user],
    [.cmi], [.cmx] and object files are written beside the output, and nothing
    else is written except in a temporary directory.

    For a file that starts with [module], Lean writes four more files beside the
    [.olean] file. With [-lean-library], these files are outputs only if
    [-lean-module] is given, and the compilation fails if that option is given
    for a file that does not start with [module] or is missing for one that
    does. With the Lean directory, and with [-lean-library] and [-lean-module],
    the [.olean] file and these four files are removed before Lean runs, so that
    none is left from an earlier compilation. With [-lean-library] and without
    [-lean-module], the [.olean] file is removed, and the compilation fails if
    one of the four files exists, also as a symbolic link whose target does not
    exist. In every case the compilation fails if Lean writes only some of the
    four files. The files that Lean wrote for the module are then removed, as
    they are if Lean fails. The record of the unit ([.lean-user]) is in the Lean
    directory without [-lean-library], and beside the [.cmx] file with it.

    Without [-lean-library], Lean finds the user's modules that the file imports
    in the Lean directory. The compilation fails unless OxCaml finds, in its
    search path, the [.cmx] file that the last compilation of each of them
    produced. The unit then records the versions of the units that it was
    compiled against, and {!link_inputs} rejects a link with another version.
    The compilation also fails if the [.cmi] file that OxCaml finds for one of
    them is not the file that the same compilation produced. The record of the
    unit names the compilation of each of the user's modules that Lean loaded
    for the file: those that the file imports, directly or through other
    modules, also when Lean inlined all of their code that is used. The user's
    modules are those that have a record in the Lean directory. The compilation
    fails if the record of one of them is empty, if one of its files in the Lean
    directory is not the file that its compilation wrote, or if it was compiled
    against another compilation of a module than the one that the directory has
    now (see {!Lean_records.check_directory_unit}).

    With [-lean-library], if the load path has files named by a manifest, Lean,
    the exporter and the driver find the user's modules that the file imports
    under the names that the manifests list, and under no other name. The file
    read for a name is the one that the load path of OxCaml gives. It is the
    file of a directory when that directory comes before the entry in the load
    path, as a directory of [-I] comes before a hidden entry (see
    {!Lean_manifest}).

    With [-lean-library] and no manifest, they find these modules in the
    directory of the output, then in the directories of the load path, then in
    the library. The exporter fails unless Lean loads the module of the file
    from the [.olean] file that the command has just written. One of these
    directories can have a directory or an [.olean] file named after a module of
    the exporter, as the directory of the sources of the exporter has. The
    search path of Lean then starts with
    {!Lean_command.exporter_modules_directory}, and no directory is left out.

    The generated interface is compiled without the options that change how
    OxCaml source is read ([-open], [-nopervasives], [-pp], [-ppx],
    [-keywords]), without [-unboxed-types] and with warnings disabled. The
    options that select the language extensions apply to it as to every file of
    the command. A generated interface needs [layouts] for a type with a field
    that is stored unboxed, and [small_numbers] for [float32] and [float32_u]. A
    command that disables one of the two is rejected before anything is run,
    whatever the module contains.

    The units of Lean's libraries are compiled without [-for-pack], [-linkall],
    [-requires-metaprogramming] and [-rectypes], and their archive records no C
    object and no C option of the command. With or without [-lean-library], the
    compilation fails if the [.cmi] file that OxCaml finds for a unit of Lean's
    libraries that the file needs, directly or through other units, is neither
    the file of the Lean directory or library nor a copy of it.

    If one of the compiled files of a unit of Lean's libraries is missing from
    the Lean directory, for example because it was deleted, that unit is
    compiled again, and so are the units of the Lean directory that depend on
    it.

    The function fails unless [-experimental-lean] is given (see
    {!Lean_link.enabled}).

    Errors that can be detected before anything is run are reported before
    anything is written. If a compilation fails later, the record of the unit is
    left empty, so that the files that an earlier compilation wrote at the
    output prefix are not linked. With [-lean-library], the record of a
    compilation at another prefix, such as the other spelling of the unit, is
    not changed. A failure raises [Error], or the exception [Error] of another
    module of [driver/lean]. The driver reports these exceptions as errors. *)

val export_library : option:string -> string -> string list
(** [export_library ~option dir] exports into [dir] the modules named by
    [-lean-modules] and all the modules that they import, and returns their
    units. For each unit, the exporter writes the files [.lcnf], [.mli],
    [.lean-deps] and [.lean-main]. The file [UNITS], which lists the units with
    those on which each depends (see {!Lean_directory.write_units}), is written
    last. [dir] must either not exist or be empty. [option] is the option that
    names [dir], for error messages. With [-lean-export-library], the command
    does nothing else, and [dir] is an export, from which [-lean-library-unit]
    compiles each unit and {!make_library_from_export} builds a library. *)

val make_library : compilers -> string -> unit
(** [make_library compilers dir] builds the Lean library [dir] for
    [-lean-make-library]. The library contains the units of the modules named by
    [-lean-modules] and of all the modules that they import, together with an
    archive of these units. [dir] must either not exist or be empty. The modules
    are exported as by {!export_library}, and the units are then compiled one
    after another. The file [COMPLETE] is written last, after which the library
    is never changed. *)

val make_library_from_export : compilers -> exported:string -> string -> unit
(** [make_library_from_export compilers ~exported dir] builds the Lean library
    [dir] for [-lean-make-library] with [-lean-from-export]. The library
    contains the files of the export [exported] and the compiled files of each
    of its units, which [-lean-library-unit] wrote, together with an archive of
    the units. The compiled files and the record of each unit are found in the
    load path. The function fails, before it writes anything, unless the record
    of every unit shows that the files found are those that were compiled from
    this export, and each unit was compiled against the files found for the
    units on which it depends. It also fails then if the export was made by
    another version of the compiler, of the runtime, of the exporter or of Lean.
    [dir] must either not exist or be empty. *)

val print_dependencies : Compenv.input_file list -> unit
(** Prints the Lean modules imported by each of the given files, for
    [-lean-deps]. The function fails if there is no file, or if one of them is
    not a [.lean] file that the driver compiles as Lean. The function runs Lean,
    and does not check its version as a compilation does. *)

val check_flags : inputs:Compenv.input_file list -> unit
(** Fails if incompatible Lean options are given, if [-lean-make-library] or
    [-lean-export-library] is given and [inputs] is not empty, or if an option
    that only applies to linking is given to a command that does not link a
    program. It also fails, with the error of {!Lean_command.lean_options}, if
    [inputs] has a [.lean] file that the driver compiles as Lean and that
    function refuses an argument of [-leanopt]. The arguments of [-leanopt] are
    passed to Lean only for such a file, so a command without one is not
    rejected for them. [inputs] must be every file of the command, as
    [Compenv.input_files] returns them. This is called before any file is
    compiled. *)

val start :
  realpath:(string -> string option) ->
  readlink:(string -> string option) ->
  symlink:(target:string -> link:string -> (unit, string) result) ->
  compilers ->
  unit
(** Prepares the compilation of the Lean files of the command, once its command
    line is read. The function installs {!compile} as
    [Compenv.compile_lean_file] and calls {!check_flags} with the files of
    [Compenv.input_files], which are those that the driver compiles, however the
    command line gives them. With [-lean-deps], [-lean-export-library] or
    [-lean-make-library], it fails unless [-experimental-lean] is given, and
    otherwise calls {!print_dependencies}, {!export_library}, or {!make_library}
    or {!make_library_from_export}, and raises [Compenv.Exit_with_status 0],
    since such a command does nothing else. A setting of [OCAMLPARAM] that
    follows the [_] is read when a file is compiled or a program is linked, so
    {!compile} and {!link_inputs} see [experimental-lean=1] there, and these
    options do not. [realpath], [readlink] and [symlink] are as for {!compile}.
*)

val link_inputs :
  realpath:(string -> string option) ->
  readlink:(string -> string option) ->
  compilers ->
  string list ->
  string list
(** Returns the files from which to link an executable, given the files on the
    command line. If some of them are units produced by {!compile}, or archives
    or packs that contain such units, the libraries required by Lean code are
    added, unless they were given already. These libraries are [unix],
    [lean_runtime] and the archive of the units compiled from Lean's libraries.
    A library is given by a file of its name, or by an archive that contains its
    units. A library that is added comes after the given libraries on which it
    depends, and before all the other files if there are none.

    A unit is located in the same way as the linker locates it. The unit was
    compiled from Lean exactly if its [.cmx] file says so
    ([Cmx_format.ui_compiled_from_lean]) and it is not a pack. Its record
    ([.lean-user]) must then exist and must match that [.cmx] file and the
    object file beside it, otherwise the link fails.

    An archive says the same of each of its units, and the [.cmx] file of a pack
    says whether it has a member compiled from Lean. No record is read for such
    a unit or member, so the link does not check its files, and does not run its
    [main].

    A link with such a unit fails unless [-experimental-lean] is given, and so
    does a link with [-lean-task-fibers].

    If no file has a unit compiled from Lean, the files are returned unchanged,
    and neither a record nor a Lean runtime is read, whatever the modules of the
    link are named. Otherwise the runtime of the link is the one that the
    command gives: an archive named as the archive of the runtime, or a file or
    an archive with the unit [Lean_runtime]. If the command gives none, it is
    the archive that is added. Each unit compiled from Lean must import the
    interface [Lean_from_lcnf] under the digest that this runtime records.

    If the last file is such a unit and its Lean module defines [main], a
    generated unit that runs [main] as the program is compiled in a temporary
    directory. The generated unit is an OxCaml client of the Lean unit, and
    reads its [.cmi] file. Nothing is written elsewhere. If the last file is
    such a unit, a warning names each earlier unit whose Lean module defines a
    [main], since the program does not run it.

    The size of fiber stacks is set, as described for [-lean-task-fibers], if
    one of the files is such a unit, or an archive or pack that contains one,
    and [-no-lean-task-fibers] is not given, or if [-lean-task-fibers] is given.

    If a [.cmx] file on the command line was compiled against a different
    version of the unit of another [.cmx] file on the command line, the link
    fails with an error that names both files. The link also fails, with such an
    error, if a unit that a unit produced by {!compile} needs is given as a
    [.cmx] file that was not compiled from Lean: an OxCaml unit with the
    interface of that unit can lay out its values differently. With
    [-lean-library], the version of the library is checked as during
    compilation, if one of the files is a unit produced by {!compile} or if the
    archive of the library is added. [realpath] and [readlink] are as for
    {!compile}. *)
