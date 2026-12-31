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

(** The files that the driver reads and writes besides those of OxCaml: the
    versions recorded in a Lean directory or library, the files that the
    exporter writes for a unit, and the record of a unit compiled from one of
    the user's modules. *)

(** The errors of the files of this module: a file is missing, is not as this
    compiler writes it, or is not the file that a compilation wrote. [file] is
    the Lean source that the command compiles, unless the comment of the
    constructor says otherwise. *)
type error =
  | Version_mismatch of {
      dir : string;
      found : string list;
      expected : string list;
    }
      (** The directory [dir] records the versions [found], and the versions in
          use are [expected] (see {!check_versions}). *)
  | Library_version_mismatch of string
      (** The Lean library of this name records other versions than those in
          use, or has no record of versions. *)
  | Export_version_mismatch of string
      (** The export of this name records other versions than those in use, or
          has no record of versions. *)
  | Invalid_main_word of {
      file : string;
      word : string;
      set : string;
      unset : string;
    }
      (** In the description of how to run [main] that [file] has, [word] is
          neither [set] nor [unset]. [file] is a file of the exporter or a
          record. *)
  | Invalid_main of { file : string; words : string list }
      (** The words [words] of [file] do not describe how to run [main]. [file]
          is a file of the exporter or a record. *)
  | Missing_main of string
      (** The file of this name, in which the exporter describes how to run
          [main], does not exist. *)
  | Malformed_main of string
      (** The file of this name, in which the exporter describes how to run
          [main], does not have exactly one line. *)
  | Same_unit of {
      file : string;
      name : string;
      other : string;
      unit : string;
      mli : string;
    }
      (** [mli], the interface of [unit], the unit of the Lean module [name] of
          [file], has the first line of an interface generated for the Lean
          module [other]. Two modules that have the same unit lead to this, and
          so does a copy of the interface of [other]. *)
  | Not_generated of { mli : string; header : string }
      (** The driver would replace [mli], whose first line is not [header], the
          first line of the interface that the driver generates for the module.
      *)
  | Hand_written_interface of { file : string; mli : string; cmi : string }
      (** [mli], the interface beside [file] or at the output prefix, does not
          start with the line that the driver generates for the module of
          [file]. [cmi] is the compiled interface that the driver would write.
      *)
  | Unreadable_runtime_archive of string
      (** The archive of the Lean runtime, which has this name, cannot be read.
      *)
  | Runtime_archive_without_marker of string
      (** The archive of this name, which is taken for the Lean runtime, does
          not record the interface [Lean_from_lcnf]. *)
  | Foreign_lean_from_lcnf of { file : string; found : string }
      (** The unit compiled from [file] does not import the interface
          [Lean_from_lcnf] of the Lean runtime under the digest that the archive
          of the runtime records, or no archive of the runtime is found. [found]
          is the file that the load path has for that interface, or the words
          [the search path] if it has none. *)
  | Missing_unit_file of {
      unit : string;
      name : string;
      listed : string option;
      search : string list;
    }
      (** [name], a file that the exporter writes for [unit], is not found in
          the directories [search]. [listed] is the path that the load path
          gives for [name], if the file of that path does not exist. *)
  | No_files_record of { file : string; unit : string; deps : string }
      (** [deps], the [.lean-deps] file of [unit], does not record a file that
          the compilation of the unit wrote, or has no list of the compilations
          that the unit needs. *)
  | Other_compilation of {
      file : string;
      unit : string;
      extension : string;
      found : string;
      deps : string;
    }
      (** [found] is the path found for the file of [unit] with the extension
          [extension]. The file is not the one that the compilation recorded in
          [deps] wrote, or the path has no file where the record has one. *)
  | Changed_during_command of { file : string; changed : string }
      (** The file [changed] changed while the command ran, or the driver could
          not read it, or list its directory, before Lean ran. *)
  | Stale_needed of {
      file : string;
      unit : string;
      needed : string;
      deps : string;
    }
      (** [deps] records the compilation of the Lean module of the unit [needed]
          against which [unit] was compiled. It is not the one that this
          compilation uses, or that another unit of this compilation needs, or
          the Lean directory records no compilation of [needed]. *)
  | Unit_file_changed of {
      file : string;
      unit : string;
      changed : string;
      missing : bool;
      record : string;
    }
      (** [changed], a file of [unit], is not the file that [record], the record
          of the unit, records. [missing] is whether [changed] does not exist.
      *)
  | Record_of_other_version of { file : string; unit : string; record : string }
      (** [record], the record of [unit], does not identify the compilation of
          the unit. The record is incomplete, or another version of the compiler
          wrote it. [record] is the [.lean-deps] file of the unit where a
          compilation with [-lean-library] needs the unit. *)

exception Error of error
(** Raised by the functions of this module that read or check a file. *)

val report_error : Format.formatter -> error -> unit
(** Prints the message of an error, for the user of the compiler. The driver
    prints the same message when {!Error} is raised. *)

(** {2 Versions} *)

val check_versions : dir:string -> export:string -> record:bool -> unit
(** The contents of [dir] depend on the version of Lean, on the Lean runtime and
    the exporter, on the compiler and on the format of [.cmx] files. The format
    is identified by its magic number, which is the same for all versions of
    this compiler that can read each other's files. If [record] is true, these
    versions are recorded in [dir] unless they have been already. The function
    fails if [dir] records other versions. [export] is the directory of the
    exporter. *)

val version_file : string
(** The name of the file of a Lean directory, a library or an export that
    records these versions. *)

val check_export_versions : dir:string -> export:string -> lean:bool -> unit
(** Fails unless the export [dir], written by [-lean-export-library], records
    the versions of this compiler, as described for {!check_versions}. The
    version of Lean is compared only if [lean] is true, since Lean must then be
    run. *)

val find_lean_from_lcnf : Import_info.t list -> Import_info.t option
(** Returns the import of the runtime's interface [Lean_from_lcnf] among the
    given imports, if there is one. *)

val import_lean_from_lcnf : unit -> bool
(** Records that the unit being compiled imports the runtime's interface
    [Lean_from_lcnf], as every unit compiled from Lean does. The digest of this
    interface tells the link which Lean runtime the unit was compiled with.
    Returns false if the interface is not on the load path. *)

val archive_marker : Cmx_format.library_infos -> string option
(** The digest of the interface [Lean_from_lcnf] that the units of an archive
    import, if they import that interface. The archive of the Lean runtime
    records it, as every unit imports its own interface. The digest is therefore
    known wherever the linker can read the archive, including where a manifest
    names the archive and no interface is beside it. *)

val read_archive_marker : string -> string option
(** {!archive_marker} for the archive in the given file. The result is also
    [None] if the file cannot be read as an archive. *)

val default_runtime_archive : lib_ext:string -> string option
(** The archive [lean_runtime] that the driver adds to a link, located as the
    linker locates it: in the visible part of the load path, then in
    [+lean_runtime], then in the hidden part of the load path. The result is
    [None] if there is no such archive. *)

val check_marker :
  file:string ->
  output_prefix:string ->
  obj_ext:string ->
  lib_ext:string ->
  unit
(** Fails unless the unit at [output_prefix], compiled from [file], imports the
    runtime's interface [Lean_from_lcnf]. A unit compiled from Lean imports that
    interface, and the digest of the interface tells the link which Lean runtime
    the unit was compiled with. If a project's module of that name came first in
    the search path, the unit would record the digest of that module. *)

(** {2 The files of the exporter} *)

val ext_lcnf : string
(** The extension of the code that the exporter writes for a unit. *)

val ext_deps : string
(** The extension of the file in which the exporter writes the dependencies of a
    unit (see {!dependencies}), then the description of its interface. The
    dependencies come first, one to a line. The sections of the file follow,
    from the first line that begins with a parenthesis. Each section is a list
    that starts with its name. The description is the section [interface] (see
    {!Lcnf_interface}). The driver adds the section [digests] (see
    {!record_files}). *)

val ext_loaded : string
(** The extension of the file in which the exporter lists, for the module that a
    command compiles, the user's modules that Lean loaded for it (see
    [exportOnly] and [writeLoaded] in LcnfExport/ImportClosure.lean). Lean can
    inline all the code of such a module that the unit uses, in which case the
    export names the module nowhere else. With [-lean-library], the file is
    written in the temporary directory of the command. Without it, the file is
    written in the Lean directory, and lists the modules that Lean found there:
    those that have a record in that directory are the user's. The command that
    wrote the file reads it, and no other does. *)

val ext_main : string
(** The extension of the file in which the exporter describes how to run the
    [main] of a unit (see {!read_main}). *)

val dependencies : search:string list -> string -> string list
(** The units on which a unit depends, as recorded by the exporter. First come
    the units of the modules with initialisers that Lean initialises before the
    unit's module, in the order of its imports. Then come the other units to
    which it refers.

    The files generated by the exporter for a unit are looked up in the
    directories [search]. Without -lean-library, this is the Lean directory.
    With -lean-library, it is the directory of the output, the directories of
    the load path (see {!Lean_paths.include_directories}), then the library. In
    each directory, the name of a file can have either spelling (see
    {!Lean_paths.unit_file}). The function fails if the file of the unit is in
    none of the directories. *)

val description_file : search:string list -> string -> string option
(** The file that contains the description of the interface of a unit
    ([UNIT.lean-deps], see {!Lcnf_interface}), if there is one. The file is
    looked up as for {!dependencies}. *)

val initialised_imports : search:string list -> string -> string list
(** [initialised_imports ~search unit] returns the units with their own
    initialisers that Lean initialises before [unit]. A program containing
    [unit] must be linked with them, whether or not its code refers to them. The
    files of the units are looked up as for {!dependencies}. The function reads
    the files [.lean-deps] and [.lcnf] of every unit on which [unit] depends,
    directly or through other units, and fails if one of them is not found. *)

type main
(** How a program runs the [main] of a Lean module. *)

val arguments : main -> bool
(** Whether [main] takes the arguments of the program. *)

val exit_code : main -> bool
(** Whether [main] returns an exit code. *)

val main_of_words : file:string -> string list -> main option
(** Parses the words with which the exporter describes how a program runs the
    [main] of a Lean module (see [entryPoint] in LcnfInterface.lean). The words
    are either [none], if the module declares no [main], or [args] or [no-args]
    followed by [exit-code] or [no-exit-code]. Returns [None] in the first case.
    [file] is the file that contains the words. *)

val read_main : string -> main option
(** Reads the file [UNIT.lean-main]. For each module that it exports, the
    exporter records in [UNIT.lean-main] how a program runs the module's [main].
    In the interface of the unit, the value for that declaration is always named
    [main]. A value named [main] in the interface does not show that the module
    declares [main], since in a module without [main] another declaration, such
    as [Main], can have that name. *)

(** {2 The files of an imported unit}

    With [-lean-library], Lean, the driver and OxCaml each look up the files of
    a module that the user compiled earlier: Lean its [.olean] file, the driver
    the files of the exporter, and OxCaml the [.cmi] and [.cmx] files of the
    unit. A compilation therefore records the digests of the files that it
    wrote, and a compilation that needs the unit checks the files that are found
    against that record.

    The record is a section of the [.lean-deps] file of the unit. The lines of
    dependencies of that file are followed by sections, each an s-expression: a
    list whose first element is an atom that names the section. The section
    [digests] is the record. It also has {!record_version}, so that a
    compilation rejects a unit that an earlier compiler compiled. The file that
    lists the dependencies of a unit therefore identifies the other files of the
    unit, and its digest identifies the compilation of the unit.

    Lean inlines code of a module into the modules that import it, and that code
    can contain code of a third module. The section [needs] of the file
    therefore names the compilation of each unit of the user's modules against
    which the unit was compiled. The invariant that the driver maintains is
    this. For every command, each of the user's modules that Lean loads,
    directly or through other modules, is one compilation: its files are those
    of one record, and every other module that the command reads was compiled
    against that compilation. Every unit that a link is given as a file was
    compiled against the same compilation of each module, and is that
    compilation where the module itself is given as a file. The record of a unit
    ({!write_record}) repeats the section [needs] for the link. A unit of an
    archive has no record, and is outside the invariant.

    The driver cannot prevent another command from writing the files of a module
    while a command runs. It rejects what it can observe. The digest of a file
    that the command wrote is taken when the command wrote it, and a file of
    another unit is compared, before the command records its result, with the
    digest that it had when the command first read it. *)

val module_digests :
  components:string list -> output_prefix:string -> (string * string) list
(** The digests of the [.olean] file of the module named [components], and of
    the files that Lean writes beside it, below the directory of
    [output_prefix]. Each is paired with the extension of its file, and is
    [none] if the file does not exist. The function is called when Lean has
    written the files. *)

val record_files :
  file:string ->
  components:string list ->
  output_prefix:string ->
  obj_ext:string ->
  exported_deps:string ->
  written:(string * string) list ->
  needed:(string * string) list ->
  string
(** [record_files ~file ~components ~output_prefix ~obj_ext ~exported_deps
     ~written ~needed] writes the [.lean-deps] file at [output_prefix]: the
    contents of [exported_deps], which the exporter wrote for this command
    alone, followed by the sections [needs] and [digests]. The section [needs]
    has [needed], the units that {!check_imported_units} returns, each with the
    digest that identifies its compilation. The section [digests] has
    {!record_version} and the digests of the files that the compilation of the
    module named [components] wrote: the [.olean] file and the files that Lean
    writes beside it, and the files [.lcnf], [.mli], [.cmi] and [.cmx] of the
    unit. A unit whose compilation did not finish has no record.

    [written] has the digests of the files that the command wrote before it
    compiled the unit, each taken when the file was written: the result of
    {!module_digests}, and the digests of the [.lcnf] file and of the interface
    that the driver rendered. The function fails if one of these files no longer
    has that digest, since another command has then written it. It returns the
    digest of the [.lean-deps] file that it wrote. *)

type stamps
(** The digests of the [.lean-deps] files that a command can read, taken before
    the command runs Lean. *)

val dependency_stamps :
  search:string list -> is_library:(string -> bool) -> stamps
(** The digests of the [.lean-deps] files of the directories [search] for which
    [is_library] does not hold. A file that cannot be read has no digest, and is
    only an error if the command relies on it later (see
    {!check_imported_units}). *)

val check_unchanged :
  file:string -> shown:(string -> string) -> (string * string) list -> unit
(** Fails if one of the given files, each paired with the digest that it had
    when the command read it, no longer has that digest. [file] is the Lean file
    that the command compiles, and [shown] is applied to the path that the error
    names. *)

val check_imported_units :
  file:string ->
  search:string list ->
  is_library:(string -> bool) ->
  obj_ext:string ->
  shown:(string -> string) ->
  stamps:stamps ->
  loaded:string list ->
  string ->
  (string * string) list * (string * string) list
(** [check_imported_units ~file ~search ~is_library ~obj_ext ~shown ~stamps
     ~loaded unit] checks the units of the user's modules on which [unit],
    compiled from [file], depends directly or through other units, and the units
    of the modules named [loaded]. These are the user's modules that Lean loaded
    for the module of [unit], as the exporter lists them. Lean can inline all
    the code of such a module that the unit uses, in which case no [.lean-deps]
    file names the module. For each of these units, the files that Lean, the
    driver and OxCaml read must be the files of the record in its [.lean-deps]
    file (see {!record_files}). These are the files of the module in the
    directory of [search] where Lean finds the module, the [.lcnf] file found as
    for {!dependencies}, and the [.cmi] and [.cmx] files that the load path
    gives, if any. The function fails if a file is not the recorded one, if the
    [.lean-deps] file has no record, or if the record does not have
    {!record_version}.

    A unit whose [.lean-deps] file is found in a directory for which
    [is_library] holds is a unit of Lean's libraries, and is not checked by this
    function. [shown] is applied to each path that an error names.

    The [.lean-deps] file of each of these units must also be as [stamps]
    describes it. A compilation removes that file when it starts and writes it
    when it ends, so the module was then not compiled again while Lean read it.

    Each of these units must also have been compiled against the compilation
    that the command reads of every other one: the section [needs] of its
    [.lean-deps] file must name, for each unit that the command reads, the
    [.lean-deps] file that the command reads. The function fails otherwise, and
    names the unit to compile again.

    The function returns the units that the unit being compiled needs, each with
    the digest of its [.lean-deps] file. That digest identifies the compilation
    of the unit, since the file has the digests of the other files of that
    compilation. These are the units that the function checked, and the units
    that they need in turn and that the command does not read itself. It also
    returns the files that it compared, each with its digest, for
    {!check_unchanged}. *)

(** {2 Interfaces} *)

val check_generated :
  string -> file:string -> unit:string -> components:string list -> unit
(** [check_generated mli ~file ~unit ~components] fails if [mli], the interface
    in the Lean directory of the unit of the module of [file], was not generated
    for that module. The driver would overwrite it. An interface generated for
    another module shows that the two modules have the same unit. Among the
    names that the exporter accepts, this is the case of two names that differ
    only in the case of their first letter. *)

val check_no_interface :
  file:string -> components:string list -> output_prefix:string -> unit
(** Fails if there is a hand-written interface for the Lean module of [file],
    either beside the file or at the output prefix of its unit. The driver would
    otherwise ignore that interface. *)

(** {2 Records of units}

    The record of a unit compiled from one of the user's modules, as opposed to
    a module of Lean's libraries. The record is kept in the Lean directory
    without -lean-library, and beside the [.cmx] file with it. Once the unit is
    compiled, the record contains the digests of the generated [.cmx] and object
    files, and describes how to run the module's [main]. The files being linked
    are checked against both digests, because under -opaque two modules with
    different [main]s can have the same [.cmx] file.

    The record also identifies the compilation of the unit, and the compilation
    of each unit of the user's modules that the unit needs (see
    {!compilation_lines}). A unit depends on everything that Lean reads of the
    modules that its module imports: the code that Lean inlines, and facts such
    as the positions of the fields of a structure. OxCaml records none of this.
    The [.cmi] and [.cmx] files of a module need not change when these change,
    and under -opaque two compilations of a module with different code have the
    same [.cmi] and [.cmx] files. The link therefore compares what a unit needs
    with the records of the units that it is given.

    With -lean-library, the compilation of a unit is identified by the digest of
    its [.lean-deps] file, which has the digests of the other files of the
    compilation. Without it, the exporter writes and reads the [.lean-deps] file
    in the Lean directory, and the record itself has the digests of the files of
    the unit in that directory (see {!directory_lines}). *)

val ext_record : string
(** The extension of the record of a unit. *)

val ext_unit_record : string
(** The extension of the record of a unit of Lean's libraries that
    [-lean-library-unit] compiled from an export. *)

val unit_record :
  exported:string ->
  cmi:string ->
  cmx:string ->
  object_file:string ->
  string ->
  string list
(** The lines of the record of a unit of the export [exported] whose compiled
    files are [cmi], [cmx] and [object_file]. The first line identifies the
    files of the export from which the unit was compiled, by a digest of its
    [VERSION] file and of the [.lcnf] and [.mli] files of the unit. The others
    are the digests of the compiled files. *)

val digest : string -> string
(** The digest of a file, as written in a record. *)

val clear_record : string -> unit
(** Empties a record. The record of a unit stays empty until the unit is
    compiled, so that the files of an earlier compilation are not linked with
    those of this one. *)

val compilation_lines :
  compilation:string -> (string * string) list -> string list
(** The lines of the record of a unit that identify compilations. The line
    [compilation VERSION DIGEST] has {!record_version} and [compilation], the
    digest of the [.lean-deps] file of the unit, as returned by {!record_files}.
    A line [needs UNIT DIGEST] has that digest for a unit that the unit needs,
    as returned by {!check_imported_units}. *)

val record_version : string
(** The version of the lines of {!compilation_lines}, and of the record of files
    in a [.lean-deps] file (see {!record_files}). It changes when the units that
    the lines [needs] name change, as when they came to include the units that
    the needed units need in turn, and then, with the Lean directory, the unit
    of every user module that Lean loaded. A link rejects a record of another
    version, so that it does not take the lines of an earlier compiler for a
    complete list.

    The version also changes when the meaning of the types in the description of
    an interface changes, as when [unit] came to be Lean's [Unit] only. The
    interface that an earlier compiler generated for a unit then gives other
    types to the same values. A compilation that needs such a unit, and a link
    that is given it, therefore reject it, and the unit must be compiled again.
*)

val recorded_compilation : string list list -> string option
(** The compilation that the lines of a record identify, each line given as its
    words: the digest of the line [compilation] of {!record_version}, if the
    record has one. *)

val directory_lines :
  dir:string ->
  components:string list ->
  output_prefix:string ->
  obj_ext:string ->
  string ->
  (string * string) list ->
  string list
(** [directory_lines ~dir ~components ~output_prefix ~obj_ext unit needed] is
    {!compilation_lines} for a unit compiled with the Lean directory [dir],
    followed by a line [file NAME DIGEST] for each file that the compilation
    wrote into [dir]: the [.olean] file of the module named [components] and the
    files that Lean writes beside it, and the files [.lcnf], [.lean-deps] and
    [.mli] of the unit. [NAME] is relative to [dir]. The digest that identifies
    the compilation is that of these lines and of the digests of the [.cmi] and
    [.cmx] files at [output_prefix]. It therefore changes when any file changes
    that Lean, the exporter, the driver or OxCaml reads for a module that
    imports the module. [needed] is the result of {!check_directory_unit} for
    each unit that the unit needs: the unit of each of the user's modules that
    Lean loaded for the module of the unit. *)

val directory_compilation :
  dir:string -> cmi:string -> cmx:string -> string -> string
(** [directory_compilation ~dir ~cmi ~cmx unit] is the digest that identifies
    the compilation of [unit] recorded in the Lean directory [dir], computed
    with [cmi] and [cmx] in place of the [.cmi] and [.cmx] files that the
    compilation wrote. It equals the digest that {!check_directory_unit} returns
    exactly if [cmi] and [cmx] have the digests of those files. A compilation
    that needs the unit compares the two digests for the files that OxCaml finds
    for the unit. A [.cmi] file of another compilation, or of an earlier
    compiler, can give other types to the values of the unit. *)

val check_directory_unit : file:string -> dir:string -> string -> string
(** [check_directory_unit ~file ~dir unit] checks a unit of the user's modules
    that the module of [file] needs, for a compilation with the Lean directory
    [dir], and returns the digest that identifies its compilation. The files of
    the unit in [dir] must be those that its record names, and each compilation
    that its record needs must be the one that [dir] has now. The function fails
    otherwise, and names the unit to compile again. *)

val write_record :
  string ->
  output_prefix:string ->
  obj_ext:string ->
  compilation:string list ->
  main option ->
  unit
(** [write_record file ~output_prefix ~obj_ext ~compilation main] writes to
    [file] the record of the unit compiled at [output_prefix], whose module has
    the [main] described by [main]. [compilation] is the result of
    {!compilation_lines} with -lean-library, and of {!directory_lines} without.
*)
