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

(** Files, paths and module names for the compilation of Lean files. *)

(** The errors of the paths and of the names of modules that this module checks.
    [name] is the name of the Lean module of [file], and [unit] is the unit of
    that module. *)
type error =
  | Not_below_root of { file : string; root : string }
      (** [file] is not below [root], the directory of [-lean-root]. *)
  | Invalid_module_name of {
      file : string;
      name : string;
      unit : string;
      component : string;
    }
      (** [component] is the first component of [name] that is empty, that has a
          character other than an ASCII letter, a digit, an underscore or an
          apostrophe, or that comes first in [name] and does not start with a
          letter. *)
  | Ambiguous_module_name of { file : string; name : string; unit : string }
      (** A component of [name] starts or ends with an underscore, or has two
          consecutive underscores. [unit] could then be the unit of another
          module. *)
  | Reserved_module_root of { file : string; name : string; root : string }
      (** The first component of [name] is [root], or [root] with a lower-case
          first letter. [root] is a component reserved for the modules of the
          Lean toolchain and of the exporter. *)
  | Colon_in_name of { what : string; dir : string }
      (** The directory [dir], described by [what], has a colon in its name. *)
  | Two_spellings of { dir : string; upper : string; lower : string }
      (** The directory [dir] contains both [upper] and [lower], the two names
          that a file of one unit can have. *)
  | Manifest of string
      (** [-I-manifest] or [-H-manifest] is given to a command that exports the
          modules of a Lean library, which the string describes:
          [-lean-export-library], or [-lean-make-library] without
          [-lean-from-export]. *)

exception Error of error
(** Raised by {!module_components}, {!check_module_name}, {!unit_file},
    {!check_no_colon} and {!check_no_manifest}. *)

val report_error : Format.formatter -> error -> unit
(** Prints the message of an error, for the user of the compiler. The driver
    prints the same message when {!Error} is raised. *)

(** {2 Files} *)

val copy_file : string -> string -> unit
(** [copy_file source target] copies the contents of the file [source] to the
    file [target], which is created or replaced. *)

val read_lines : string -> string list
(** The lines of a file, or no lines if the file does not exist. *)

val write_lines : string -> string list -> unit
(** [write_lines file lines] writes [lines] to [file]. The file is written under
    a temporary name, then renamed, so that another compiler never reads it
    incomplete. *)

val temporary : string -> string
(** [temporary name] is the path of [name] in a directory for files that are
    only used by this command, such as an entry point or the output of the
    exporter. The directory is created when first needed. It contains no
    subdirectories, and is removed when the command exits. *)

val explicit : string -> string
(** [explicit file] is a name for [file] that the linker and the archiver use
    verbatim. They look up an implicit name (including one of the form
    [dir/file]) in the load path. For a file that this command created or named,
    that search could find another file of the same name, or no file at all
    under -nocwd. *)

(** {2 Paths} *)

(** The functions below take [Unix.realpath] and [Unix.readlink], which cannot
    be referenced from the compiler's library. Each returns [None] if the call
    fails. *)

val resolved_path :
  realpath:(string -> string option) ->
  readlink:(string -> string option) ->
  string ->
  string list
(** The components of a path after resolving symbolic links, both in its parent
    directories and in the path itself. Neither the path nor its nearest parents
    need exist. *)

val real_path_components :
  realpath:(string -> string option) ->
  readlink:(string -> string option) ->
  string ->
  string list
(** The components of a path after resolving symbolic links, by [realpath] if
    the path exists. *)

val is_below : string list -> dir:string list -> bool
(** [is_below path ~dir] is whether the path with components [path] is [dir] or
    is below it. *)

(** {2 Modules and units} *)

val module_components : string -> string * string list
(** [module_components file] returns the directory relative to which module
    names are formed, and the components of the name of the Lean module defined
    by [file]. The directory is [-lean-root] if given, and otherwise the
    directory containing the file. The components are the path of [file] below
    that directory. *)

val unit_of_components : string list -> string
(** The unit of the module whose name has the given components (see [unitName]
    in LcnfInterface.lean). *)

val components_of_module : string -> string list
(** The components of the name of a module, given the name as Lean prints it:
    the components are separated by dots, and a component that is not an
    identifier is quoted ([Year.«2022»]). *)

val unit_of_module : string -> string
(** The unit of the module with the given name, as Lean prints it: the
    components are separated by dots, and a component that is not an identifier
    is quoted ([Year.«2022»]). *)

val check_module_name : file:string -> unit:string -> string list -> unit
(** [check_module_name ~file ~unit components] fails unless [components], the
    name of the module of [file], is a name that the exporter can be given and
    that maps to an OxCaml unit (see [checkUnitName] in
    LcnfExport/ImportClosure.lean). Lean would otherwise elaborate the file
    before the exporter failed, without naming the component at fault. Without
    [-lean-library], the unit would also be left with an empty record in the
    Lean directory, where the unit may be that of a module of Lean's libraries
    ([Init__Prelude]). The unit joins the components, so only the first
    component must start with a letter: the module [Year.2022] has the unit
    [Year__2022]. *)

val has_root : dir:string -> string -> bool
(** [has_root ~dir root] is whether Lean takes the modules of the root [root]
    from the directory [dir], if no directory comes before [dir] in its search
    path. Lean takes all the modules of a root from the first directory of its
    search path that contains a directory named after the root, or the [.olean]
    file of the root (see [findOLean] in Lean's Util/Path.lean). *)

val toolchain_roots : string list
(** The roots of the modules of the Lean toolchain: the first components of
    their names, which are the names of the directories and of the [.olean]
    files of the library directory of the toolchain. *)

val has_reserved_root : string -> bool
(** Whether a unit is that of a module whose name starts with a component
    reserved for the modules of the Lean toolchain and of the exporter: [Init],
    [Std], [Lean], [Lake] and the other names of the library directory of the
    toolchain, [LcnfInterface] and [LcnfExport] (see {!check_module_name}). No
    Lean module of the user has such a unit. An OxCaml module of the user can
    have one. *)

val ext_olean : string
(** The extension of the file that Lean writes for each module that it compiles,
    and reads when another module imports the module. *)

val module_extensions : string list
(** The extensions of the extra files that Lean writes beside the [.olean] file
    of a module, for a file under [module] (Lean's module system). Each
    extension follows the path of the module. Lean reads these files when
    another module imports the module. *)

val unit_file : dir:string -> string -> string -> string option
(** [unit_file ~dir unit extension] is the file of [unit] with the extension
    [extension] in the directory [dir], if there is one. The name of a file of a
    unit is the name of the unit followed by the extension, or that name with a
    lower-case first letter, as for an OxCaml unit (see
    [Load_path.find_normalized]). The driver writes a file under the first name,
    unless the output of the compilation is named with the second. Fails if
    [dir] contains the file under both names. *)

(** {2 Search paths} *)

val runtime_dir : string
(** The directory of the Lean runtime. *)

val runtime_archive : string
(** The name of the archive of the Lean runtime, without its extension. *)

val check_no_colon : what:string -> string -> unit
(** [check_no_colon ~what dir] fails if [dir], described by [what], has a colon
    in its name. Lean reads the directories that it searches from LEAN_PATH,
    where a colon separates them. *)

val include_directories : unit -> string list
(** The directories that OxCaml searches for compiled units, in order, as given
    by the load path that the compiler builds. These are the current directory
    (unless -nocwd), those of OCAMLPARAM and -I, the standard library, then
    those of -H. *)

val add_include_directory : string -> unit
(** Adds a directory to the front of [Clflags.include_dirs], unless it is there
    already. *)

val add_runtime_directories : unit -> unit
(** Adds the directories of the libraries that code compiled from Lean needs,
    [+unix] and [+lean_runtime], as {!add_include_directory} does. A directory
    that does not exist is not added: the standard library of the build has
    neither, and the linker of macOS warns about each missing directory that it
    is given. *)

val check_no_manifest : string -> unit
(** Rejects -I-manifest and -H-manifest for a command that exports the modules
    of a Lean library, which the argument describes. The entries of a manifest
    take precedence over directories in the load path, so an entry could replace
    a file of a unit of the library while the library is made. A compilation and
    a link accept manifests (see {!Lean_manifest}). *)
