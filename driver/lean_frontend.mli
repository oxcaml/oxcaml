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

(** Compilation of Lean source files given to the driver.

    A file [Foo.lean] is elaborated by Lean, its code after Lean's own
    compilation to LCNF is exported (see [lean/tools]), and the resulting
    interface and code are compiled as the unit [Foo]. The modules of Lean's
    libraries that it uses are compiled in the same way, when they have not been
    already, into the directory given by [-lean-dir], where an archive of them
    is kept to link against. Or, with [-lean-library], they are taken from a
    library made beforehand by [-lean-make-library], and nothing is written but
    the outputs of the module, as a build system needs. *)

val compile :
  interface:(source_file:string -> output_prefix:string -> unit) ->
  implementation:(source_file:string -> output_prefix:string -> unit) ->
  create_archive:(string list -> string -> unit) ->
  obj_ext:string ->
  lib_ext:string ->
  string ->
  string
(** [compile ~interface ~implementation ~create_archive ~obj_ext ~lib_ext file]
    compiles the Lean source [file] and returns the name of the object file of
    its unit. [interface] and [implementation] compile one generated file;
    [create_archive objects target] makes a library. With [-lean-library], the
    units of Lean's libraries come from that library, and the files made for the
    module go beside its output and nowhere else. *)

val make_library :
  interface:(source_file:string -> output_prefix:string -> unit) ->
  implementation:(source_file:string -> output_prefix:string -> unit) ->
  create_archive:(string list -> string -> unit) ->
  obj_ext:string ->
  lib_ext:string ->
  string ->
  unit
(** [make_library ... dir] makes the Lean library [dir] of [-lean-make-library]:
    the units of the modules of [-lean-modules] and of all that they import, and
    the archive of them. [dir] must not exist or be empty. The file [COMPLETE]
    is written last; the library is not changed afterwards. *)

val print_dependencies : string list -> unit
(** Prints, for each of the given [.lean] files, the Lean modules that it
    imports, as [-lean-deps] does. *)

val check_flags : inputs:string list -> unit
(** Fails if options for Lean that cannot go together are given, or if
    [-lean-make-library] is given with the files [inputs]. *)

val check_link_flags : linking:bool -> unit
(** Fails if an option that only applies when a program is linked was given and
    nothing is being linked. *)

val link_inputs :
  implementation:(source_file:string -> output_prefix:string -> unit) ->
  obj_ext:string ->
  lib_ext:string ->
  string list ->
  string list
(** The files to link an executable from, given those on the command line. If
    some are units that {!compile} made, the libraries that Lean code needs are
    added unless they are given already: [unix], [lean_runtime] and the archive
    of the units made from Lean's libraries. If the last one is such a unit and
    its Lean module defines [main], a generated unit that runs it as the program
    is compiled, in a temporary directory, and added. *)
