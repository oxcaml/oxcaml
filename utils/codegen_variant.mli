(******************************************************************************
 *                                  OxCaml                                    *
 *                        Jacob Van Buren, Jane Street                        *
 * -------------------------------------------------------------------------- *
 *                               MIT License                                  *
 *                                                                            *
 * Copyright (c) 2025 Jane Street Group LLC                                   *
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

(** A codegen variant is the tuple of code generation axis values selected
    for a native compilation or link.  Frame pointers, stack checks,
    AddressSanitizer and poll insertion are whole-program axes: units
    compiled with different values of one of them must never be mixed
    within one image (see [fingerprint]). *)

type t =
  { address_sanitizer : bool;
    frame_pointers : bool;
    poll_insertion : bool;
    stack_checks : bool
  }

(** The variant selected by the current invocation's flags.  Always
    [base] when the target is JSIR (js_of_ocaml or wasm_of_ocaml): the
    axes describe native code generation only, and the JSIR libraries exist
    only in the library root. *)
val current : unit -> t

(** The variant that the axis flags select, whatever the target: what the
    native backend generates code for when it runs.  It differs from
    [current] when the target is JSIR, so this is the one to compare with
    the variant of a program that compiles native code for itself. *)
val flags_variant : unit -> t

(** The base variant, with every axis off: what is compiled for when no
    flag and no OCAMLPARAM setting selects another, and what the library
    root holds, on every installation. *)
val base : t

val equal : t -> t -> bool

val is_base : t -> bool

(** Sets every per-invocation axis flag ([Clflags.address_sanitizer],
    [Clflags.frame_pointers], [Clflags.poll_insertion],
    [Clflags.stack_checks]) to [t]'s values, for tools that select a whole
    variant by name. *)
val apply : t -> unit

(** Canonical name encoding absolute axis values ("fp" / "base"); the
    scheme lives in [Codegen_variant_name]. *)
val to_string : t -> string

val of_string : string -> t option

(** The suffix of the runtime archives [t] links ("" for the archives of
    the base variant, which a variant that differs from it in poll
    insertion alone shares): the projection of [t]'s name onto the runtime
    axes; see [Codegen_variant_name.runtime_archive_suffix]. *)
val runtime_archive_suffix : t -> string

(** The link-time guard symbol of [t]'s runtime axes; see
    [Codegen_variant_name.runtime_guard_symbol]. *)
val runtime_guard_symbol : t -> string

(** The link-time guard symbol of [t]'s poll-insertion setting; see
    [Codegen_variant_name.poll_insertion_guard_symbol]. *)
val poll_insertion_guard_symbol : t -> string

(** Whether native code can be compiled and linked for [t]: [Error message]
    when this target does not support the value that [t] gives to an axis,
    or when [t] combines axes that cannot be combined.  The message names
    the flags and the OCAMLPARAM keys to change.  Only [t] is looked at:
    what a particular backend requires of the variant is for the driver to
    check ([Oxcaml_flags.validate_codegen_variant]). *)
val check_supported : t -> (unit, string) result

(** The stride, in bytes, at which the backend probes large stack frames of
    the variant selected by the current invocation's flags, so that a frame
    big enough to step over a stack's guard page faults in the guard page
    instead; zero under stack checks, where stacks have no guard page (and
    limit checks make probing unnecessary).  Reads the flags at every call;
    callers must not capture the result at module-initialization time. *)
val stack_guard_stride : unit -> int

(** The marker recorded in native compilation artifacts: the axes of [t],
    all of which are whole-program axes.  The units of a program, of an
    archive and of a plugin, and the code that a program compiles and loads
    into itself, must have the fingerprint of the program. *)
type fingerprint = (string * string) list

val fingerprint : t -> fingerprint

val current_fingerprint : unit -> fingerprint

val equal_fingerprint : fingerprint -> fingerprint -> bool

(** Renders e.g. "frame_pointers=true, stack_checks=false,
    address_sanitizer=false, poll_insertion=false", for use in error
    messages and [ocamlobjinfo]. *)
val string_of_fingerprint : fingerprint -> string

(** The root of the library tree of this installation that serves the
    codegen variant selected by the current invocation's flags.

    The tree of the base variant is [Config.standard_library] (which
    already honors OCAMLLIB/CAMLLIB), that of any other variant is
    [Config.standard_library]/variants/<name>, when that directory exists.
    When it does not, the installation has no tree for the variant and this
    is [Config.standard_library] (the library root may itself be a variant
    tree, e.g. via OCAMLLIB during the in-tree build; mistakes are caught by
    the artifact-fingerprint and runtime-archive checks).

    The flags are read at every call (a line of
    ocaml_compiler_internal_params that names a source file changes them
    from that file on), so callers must not capture the result at
    module-initialization time. *)
val effective_standard_library : unit -> string

(** The counterpart of [path] in the library tree of the selected variant.

    Build systems name the libraries of the installation by path inside the
    library root, the one [-where] and [-config] report whatever the variant
    (<root>/unix, <root>/unix/unix.cmxa).  When the tree that serves the
    selected variant is not the library root and [path] lies inside
    [Config.standard_library], this is the same path inside
    [effective_standard_library ()], provided it exists there; in every
    other case it is [path] itself.  So nothing changes when the library
    root serves the selected variant or when no tree does, and a path
    with no counterpart in the selected tree still names the file of the
    library root, for the fingerprint and consistency checks to accept or
    reject.

    Paths are compared by their components; repeated and trailing
    separators and "." components are ignored.  An absolute path is inside
    the root when it starts with the root's components, and a relative
    path when it starts with those that lead from the current directory
    down to the root.  A root that is named by a relative path is taken
    from the current directory when that path leads down from it.  So what
    is named relatively is not looked at from a current directory inside
    the root, where that directory is searched as it is: a relative path
    is left alone there, and so is every path when the root is named
    relatively (by ".", or by a path with ".." components).  The same
    holds when the current directory cannot be read.  Symbolic links are not
    resolved, and ".." is a component like another: a root reached under
    another name is not recognized (the current directory goes by the
    path that the system reports, in which links are resolved), and
    neither is a path that comes back to the root through a ".."
    component.  A path below <root>/variants already names a variant's
    tree and is left alone, as is one with a ".." component below the
    root.

    The result is the path of a file or of a directory, to be used as it
    is: it is not a name to give to [Load_path.find], which would search
    for it again when it is relative.  A counterpart is spelled like the
    root, so it is relative when the root is named relatively, also for an
    absolute [path].  A name is looked for first, as it is written, and
    what is found is mapped ([Compmisc.find_input]). *)
val in_selected_root : string -> string

(** [in_selected_root], with the selected variant read once, when the
    function is applied to [()], and the current directory at most once,
    then or later: for mapping many paths while neither can change. *)
val selected_root_mapping : unit -> string -> string

(** [Misc.expand_directory] against [effective_standard_library] when [s]
    starts with '+', and [in_selected_root s] otherwise. *)
val expand_directory : string -> string

(** When the installation has no tree that serves the selected variant, a
    note to append to variant-related errors pointing at the probable cause;
    [None] otherwise. *)
val missing_root_hint : unit -> string option
