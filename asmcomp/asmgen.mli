(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*             Xavier Leroy, projet Cristal, INRIA Rocquencourt           *)
(*                                                                        *)
(*   Copyright 1996 Institut National de Recherche en Informatique et     *)
(*     en Automatique.                                                    *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

(** From Lambda to assembly code *)

(** The type of converters straight from Lambda to Cmm. This is how Flambda 2
    operates. *)
type direct_to_cmm =
  ppf_dump:Format.formatter ->
  prefixname:string ->
  Lambda.program ->
  Cmm.phrase list

(** The one true way to get from Lambda to Cmm. *)
type pipeline = Direct_to_cmm of direct_to_cmm

(** Compile an implementation from Lambda using the given middle end. *)
val compile_implementation :
  (module Compiler_owee.Unix_intf.S) ->
  ?toplevel:(string -> bool) ->
  pipeline:pipeline ->
  sourcefile:string option ->
  prefixname:string ->
  ppf_dump:Format.formatter ->
  Lambda.program ->
  unit

(** [compile_implementation_linear] reads Linear IR from [progname] file
    produced by previous compilation stages (for example, using "ocamlopt
    -save-ir-after" and "ocamlfdo opt") and continues compilation from [Emit].

    Correctness: carefully consider any use of [Config], [Clflags],
    [Oxcaml_flags] and shared variables during or after [Emit]. A mismatch
    between between their values in different compilation stages might lead to a
    miscompilation or compilation failures during
    [compile_implementation_linear]. Mismatches can also be due to marshaling of
    Linear IR (for example, if physical equality is used).

    In particular, compiler configuration settings and compilation flags used by
    [ocamlopt] must match the ones used by [ocamlfdo]. Currently, [ocamlfdo]
    uses compiler-libs, so it must be compiled with the same configuration as
    [ocamlopt] from stages 1 and 2. For example, builds with frame pointers
    enabled require a compatible [ocamlfdo]. There is currently no way to pass
    compilation flags to [ocamlfdo] so transformations perfomed by [ocamlfdo]
    must not depend on such compilation flags. For example, SIMD is disabled in
    [ocamlfdo].

    Note that it is not safe to call functions that access variables whose
    values depend on previous compilation stages. For example, calling
    [Reg.create] may return a register that clashes with existing ones, because
    of the shared stamp counter in [Reg] that is not recorded in Linear IR
    files. *)
val compile_implementation_linear :
  (module Compiler_owee.Unix_intf.S) ->
  string ->
  progname:string ->
  ppf_dump:Format.formatter ->
  unit

val compile_phrase : ppf_dump:Format.formatter -> Cmm.phrase -> unit

(** Emits a reference to the link-time guard of the codegen variant selected by
    the axis flags ([Codegen_variant.runtime_guard_symbol]): the symbol that the
    runtimes built for the same frame-pointer, stack-check and AddressSanitizer
    settings define, and no other runtime. Emits also a reference to the guard
    of the poll-insertion setting
    ([Codegen_variant.poll_insertion_guard_symbol]), which changes nothing in
    the runtime: the startup file of a program or of a plugin linked with that
    setting defines it, for the object files of that link alone
    ([emit_poll_insertion_of_startup], [emit_codegen_variant_guard_definition],
    [emit_poll_insertion_guard_definition]). Only that second reference is
    emitted for the LLVM backend, whose object files never have polls: the
    startup file of the program that takes them refers to the guard of the
    runtime ([emit_codegen_variant_guard_reference_of_startup]).

    Each reference is one word of data that refers to a symbol that exists to
    make a link fail: the system linker, or the loader of a shared object,
    refuses the object file being emitted unless something defines the symbol.
    To have that effect under a linker that discards unreferenced sections or
    symbols, the words must be emitted right after [Emit.begin_assembly], before
    any other data: they then belong to the data that the startup file refers to
    for every object file whose code it registers (see
    [Asmlink.make_startup_file]).

    Every object file of generated code must contain these references, so that
    the system linker rejects a runtime, or generated code such as a stale
    object file or an archive of cached generic functions, built for other
    settings. The functions of this module that compile an implementation emit
    them, except that the phrases of a toplevel do not refer to the guard of the
    poll-insertion setting, which the program that loads them does not export;
    code that calls [Emit.begin_assembly] itself (the cached generic functions)
    calls this function after it. *)
val emit_codegen_variant_guard_reference : unit -> unit

(** The same references for the startup file of a program, which calls
    [Emit.begin_assembly] itself. The guard of the runtime is referred to under
    both backends here: when every unit of the program comes from the LLVM
    backend, no other object file of the link refers to it. *)
val emit_codegen_variant_guard_reference_of_startup : unit -> unit

(** Emits a definition of the same symbol that is not exported from the shared
    object being linked (whatever assembles the file: the system assembler, the
    internal one or the LLVM backend), for the startup file of a plugin: the
    units of the plugin are then tied to the settings the plugin was linked for,
    while loading it only requires the symbols it shares with the host.
    Comparing those settings with the host's is left to the loader (see
    [Dynlink]), which has to open the plugin before it can read them. The guard
    of the poll-insertion setting is defined with it, in the same way. *)
val emit_codegen_variant_guard_definition : unit -> unit

(** The definition of the guard of the poll-insertion setting alone, for the
    startup file of a plugin that contains no unit. Such a plugin has nothing
    for the loader to compare, and must not vouch for the object files in it:
    without a definition of the guard of the runtime, those that refer to it
    (not the ones of the LLVM backend) need the one of the program that loads
    the plugin. No program exports the guard of its poll-insertion setting, so
    the plugin still defines that one. *)
val emit_poll_insertion_guard_definition : unit -> unit

(** For the startup file of a program: defines
    [caml_startup_codegen_variant_guard], the name of the guard of the runtime
    that the program is linked for. The runtime that starts the program checks
    that it is the name of its own guard: the linker cannot refuse a program
    linked with the runtimes of two variants when one of them is a shared
    library, which defines the guard or starts the program. *)
val emit_codegen_variant_guard_name_of_startup : unit -> unit

(** For the startup file of a program: defines the guard of the poll-insertion
    setting that the program is linked for, and the word
    [caml_startup_poll_insertion], which tells the runtime that setting. A
    program gets more than one domain by default only when its code has polls.
    The guard is not exported, as in a plugin: the definition of one image must
    not vouch for an object file in another. *)
val emit_poll_insertion_of_startup : unit -> unit

type error =
  | Assembler_error of string
  | Binary_emitter_mismatch of string
  | Mismatched_for_pack of Compilation_unit.Prefix.t
  | Asm_generation of string * Emitaux.error

exception Error of error

val report_error : error Format_doc.format_printer

val report_error_doc : error Format_doc.printer

val compile_unit :
  (module Compiler_owee.Unix_intf.S) ->
  output_prefix:string ->
  asm_filename:string ->
  keep_asm:bool ->
  obj_filename:string ->
  may_reduce_heap:bool ->
  ppf_dump:Format.formatter ->
  (unit -> unit) ->
  unit
