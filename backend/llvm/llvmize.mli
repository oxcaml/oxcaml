(******************************************************************************
 *                                  OxCaml                                    *
 *                       Yusuf Onur Üşümez, Jane Street                       *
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
(*= OxCaml-Written-By: human, ai:fable-5.2
    OxCaml-Review-Status: ai:fable-5.2:xhigh *)
[@@@ocaml.warning "+a-40-41-42"]

(* CR yusumez: The interface here is rather confusing since it tries emulating
   [Emit]'s interface. Most of these functions don't do much except update some
   internal state, and [end_assembly] is the one that actually does the bulk of
   the work: it writes the LLVM IR file, then runs opt and llc on it. The names
   don't match what the functions do either: [init] opens the LLVM IR file,
   [open_out] only records where llc's output goes, and [assemble_file] is only
   needed when that output is assembly. *)

val cfg : Cfg_with_layout.t -> unit

val data : Cmm.data_item list -> unit

val begin_assembly : sourcefile:string option -> unit

val end_assembly : unit -> unit

val close_out : unit -> unit

(** With [~obj_filename], llc emits the object file directly, and no assembly
    file is produced. *)
val open_out : asm_filename:string -> obj_filename:string option -> unit

(** Only needed when [open_out] was not given [~obj_filename]. *)
val assemble_file : asm_filename:string -> obj_filename:string -> int

val init : output_prefix:string -> ppf_dump:Format.formatter -> unit
