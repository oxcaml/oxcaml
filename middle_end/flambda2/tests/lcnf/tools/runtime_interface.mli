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

(** The interface of the Lean runtime: the values of the module [Lean_runtime],
    read from its compiled interface. *)

(** The interface of a Lean runtime, as {!read} returns it: the type of each of
    its values. *)
type t

(** Reads the compiled interface [lean_runtime.cmi]. Reports the error and exits
    with the status 2 if the file cannot be read. *)
val read : string -> t

(** Whether the runtime defines a value of this name. Primitives do not count.
*)
val defines : t -> string -> bool

(** The functions of the runtime that Lean code can name, in the order of their
    names: the functions named [lean_...], and those named after the functions
    of C's mathematical library that Lean uses. *)
val functions_for_lean : t -> string list

(** How the compiler must pass each parameter of a value of the runtime, then
    how the value returns its result, if the runtime defines the value. A
    representation is ["value"], or the name of the unboxed type: ["int#"],
    ["int64#"], ["nativeint#"], ["float#"], ["float32#"], or the name that the
    interface uses for another unboxed type. *)
val representations : t -> string -> string list option

(** The representation of every type that is not unboxed. *)
val value : string

(** The type of a value of the runtime, as OxCaml prints it. *)
val printed_type : t -> string -> string
