(******************************************************************************
 *                                  OxCaml                                    *
 *                               Jane Street                                  *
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

(** Reads back the [".debug_fdo_metadata"] section of an executable (see
    [Fdo_metadata_format]). *)

(** Raised on a malformed section, with a message. *)
exception Malformed of string

(** The fragments of the section, concatenated. *)
type t = int64 Fdo_metadata_format.t

(** Parses the section, given the executable's [".debug_str"] section for the
    names. Raises [Malformed]. *)
val parse : metadata:string -> debug_str:string option -> t

(** The name of a position hash (recorded with [-fdo-metadata-names]), or the
    hash in hexadecimal. *)
val name : t -> Fdo_counter.Position_hash.t -> string

(** As [Fdo_counter.to_string] prints the counter, if it has names. *)
val counter_to_string : t -> Fdo_counter.Hashed.t -> string

(** Prints each function's entries in metadata order, then the body hashes and
    the dropped counters. Counters are printed as in the dumps of the compiler's
    IRs (see [Fdo_annotation]); addresses and offsets are left out, so that the
    output does not depend on the code layout. *)
val print : Format.formatter -> t -> unit
