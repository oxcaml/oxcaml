(*= OxCaml-Written-By: ai:fable-5.2, ai:opus-5.5
    OxCaml-Review-Status: ai:astra-6.3:high, ai:fable-5.2:xhigh *)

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

(** The version of Lean that this runtime corresponds to, which is that of the
    toolchain named in [lean/VERSION], as recorded in the
    [include/lean/version.h] file of that toolchain. *)

(** The major version number: [Lean.version.major]. *)
val major : int

(** The minor version number: [Lean.version.minor]. *)
val minor : int

(** The patch version number: [Lean.version.patch]. *)
val patch : int

(** Whether the toolchain is a release: [Lean.version.isRelease]. *)
val is_release : bool

(** The additional version description, such as ["nightly-2018-03-11"]:
    [Lean.version.specialDesc]. *)
val special_desc : string

(** The Git commit hash of the toolchain: [Lean.githash]. *)
val githash : string

(** Whether the runtime is built for macOS. *)
val is_macos : bool

(** Whether the runtime is built for Linux. *)
val is_linux : bool

(** The target that Lean reports on the machine this runtime is built for. *)
val target : string
