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

(** The version of Lean that this runtime goes with.

    It is the version named in [middle_end/flambda2/from_lcnf/lean-toolchain],
    whose libraries are compiled against this runtime and whose compiler
    interfaces the exporter uses. The values are those of that toolchain's
    [include/lean/version.h], which [lean --version] prints; they change
    together with that file. The test [Versions.lean] compares them with the
    toolchain in use. *)

let major = 4

let minor = 38

let patch = 0

let is_release = false

let special_desc = "nightly-2026-12-14"

let githash = "253896bd3a512273d1a65f9a2c1e137725feff79"

(** The version of Darwin in the target of that toolchain's builds for macOS. *)
let darwin_version = "24.6.0"

(** The target that Lean reports on the machine this runtime is built for (see
    [Lean_target], which the build generates): the triple of Lean's own build
    for that machine. *)
let target =
  let architecture, system = Lean_target.architecture, Lean_target.system in
  let is_macos = String.equal system "macosx" in
  let architecture =
    match architecture with
    | "amd64" -> "x86_64"
    | "arm64" -> if is_macos then "arm64" else "aarch64"
    | other -> other
  in
  if is_macos
  then architecture ^ "-apple-darwin" ^ darwin_version
  else if String.starts_with ~prefix:"linux" system
  then architecture ^ "-unknown-linux-gnu"
  else architecture ^ "-unknown-" ^ system
