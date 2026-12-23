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

(*= OxCaml-Written-By: ai:fable-5.2, ai:opus-5.6
    OxCaml-Review-Status: ai:astra-6.3:high, ai:fable-5.2:xhigh *)

type error = Other_version of { executable : string; found : string list }

exception Error of error

let print () =
  print_endline Lean_toolchain.name;
  raise (Compenv.Exit_with_status 0)

let option =
  ( "-lean-version",
    Arg.Unit print,
    " Print the version of Lean that this compiler needs and exit" )

let numbers =
  Printf.sprintf "%d.%d.%d" Lean_toolchain.major Lean_toolchain.minor
    Lean_toolchain.patch

(* The version that the toolchain reports: [Lean.shortVersionString] in
   [src/Lean/Shell.lean] of Lean's sources. *)
let version =
  if String.equal Lean_toolchain.special_desc "" then numbers
  else numbers ^ "-" ^ Lean_toolchain.special_desc

(* The version that a Lean built from the sources of the toolchain reports. Such
   a build has no description, and is not a release. *)
let version_from_source = numbers ^ "-pre"

(* The fields of the line that [lean --version] prints, which is
   [Lean (version VERSION, TARGET, commit COMMIT, BUILD)]. The target and the
   commit are absent if Lean does not know them. *)
let fields line =
  let prefix = "Lean (version " in
  if String.starts_with ~prefix line && String.ends_with ~suffix:")" line then
    let start = String.length prefix in
    let inside = String.sub line start (String.length line - start - 1) in
    Some (List.map String.trim (String.split_on_char ',' inside))
  else None

let is_needed found =
  match List.map fields found with
  | [ Some (found_version :: others) ] ->
      (String.equal found_version version
      || String.equal found_version version_from_source)
      && List.for_all
           (fun field ->
             let prefix = "commit " in
             (not (String.starts_with ~prefix field))
             || String.equal field (prefix ^ Lean_toolchain.githash))
           others
  | _ -> false

let check found =
  if not (is_needed found) then
    let executable = !Oxcaml_flags.Lean.executable in
    raise (Error (Other_version { executable; found }))

let report_error_doc ppf = function
  | Other_version { executable; found } ->
      let indent = List.map (fun line -> "    " ^ line) in
      Format_doc.pp_print_string ppf
        (String.concat "\n"
           ([
              Printf.sprintf
                "The Lean executable %s is not the version of Lean that this \
                 compiler needs."
                executable;
              "  Found:";
            ]
           @ indent found
           @ [
               "  Needed:";
               Printf.sprintf "    version %s, commit %s" version
                 Lean_toolchain.githash;
               Printf.sprintf
                 "    or version %s, for a Lean built from the sources of that \
                  commit"
                 version_from_source;
               Printf.sprintf
                 "Install the toolchain %s, whose name ocamlopt -lean-version \
                  prints, or name its executable with -lean."
                 Lean_toolchain.name;
             ]))

let () =
  Location.register_error_of_exn (function
    | Error err -> Some (Location.error_of_printer report_error_doc err)
    | _ -> None)

let report_error = Format_doc.compat report_error_doc
