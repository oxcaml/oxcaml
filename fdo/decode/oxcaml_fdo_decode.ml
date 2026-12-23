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

(* The FDO tool for OxCaml executables. For now, it prints the FDO metadata of
   an executable compiled with -fdo-metadata (see [Fdo_metadata_decode]):

   oxcaml-fdo-decode -dump-metadata -binary ./prog

   Positions are stored as hashes, so the dump prints hashes unless the
   executable was compiled with -fdo-metadata-names. *)
(* CR-someday yusumez: Add a README.md (probably under fdo/) that describes how
   to use FDO. *)

module Elf_info = Fdo_decode.Elf_info
module Fdo_metadata_decode = Fdo_decode.Fdo_metadata_decode

let usage = "usage: oxcaml-fdo-decode -dump-metadata -binary <exe>"

let binary = ref ""

let dump_metadata = ref false

let args =
  [ "-binary", Arg.Set_string binary, "<file>  the executable";
    ( "-dump-metadata",
      Arg.Set dump_metadata,
      " print the FDO metadata of -binary and exit" ) ]

type mode = Dump_metadata

(* The mode the arguments select, or [None] if they are incomplete. *)
let mode () =
  if String.equal !binary ""
  then None
  else if !dump_metadata
  then Some Dump_metadata
  else None

(* Raised, with a message for the user, on an error that ends the program. *)
exception Error of string

let error fmt = Printf.ksprintf (fun message -> raise (Error message)) fmt

let read_metadata elf =
  let filename = Elf_info.filename elf in
  match Elf_info.section_body elf Fdo_metadata_format.section_name with
  | None ->
    error "%s has no %s section; compile it with -fdo-metadata." filename
      Fdo_metadata_format.section_name
  | Some metadata -> (
    match
      Fdo_metadata_decode.parse ~metadata
        ~debug_str:(Elf_info.section_body elf ".debug_str")
    with
    | metadata -> metadata
    | exception Fdo_metadata_decode.Malformed message ->
      error "%s: malformed %s section: %s" filename
        Fdo_metadata_format.section_name message)

let run = function
  | Dump_metadata ->
    Fdo_metadata_decode.print Format.std_formatter
      (read_metadata (Elf_info.read !binary))

let () =
  Arg.parse args
    (fun anon -> raise (Arg.Bad ("unexpected argument " ^ anon)))
    usage;
  match mode () with
  | None ->
    prerr_endline usage;
    exit 2
  | Some mode -> (
    match run mode with
    | () -> ()
    | exception (Error message | Elf_info.Error message | Sys_error message) ->
      prerr_endline message;
      exit 1)
