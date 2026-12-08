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

let read_metadata elf =
  let filename = Elf_info.filename elf in
  match Elf_info.section_body elf Fdo_metadata_format.section_name with
  | None ->
    Printf.eprintf "%s has no %s section; compile it with -fdo-metadata.\n"
      filename Fdo_metadata_format.section_name;
    exit 1
  | Some metadata -> (
    match
      Fdo_metadata_decode.parse ~metadata
        ~debug_str:(Elf_info.section_body elf ".debug_str")
    with
    | metadata -> metadata
    | exception Fdo_metadata_decode.Malformed message ->
      Printf.eprintf "%s: malformed %s section: %s\n" filename
        Fdo_metadata_format.section_name message;
      exit 1)

let () =
  Arg.parse args
    (fun anon -> raise (Arg.Bad ("unexpected argument " ^ anon)))
    usage;
  if (not !dump_metadata) || String.equal !binary ""
  then (
    prerr_endline usage;
    exit 2);
  match
    Fdo_metadata_decode.print Format.std_formatter
      (read_metadata (Elf_info.read !binary))
  with
  | () -> ()
  | exception Elf_info.Malformed message ->
    prerr_endline message;
    exit 1
