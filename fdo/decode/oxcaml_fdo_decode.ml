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

(*= Decodes a Linux perf profile of an OxCaml executable compiled with
    -fdo-metadata, sampled with LBR branch stacks:

      perf record -e cycles:u -j any,u -- ./prog
      oxcaml-fdo-decode -dump-trace -perf-data perf.data -binary ./prog

    The samples can also be read from captured perf script output
    (-perf-script-output), in link-time addresses, as the tests' emulator
    writes them. -dump-trace prints the decisions the decoder takes for each
    sample (see [Fdo_sample_decode]); -dump-metadata prints the metadata
    itself. Positions are stored as hashes, so the dumps print hashes unless
    the executable was compiled with -fdo-metadata-names. *)

module Elf_info = Fdo_decode.Elf_info
module Fdo_metadata_decode = Fdo_decode.Fdo_metadata_decode
module Fdo_sample_decode = Fdo_decode.Fdo_sample_decode
module Perf_script = Fdo_decode.Perf_script

let usage =
  "usage: oxcaml-fdo-decode -dump-trace (-perf-data <perf.data> | \
   -perf-script-output <file>) -binary <exe>\n\
  \       oxcaml-fdo-decode -dump-metadata -binary <exe>"

let binary = ref ""

let perf_data = ref "perf.data"

let perf_script_output = ref ""

let dump_metadata = ref false

let dump_trace = ref false

let args =
  [ "-binary", Arg.Set_string binary, "<file>  the profiled executable";
    ( "-perf-data",
      Arg.Set_string perf_data,
      "<file>  the perf profile to decode (default: perf.data)" );
    ( "-perf-script-output",
      Arg.Set_string perf_script_output,
      "<file>  read captured 'perf script -F period,ip,brstack' output, in\n\
      \     link-time addresses, instead of running perf" );
    ( "-dump-trace",
      Arg.Set dump_trace,
      " print the decisions of the decoder for each sample" );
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

let iter_samples elf ~f =
  if String.equal !perf_script_output ""
  then
    Perf_script.collect
      ~executable:
        { path = !binary; address_of_offset = Elf_info.address_of_offset elf }
      ~perf_data:!perf_data ~f
  else (
    if Elf_info.is_pie elf
    then
      Printf.eprintf
        "Warning: %s is position-independent; the addresses of the captured \
         perf script output are used as they are.\n"
        !binary;
    In_channel.with_open_text !perf_script_output (fun ic ->
        Perf_script.iter_channel ic ~f))

let print_trace elf =
  let metadata = read_metadata elf in
  let decoder = Fdo_sample_decode.create metadata in
  let trace =
    Fdo_sample_decode.trace_printer metadata decoder Format.std_formatter
  in
  iter_samples elf ~f:(fun (sample : Perf_script.Sample.t) ->
      Format.printf "sample@.";
      Fdo_sample_decode.process_sample ~trace decoder
        ~code_byte:(Elf_info.code_byte elf) ~branches:sample.branches ~f:ignore)

let () =
  Arg.parse args
    (fun anon -> raise (Arg.Bad ("unexpected argument " ^ anon)))
    usage;
  if String.equal !binary "" || not (!dump_metadata || !dump_trace)
  then (
    prerr_endline usage;
    exit 2);
  let elf = Elf_info.read !binary in
  if !dump_metadata
  then Fdo_metadata_decode.print Format.std_formatter (read_metadata elf)
  else print_trace elf
