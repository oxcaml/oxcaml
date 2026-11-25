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
    -fdo-metadata, sampled with LBR branch stacks, into an FDO profile (see
    [Fdo_profile]):

      perf record -e cycles:u -j any,u -- ./prog
      oxcaml-fdo-decode -perf-data perf.data -binary ./prog -o prog.fdo

    The samples can also be read from the captured output of perf script
    (-perf-script-output), as the tests' emulator writes it. -dump-trace
    prints the decisions the decoder takes for each sample (see
    [Fdo_sample_decode]) instead of writing a profile, -dump prints a profile,
    and -dump-metadata prints the metadata itself. Positions are stored as
    hashes, so the dumps print hashes unless the executable was compiled with
    -fdo-metadata-names. *)

module Elf_info = Fdo_decode.Elf_info
module Fdo_metadata_decode = Fdo_decode.Fdo_metadata_decode
module Fdo_sample_decode = Fdo_decode.Fdo_sample_decode
module Perf_script = Fdo_decode.Perf_script

let usage =
  "usage: oxcaml-fdo-decode (-o <profile> | -dump-trace) (-perf-data \
   <perf.data> | -perf-script-output <file>) -binary <exe>\n\
  \       oxcaml-fdo-decode -dump <profile> [-binary <exe>]\n\
  \       oxcaml-fdo-decode -dump-metadata -binary <exe>"

let binary = ref ""

let perf_data = ref "perf.data"

let perf_script_output = ref None

let dump_metadata = ref false

let dump_trace = ref false

let output = ref ""

let dump = ref ""

let args =
  [ "-binary", Arg.Set_string binary, "<file>  the profiled executable";
    ( "-perf-data",
      Arg.Set_string perf_data,
      "<file>  the perf profile to decode (default: perf.data)" );
    ( "-perf-script-output",
      Arg.String (fun file -> perf_script_output := Some file),
      "<file>  read the captured output of 'perf script -F\n\
      \     pid,period,brstack --show-mmap-events --show-task-events' instead\n\
      \     of running perf" );
    "-o", Arg.Set_string output, "<file>  the profile to write";
    ( "-dump-trace",
      Arg.Set dump_trace,
      " print the decisions of the decoder for each sample instead of writing \
       a profile" );
    ( "-dump",
      Arg.Set_string dump,
      "<file>  print the profile, with the names of the metadata of -binary if \
       given" );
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
  let executable : Perf_script.Executable.t =
    { path = !binary; address_of_offset = Elf_info.address_of_offset elf }
  in
  match
    match !perf_script_output with
    | None -> Perf_script.collect ~executable ~perf_data:!perf_data ~f
    | Some file ->
      In_channel.with_open_text file (Perf_script.iter_channel ~executable ~f)
  with
  | () -> ()
  | exception Perf_script.Malformed message ->
    Printf.eprintf "%s: %s\n"
      (Option.value !perf_script_output ~default:!perf_data)
      message;
    exit 1

let print_trace elf =
  let metadata = read_metadata elf in
  let decoder = Fdo_sample_decode.create metadata in
  let trace =
    Fdo_sample_decode.trace_printer metadata decoder Format.std_formatter
  in
  iter_samples elf ~f:(fun (sample : Perf_script.Sample.t) ->
      Format.printf "sample@.";
      (* CR-soon yusumez: replace the [ignore] *)
      Fdo_sample_decode.process_sample ~trace decoder
        ~code_byte:(Elf_info.code_byte elf) ~branches:sample.branches ~f:ignore)

let write_profile elf ~filename =
  let metadata : Fdo_metadata_decode.t = read_metadata elf in
  let decoder = Fdo_sample_decode.create metadata in
  let writer = Fdo_profile.Writer.create () in
  Fdo_counter.Position_hash.Tbl.iter
    (Fdo_profile.Writer.add_body writer)
    metadata.body_hashes;
  let taken_branches = ref 0L in
  iter_samples elf ~f:(fun ({ count; branches } : Perf_script.Sample.t) ->
      taken_branches
        := Int64.add !taken_branches
             (Int64.mul count (Int64.of_int (List.length branches)));
      Fdo_sample_decode.process_sample decoder
        ~code_byte:(Elf_info.code_byte elf) ~branches
        ~f:(fun { static; dynamic } ->
          Fdo_profile.Writer.add writer ~static ~dynamic ~count));
  Fdo_profile.Writer.write writer ~filename;
  Printf.eprintf "%s: %Ld taken branches; wrote %s\n" !binary !taken_branches
    filename

let () =
  Arg.parse args
    (fun anon -> raise (Arg.Bad ("unexpected argument " ^ anon)))
    usage;
  if not (String.equal !dump "")
  then
    let name =
      if String.equal !binary ""
      then Fdo_counter.Position_hash.to_string
      else Fdo_metadata_decode.name (read_metadata (Elf_info.read !binary))
    in
    Fdo_profile.print ~name Format.std_formatter
      (Fdo_profile.load ~filename:!dump)
  else (
    if
      String.equal !binary ""
      || not (!dump_metadata || !dump_trace || not (String.equal !output ""))
    then (
      prerr_endline usage;
      exit 2);
    let elf = Elf_info.read !binary in
    match
      if !dump_metadata
      then Fdo_metadata_decode.print Format.std_formatter (read_metadata elf)
      else if !dump_trace
      then print_trace elf
      else write_profile elf ~filename:!output
    with
    | () -> ()
    | exception Elf_info.Malformed message ->
      prerr_endline message;
      exit 1)
