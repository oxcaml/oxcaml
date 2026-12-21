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

let fail fmt =
  Printf.ksprintf
    (fun message ->
      prerr_endline ("lean_test: " ^ message);
      exit 2)
    fmt

let required ~usage = function Some value -> value | None -> fail "%s" usage

let extension = ".lcnf"

let lcnf_files arguments =
  List.concat_map
    (fun argument ->
      if Sys.is_directory argument
      then
        Sys.readdir argument |> Array.to_list
        |> List.filter (fun file -> Filename.check_suffix file extension)
        |> List.sort String.compare
        |> List.map (Filename.concat argument)
      else [argument])
    arguments

let unit_name file =
  let name = Filename.basename file in
  if Filename.check_suffix name extension
  then Filename.chop_suffix name extension
  else
    fail "%s is not an LCNF file: its name does not end with %s" file extension

let read_unit file =
  try Lcnf.read_file file
  with Lcnf.Error _ as error ->
    Location.report_exception Format.err_formatter error;
    exit 2

let is_name_char = function
  | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '_' -> true
  | _ -> false

let is_space = function ' ' | '\t' | '\r' -> true | _ -> false

let listed file =
  In_channel.with_open_text file In_channel.input_lines
  |> List.filter_map (fun line ->
      let length = String.length line in
      let rec skip accepts i =
        if i < length && accepts line.[i] then skip accepts (i + 1) else i
      in
      let name_end = skip is_name_char 0 in
      let text_start = skip is_space name_end in
      if name_end = 0 || (name_end < length && text_start = name_end)
      then None
      else
        Some
          ( String.sub line 0 name_end,
            String.sub line text_start (length - text_start) ))
