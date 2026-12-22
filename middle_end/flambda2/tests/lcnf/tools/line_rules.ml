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

type t =
  | Replace of Str.regexp * string
  | Drop of Str.regexp

let replace regexp text = Replace (regexp, text)

let read file name =
  In_channel.with_open_text file In_channel.input_lines
  |> List.filter_map (fun line ->
      let line = String.trim line in
      if String.equal line "" || line.[0] = '#'
      then None
      else
        let rule owner =
          if String.equal owner name then Option.some else fun _ -> None
        in
        try
          Scanf.sscanf line "%s replace %S %S%!" (fun owner regexp text ->
              rule owner (Replace (Str.regexp regexp, text)))
        with Scanf.Scan_failure _ | End_of_file -> (
          try
            Scanf.sscanf line "%s drop %S%!" (fun owner regexp ->
                rule owner (Drop (Str.regexp regexp)))
          with Scanf.Scan_failure _ | End_of_file ->
            Inputs.fail "%s: cannot read the rule %S" file line))

let matches regexp line =
  match Str.search_forward regexp line 0 with
  | (_ : int) -> true
  | exception Not_found -> false

let apply rules line =
  let dropped =
    List.exists
      (function Drop regexp -> matches regexp line | Replace _ -> false)
      rules
  in
  if dropped
  then None
  else
    Some
      (List.fold_left
         (fun line -> function
           | Replace (regexp, text) -> Str.global_replace regexp text line
           | Drop _ -> line)
         line rules)
