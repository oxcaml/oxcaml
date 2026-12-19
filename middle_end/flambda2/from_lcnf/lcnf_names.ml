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

let unit_name_of_module module_name =
  String.concat "__" (String.split_on_char '.' module_name)
  |> String.capitalize_ascii

let unit_of_name name =
  Compilation_unit.create Compilation_unit.Prefix.empty
    (Compilation_unit.Name.of_string name)

(* The result is a sequence of codes: a letter or a digit, ["__"], ["_u"] and
   ["_x"] followed by two hexadecimal digits. No code is a prefix of another, so
   the result is read back from the left in one way only, and an underscore
   followed by a character other than [_], [u] and [x] does not start a code. *)
let mangle name =
  let buf = Buffer.create (String.length name) in
  String.iter
    (fun c ->
      match c with
      | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' -> Buffer.add_char buf c
      | '.' -> Buffer.add_string buf "__"
      | '_' -> Buffer.add_string buf "_u"
      | _ -> Printf.bprintf buf "_x%02x" (Char.code c))
    name;
  Buffer.contents buf

(* After ["lean_"], the symbols that are not those of a declaration have, after
   the mangled name or instead of it, an underscore followed by a character that
   does not start a code. *)

let symbol unit name = Symbol.create unit (Linkage_name.of_string name)

let closure_symbol unit name = symbol unit ("lean_" ^ mangle name)

let constant_symbol unit name = symbol unit ("lean_" ^ mangle name ^ "_value")

let erased_symbol unit = symbol unit "lean_erased_closure"

let cells_symbol unit = symbol unit "lean_closed_terms"

let unset_symbol unit = symbol unit "lean_closed_term_unset"

let string_symbol unit index =
  symbol unit (Printf.sprintf "lean_string_%d" index)
