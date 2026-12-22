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

(* Prints a Lean module whose declarations are named after the keywords of
   OxCaml and the types of its initial environment, for reserved_names.t:
   reserved_names LEXER (types | values). The keywords are the string literals
   of the source of the lexer, LEXER, that [Lexer.is_keyword] accepts, and the
   types are those that [Predef] enumerates. *)

(* The string literals of [source] that are made of the characters of lowercase
   identifiers. *)
let literals source =
  let is_ident_char = function
    | 'a' .. 'z' | '0' .. '9' | '_' | '\'' -> true
    | _ -> false
  in
  let len = String.length source in
  let rec scan i found =
    if i >= len
    then found
    else if not (Char.equal source.[i] '"')
    then scan (i + 1) found
    else
      let rec stop j =
        if j < len && is_ident_char source.[j] then stop (j + 1) else j
      in
      let j = stop (i + 1) in
      if j < len && Char.equal source.[j] '"'
      then scan (j + 1) (String.sub source (i + 1) (j - i - 1) :: found)
      else scan (i + 1) found
  in
  scan 0 []

let predefined_types () =
  let add id (_ : Types.type_declaration) names = Ident.name id :: names in
  Predef.build_initial_env add
    (fun _ _ names -> names)
    (fun _ _ names -> names)
    []
  |> Predef.add_simd_stable_extension_types add
  |> Predef.add_simd_beta_extension_types add
  |> Predef.add_simd_alpha_extension_types add
  |> Predef.add_small_number_extension_types add
  |> Predef.add_small_number_beta_extension_types add
  |> Predef.add_or_null add
  |> Predef.add_runtime_metaprogramming_types add

(* A Lean name whose OxCaml identifier is [name]: [name] with its first letters
   in upper case. No declaration of Lean's libraries has such a name. *)
let lean name =
  let is_letter = function 'a' .. 'z' -> true | _ -> false in
  let rec letters i =
    if i < String.length name && is_letter name.[i] then letters (i + 1) else i
  in
  let n = letters 0 in
  String.uppercase_ascii (String.sub name 0 n)
  ^ String.sub name n (String.length name - n)

let () =
  let source = In_channel.with_open_bin Sys.argv.(1) In_channel.input_all in
  Lexer.init ();
  let keywords =
    List.sort_uniq String.compare
      (List.filter Lexer.is_keyword (literals source))
  in
  if List.length keywords < 60
  then (
    Printf.eprintf "%s: found %d keywords, expected at least 60\n" Sys.argv.(1)
      (List.length keywords);
    exit 1);
  match Sys.argv.(2) with
  | "types" ->
    List.iter
      (fun name -> Printf.printf "inductive «%s» where | a | b\n" (lean name))
      (List.sort_uniq String.compare (keywords @ predefined_types ()));
    print_string "structure Fields where\n";
    List.iter (fun name -> Printf.printf "  «%s» : Nat\n" (lean name)) keywords;
    print_string "def text : String := \"text\"\n"
  | _ ->
    List.iter
      (fun name ->
        let name = lean name in
        Printf.printf "def «%s» : Nat := 0\n" name;
        Printf.printf "def variable_%s («%s» : Type) (x : «%s») : «%s» := x\n"
          name name name name)
      keywords
