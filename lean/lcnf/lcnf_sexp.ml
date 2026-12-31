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

(*= OxCaml-Written-By: ai:opus-5.5
    OxCaml-Review-Status: ai:astra-6.3:high, ai:fable-5.2:xhigh *)

type t =
  { start : int;
    stop : int;
    form : form
  }

and form =
  | Atom of string
  | String of string
  | List of t list

type error =
  | Unterminated_string
  | Invalid_hex_escape
  | Unknown_escape
  | Unclosed_list
  | Unmatched_parenthesis

exception Error of int * int * error

let fail_between start stop error = raise (Error (start, stop, error))

let hex_value c =
  match c with
  | '0' .. '9' -> Some (Char.code c - Char.code '0')
  | 'a' .. 'f' -> Some (Char.code c - Char.code 'a' + 10)
  | 'A' .. 'F' -> Some (Char.code c - Char.code 'A' + 10)
  | _ -> None

(* The top-level s-expressions of [s]. The stack used does not grow with the
   nesting depth of the input. *)
let parse (s : string) : t list =
  let len = String.length s in
  let rec skip i =
    if i < len
    then match s.[i] with ' ' | '\n' | '\t' | '\r' -> skip (i + 1) | _ -> i
    else i
  in
  (* In a string, a quote or a backslash is preceded by a backslash, and [\xHH]
     denotes the byte with hexadecimal code [HH]. *)
  let string_lit start =
    let buf = Buffer.create 16 in
    let rec go i =
      if i >= len
      then fail_between start len Unterminated_string
      else
        match s.[i] with
        | '"' -> { start; stop = i + 1; form = String (Buffer.contents buf) }
        | '\\' -> (
          match if i + 1 < len then Some s.[i + 1] else None with
          | Some (('"' | '\\') as c) ->
            Buffer.add_char buf c;
            go (i + 2)
          | Some 'x' -> (
            let digit j = if j < len then hex_value s.[j] else None in
            match digit (i + 2), digit (i + 3) with
            | Some high, Some low ->
              Buffer.add_char buf (Char.chr ((high * 16) + low));
              go (i + 4)
            | (Some _ | None), _ ->
              fail_between i (min len (i + 4)) Invalid_hex_escape)
          | Some _ | None -> fail_between i (min len (i + 2)) Unknown_escape)
        | c ->
          Buffer.add_char buf c;
          go (i + 1)
    in
    go (start + 1)
  in
  let atom start =
    let rec go j =
      if j < len
      then
        match s.[j] with
        | ' ' | '\n' | '\t' | '\r' | '(' | ')' | '"' -> j
        | _ -> go (j + 1)
      else j
    in
    let stop = go start in
    { start; stop; form = Atom (String.sub s start (stop - start)) }
  in
  (* [items] contains the elements of the innermost open list read so far, in
     reverse order. [enclosing] contains those of the enclosing lists, with the
     offsets of their opening parentheses. *)
  let rec go i ~enclosing ~items =
    let i = skip i in
    if i >= len
    then
      match enclosing with
      | [] -> List.rev items
      | (opening, _) :: _ -> fail_between opening (opening + 1) Unclosed_list
    else
      match s.[i], enclosing with
      | '(', _ -> go (i + 1) ~enclosing:((i, items) :: enclosing) ~items:[]
      | ')', [] -> fail_between i (i + 1) Unmatched_parenthesis
      | ')', (opening, outer) :: enclosing ->
        let list =
          { start = opening; stop = i + 1; form = List (List.rev items) }
        in
        go (i + 1) ~enclosing ~items:(list :: outer)
      | '"', _ ->
        let item = string_lit i in
        go item.stop ~enclosing ~items:(item :: items)
      | _, _ ->
        let item = atom i in
        go item.stop ~enclosing ~items:(item :: items)
  in
  go 0 ~enclosing:[] ~items:[]

(* The number of elements of a list that an outline shows. *)
let outline_length = 8

(* The depth of nested lists that an outline shows. *)
let outline_depth = 2

(* Prints the outline of an s-expression. *)
let rec print_sexp_to_depth depth ppf sexp =
  match sexp.form with
  | Atom s -> Format.pp_print_string ppf s
  | String s -> Format.fprintf ppf "%S" s
  | List [] -> Format.pp_print_string ppf "()"
  | List (_ :: _) when depth <= 0 -> Format.pp_print_string ppf "(...)"
  | List (_ :: _ as l) ->
    let shown = List.filteri (fun i _ -> i < outline_length) l in
    Format.fprintf ppf "(%a%s)"
      (Format.pp_print_list
         ~pp_sep:(fun ppf () -> Format.pp_print_char ppf ' ')
         (print_sexp_to_depth (depth - 1)))
      shown
      (if List.compare_length_with l outline_length > 0 then " ..." else "")

let print_outline = print_sexp_to_depth outline_depth
