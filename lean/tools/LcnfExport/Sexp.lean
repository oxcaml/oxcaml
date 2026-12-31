/-
                                OxCaml
                             Jane Street

                          Apache License 2.0

  Copyright (c) 2026 Jane Street Group LLC
  opensource-contacts@janestreet.com

  Parts of this file are derived from Lean 4, which is
  Copyright (c) Microsoft Corporation, Lean FRO, LLC, Amazon.com, Inc. or its
  affiliates, and other contributors, and is released under the Apache
  License, Version 2.0. Those parts have been modified.

  Licensed under the Apache License, Version 2.0 (the "License"); you may
  not use this file except in compliance with the License. You may obtain a
  copy of the License in the file LICENSE in this directory, or at

      http://www.apache.org/licenses/LICENSE-2.0

  Unless required by applicable law or agreed to in writing, software
  distributed under the License is distributed on an "AS IS" BASIS, WITHOUT
  WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied. See the
  License for the specific language governing permissions and limitations
  under the License.
-/

import Lean

/-!
The S-expressions of an `.lcnf` file, and the quoting of the strings and
names that they contain.
-/

open Lean Compiler LCNF

namespace LcnfExport

def quoteBytes (bytes : ByteArray) : String := Id.run do
  let mut out := "\""
  for b in bytes.data do
    if b == 34 then out := out ++ "\\\""
    else if b == 92 then out := out ++ "\\\\"
    else if b >= 32 && b < 127 then out := out.push (Char.ofNat b.toNat)
    else
      out := (out ++ "\\x").push (Nat.digitChar (b.toNat / 16))
        |>.push (Nat.digitChar (b.toNat % 16))
  return out ++ "\""

def quote (s : String) : String := quoteBytes s.toUTF8

/-- A string component of a name. A dot or a backslash is preceded by a
backslash, and `\#` is prepended if the component consists only of digits. -/
def nameComponent (s : String) : String :=
  let escaped := s.foldl (init := "") fun out c =>
    if c == '.' || c == '\\' then (out.push '\\').push c else out.push c
  if !s.isEmpty && s.all Char.isDigit then "\\#" ++ escaped else escaped

/-- A name as text, such that different names give different texts. The
components are separated by dots, and numeric components are written in
decimal. Most names are printed as Lean prints them. -/
def nameText : Name → String
  | .anonymous => "\\@"
  | .str .anonymous s => nameComponent s
  | .str p s => nameText p ++ "." ++ nameComponent s
  | .num .anonymous n => toString n
  | .num p n => nameText p ++ "." ++ toString n

/-- The S-expressions of an `.lcnf` file, with the line breaks of the
file. -/
inductive Sexp where
  /-- Written as it is: a keyword or a number. -/
  | atom (text : String)
  /-- Written between double quotes (see `quoteBytes`). -/
  | str (s : String)
  | bytes (b : ByteArray)
  /-- `(x y z)`. -/
  | list (items : Array Sexp)
  /-- `(xyz)`, for a list of lists. -/
  | packed (items : Array Sexp)
  /-- The items of `head` as in a list, then each item of `body` on a line of
  its own: `(x y\nz\nt)`. -/
  | block (head body : Array Sexp)
  deriving Inhabited

/-- `acc` followed by the text of an S-expression. The text is built by
appending to one string. Joining strings at each level of nesting would copy
the text of a continuation once for every binding before it. -/
partial def Sexp.renderTo (acc : String) : Sexp → String
  | .atom text => acc ++ text
  | .str s => acc ++ quote s
  | .bytes b => acc ++ quoteBytes b
  | .list items => (renderItems " " (acc.push '(') items).push ')'
  | .packed items => (renderItems "" (acc.push '(') items).push ')'
  | .block head body =>
    let acc := renderItems " " (acc.push '(') head
    (body.foldl (fun acc x => x.renderTo (acc.push '\n')) acc).push ')'
where
  renderItems (sep acc : String) (items : Array Sexp) : String :=
    (items.foldl (init := (acc, true)) fun (acc, first) x =>
      (x.renderTo (if first then acc else acc ++ sep), false)).1

/-- The text of an S-expression, followed by a line break. -/
def Sexp.render (x : Sexp) : String := (x.renderTo "").push '\n'

/-- The list of the atom `head` followed by `items`. -/
def Sexp.form (head : String) (items : Array Sexp := #[]) : Sexp :=
  .list (#[.atom head] ++ items)

def Sexp.num [ToString α] (n : α) : Sexp := .atom (toString n)

/-- The name of a declaration, a constructor or a type. -/
def Sexp.name (n : Name) : Sexp := .str (nameText n)

/-- A human-readable name, used as a hint and not as an identifier. -/
def Sexp.hint (n : Name) : Sexp := .str (n.toString (escape := false))

def Sexp.type (e : Expr) : Sexp :=
  match e with
  | .const n _ => .name n
  | _ => .str (toString e)

/-- The version of the format of `.lcnf` files, which the reader checks
(`format_version` in lean/lcnf/lcnf.ml). -/
def formatVersion : Nat := 9

end LcnfExport
