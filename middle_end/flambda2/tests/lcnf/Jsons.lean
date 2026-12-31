/-
                                   OxCaml
                                Jane Street

                                MIT License

  Copyright (c) 2026 Jane Street Group LLC
  opensource-contacts@janestreet.com

  Permission is hereby granted, free of charge, to any person obtaining a
  copy of this software and associated documentation files (the "Software"),
  to deal in the Software without restriction, including without limitation
  the rights to use, copy, modify, merge, publish, distribute, sublicense,
  and/or sell copies of the Software, and to permit persons to whom the
  Software is furnished to do so, subject to the following conditions:

  The above copyright notice and this permission notice shall be included
  in all copies or substantial portions of the Software.

  THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
  IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
  FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL
  THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
  LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING
  FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER
  DEALINGS IN THE SOFTWARE.
-/

import Lean.Data.Json

/-! Lean's own JSON library: parsing, printing, and derived encoders and
decoders. -/

open Lean

structure Point where
  x : Int
  y : Int
  label : Option String
  deriving ToJson, FromJson, Repr

inductive Item where
  | leaf (name : String) (weight : Nat)
  | group (name : String) (items : List Item)
  deriving ToJson, FromJson, Repr

def inputs : List String :=
  [ "{\"a\": [1, 2.5, -3e2, true, null], \"b\": {\"c\": \"d\\n\\u00e9\"}}",
    "[1, 2, [3, [4, [5]]]]",
    "{\"x\": 1, \"y\": -2, \"label\": \"p\"}",
    "{\"x\": 1}",
    "[1, 2",
    "123456789012345678901234567890",
    "\"\\ud83d\\ude00\"" ]

def roundTrip (s : String) : String :=
  match Json.parse s with
  | .ok j => j.compress
  | .error e => s!"error: {e}"

def decodePoint (s : String) : String :=
  match Json.parse s >>= fromJson? (α := Point) with
  | .ok p => toString (repr p)
  | .error e => s!"error: {e}"

def tree : Item :=
  .group "root"
    [.leaf "a" 1, .group "sub" [.leaf "b" 2, .leaf "c" 3], .leaf "d" 4]

def results : List String :=
  inputs.map roundTrip ++ inputs.map decodePoint ++
    [ (toJson tree).compress, (toJson tree).pretty,
      toString (repr (fromJson? (α := Item) (toJson tree))),
      (toJson ({ x := 3, y := -4, label := none } : Point)).compress,
      toString ((Json.parse "{\"k\": [10, 20]}").toOption.bind
        (·.getObjVal? "k" |>.toOption) |>.map (·.compress)) ]
