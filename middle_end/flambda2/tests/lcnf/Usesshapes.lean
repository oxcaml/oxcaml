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

import Shapes

/-! Types, functions, constants and initialised state of another module. -/
open Geo

def shapes : List Shape := [.circle 1, .rect 2 3]

def describe (s : Shape) : String :=
  match s with
  | .circle r => s!"circle {r} area {s.area}"
  | .rect w h => s!"rect {w}x{h} area {s.area}"

def doubled : Scale :=
  { unitScale with factor := 2.0, label := unitScale.label ++ "*2" }

initialize registered : List String ← do
  registry.modify ("usesshapes" :: ·)
  registry.get

initialize registrySizeSeen : Nat ← registrySize

def results : List String :=
  shapes.map describe ++
    [ toString (total shapes), toString (doubled.apply 1.5), doubled.label,
      toString ((shapes.map Shape.area).map (· + 1)), toString registered,
      toString registrySizeSeen, toString (Fixed._closed_a 1),
      toString Fixed._closed_b ] ++
    summary
