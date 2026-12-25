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

import Initmetadefs
import Initmetabuiltin

/-! A file without `module` runs every initialiser that it declares, in the
order of the declarations, whether or not the initialiser is marked `meta`.
So does a file without `module` that it imports. (Under `module`, the
program does not run an action marked `meta`: see driver/meta_initialisers.t.
The rules of these tests do not compile a file under `module`.) -/

meta initialize note "an action marked meta"

initialize note "an action"

meta initialize size : Nat ← do note "a constant marked meta"; pure (count + 1)

@[init] meta def markedHere : IO Unit :=
  note s!"an action with [init] marked meta ({size})"

initialize note "the last action"

def main : IO Unit := do
  for line in ← log.get do IO.println line
  IO.println s!"{count} {size}"
