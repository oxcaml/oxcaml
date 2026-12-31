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

/-! A known issue ("The order of two `[init]` actions" in
lean/doc/LEAN-KNOWN-ISSUES.md). The macro makes Lean compile `second` before
`first`, and the command `attribute` then gives `second` its attribute after
`first` has its own. Lean runs the initialisers in the order of compilation: the
program that it builds prints `second`, `first`, `main`. The order of the
attributes and the positions of the declarations, which are all that Lean
stores, both put `first` before `second`, and the program that OxCaml builds
runs them in that order. Initswapped.stdout.expected contains its output. -/

macro "later " a:command " after " b:command : command =>
  `($b:command $a:command)

later @[init] def first : IO Unit := IO.println "first"
  after def second : IO Unit := IO.println "second"

attribute [init] second

def main : IO Unit := IO.println "main"
