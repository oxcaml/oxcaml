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

/-! The report of an action of `IO` that may fail, shared by Files and
Processes. -/

def describe : IO.Error → String
  | .alreadyExists f c d => s!"alreadyExists {f} {c} {d}"
  | .noFileOrDirectory f c d => s!"noFileOrDirectory {f} {c} {d}"
  | .inappropriateType f c d => s!"inappropriateType {f} {c} {d}"
  | .permissionDenied f c d => s!"permissionDenied {f} {c} {d}"
  | .invalidArgument f c d => s!"invalidArgument {f} {c} {d}"
  | .unsatisfiedConstraints _ d => s!"unsatisfiedConstraints {d}"
  | .unexpectedEof => "unexpectedEof"
  | .userError s => s!"userError {s}"
  | e => s!"other: {e}"

def attempt (name : String) (x : IO String) : IO Unit := do
  try IO.println s!"{name}: {← x}"
  catch e => IO.println s!"{name}: error {describe e}"
