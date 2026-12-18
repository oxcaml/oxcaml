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

/-! An attempt by a pool task to create an array with more elements than can
be allocated ends the program with status 1, after printing the message in
Taskoutofmemory.stderr.expected on standard error. The behaviour is the same
as on the main thread. -/

def main : IO Unit := do
  IO.println "before"
  -- Not a constant, so that the compiler cannot compute it.
  let exponent ← IO.mkRef 64
  let task ← IO.asTask do
    let a : Array Nat := Array.emptyWithCapacity (2 ^ (← exponent.get))
    IO.println s!"not reached: {(a.push 1).size}"
  while !(← IO.hasFinished task) do IO.sleep 1
  IO.println "not reached either"
