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

/-! A child process that reads its standard input to the end sees the end once
the handle that `takeStdin` gave has been dropped. -/

def feed (child : IO.Process.Child { stdin := .piped, stdout := .null })
    (text : String) :
    IO (IO.Process.Child { stdin := .null, stdout := .null }) := do
  let (stdin, child) ← child.takeStdin
  stdin.putStr text
  stdin.flush
  return child

def main : IO Unit := do
  let child ←
    IO.Process.spawn { cmd := "cat", stdin := .piped, stdout := .null }
  let child ← feed child "hello\n"
  IO.println s!"cat: {← child.wait}"
  -- The same from a task, which is not where the child was made.
  let child ←
    IO.Process.spawn { cmd := "cat", stdin := .piped, stdout := .null }
  let fed ← IO.asTask (prio := .dedicated) (feed child "hello\n")
  let child ← IO.ofExcept fed.get
  IO.println s!"task: {← child.wait}"
  -- Dropped while another task already waits for the child.
  let child ←
    IO.Process.spawn { cmd := "cat", stdin := .piped, stdout := .null }
  let (stdin, child) ← child.takeStdin
  let waiting ← IO.asTask (prio := .dedicated) child.wait
  IO.sleep 100
  stdin.putStr "hello\n"
  stdin.flush
  IO.println s!"waiting: {(← IO.wait waiting).toOption}"
