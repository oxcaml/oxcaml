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

/-! A handle is not closed while it is being read from, even if nothing else
refers to it: here a handle that only the read itself uses, at a time when
the runtime looks for handles that have been dropped. -/

def firstLine : IO String := do
  let child ← IO.Process.spawn {
    cmd := "sh", args := #["-c", "sleep 0.3; echo first; cat > /dev/null"],
    stdin := .piped, stdout := .piped }
  let (stdin, child) ← child.takeStdin
  let line ← child.stdout.getLine
  stdin.putStr "done\n"
  return line

def main : IO Unit := do
  IO.println s!"{(← firstLine).trimAscii}"
  let h ← IO.FS.Handle.mk "pipereads.tmp" .write
  h.putStrLn "written"
  h.flush
  IO.println
    s!"{(← (← IO.FS.Handle.mk "pipereads.tmp" .read).getLine).trimAscii}"
