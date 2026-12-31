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

/-! A standard stream of a child that is `null` is the null device. The child
can read its standard output and its standard error as well as write them,
and can only read its standard input. -/

def main : IO Unit := do
  let child ← IO.Process.spawn {
    cmd := "sh", args := #["-c", "cat <&1; echo \"read output: $?\" >&2"],
    stdin := .null, stdout := .null, stderr := .piped }
  IO.print (← child.stderr.readToEnd)
  IO.println s!"exit code {← child.wait}"
  let child ← IO.Process.spawn {
    cmd := "sh", args := #["-c", "cat <&2; echo \"read error: $?\""],
    stdin := .null, stdout := .piped, stderr := .null }
  IO.print (← child.stdout.readToEnd)
  IO.println s!"exit code {← child.wait}"
  let child ← IO.Process.spawn {
    cmd := "sh",
    args := #["-c", "cat; echo \"read input: $?\"; \
      if (echo x >&0) 2> /dev/null; then echo writable; else echo read-only; \
      fi"],
    stdin := .null, stdout := .piped }
  IO.print (← child.stdout.readToEnd)
  IO.println s!"exit code {← child.wait}"
