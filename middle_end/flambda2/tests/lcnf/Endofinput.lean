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

/-! The end-of-file indicator of a handle. As in C, a read that returns the
last bytes of a file sets it, and the next `read` or `getLine` then returns
nothing, even if the file has grown. A read of at least as many bytes as C's
buffer contains reads the file whatever the indicator, and `rewind` clears
it. `truncate` on a pipe reports that its argument is invalid. -/

def path := "endofinput.txt"

def text (bytes : ByteArray) : String := (String.fromUTF8! bytes).quote

/-- Opens a file that contains "start", reads it to its end with a read of
100 bytes, and appends "more" to it through another handle. -/
def grown : IO IO.FS.Handle := do
  IO.FS.writeFile path "start"
  let h ← IO.FS.Handle.mk path .read
  let first ← h.read 100
  let other ← IO.FS.Handle.mk path .append
  other.putStr "more"
  other.flush
  IO.print (text first)
  return h

def main : IO Unit := do
  let h ← grown
  IO.println s!", read: {text (← h.read 100)} {text (← h.read 100)}"
  let h ← grown
  IO.println s!", getLine: {repr (← h.getLine)} {repr (← h.getLine)}"
  let h ← grown
  IO.println s!", large read: {text (← h.read 100000)}"
  let h ← grown
  h.rewind
  IO.println s!", rewind: {text (← h.read 100)}"
  let h ← grown
  IO.println s!", empty read: {text (← h.read 0)} {text (← h.read 100)}"
  IO.FS.removeFile path
  let child ← IO.Process.spawn { cmd := "cat", stdin := .piped }
  match ← child.stdin.truncate.toBaseIO with
  | .ok () => IO.println "truncate: no error"
  | .error e => IO.println s!"truncate: {e}"
  child.kill
  discard child.wait
