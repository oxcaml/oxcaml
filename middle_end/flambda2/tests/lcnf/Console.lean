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

/-! Standard input, redirected standard streams, streams made from handles,
temporary files and locks. Standard input comes from
Console.stdin. -/

partial def readLines (s : IO.FS.Stream) (acc : Array String) :
    IO (Array String) := do
  let line ← s.getLine
  if line.isEmpty then pure acc else readLines s (acc.push line)

def main : IO Unit := do
  let stdin ← IO.getStdin
  IO.println s!"first {repr (← stdin.getLine)}"
  let bytes ← stdin.read 5
  IO.println s!"read {bytes.size} {String.fromUTF8! bytes}"
  let rest ← readLines stdin #[]
  IO.println s!"rest {repr rest}"
  IO.println s!"at end {repr (← stdin.getLine)} {(← stdin.read 3).size}"
  IO.println s!"stdin tty {← stdin.isTty}"
  -- Standard output redirected to a buffer.
  let (out, result) ← IO.FS.withIsolatedStreams (isolateStderr := true) do
    IO.println "captured"
    IO.eprintln "captured too"
    pure 7
  IO.println s!"isolated {repr out} {result}"
  -- A stream made from a handle.
  let (h, path) ← IO.FS.createTempFile
  let s := IO.FS.Stream.ofHandle h
  s.putStrLn "alpha"
  s.putStrLn "beta"
  s.flush
  h.rewind
  IO.println s!"from handle {repr (← readLines s #[])}"
  h.lock
  h.unlock
  IO.println s!"try lock {← h.tryLock}"
  h.unlock
  IO.println s!"temp tty {← h.isTty}"
  IO.println s!"temp exists {← path.pathExists}"
  IO.FS.removeFile path
  let dir ← IO.FS.createTempDir
  IO.println s!"temp dir {← dir.isDir}"
  IO.FS.removeDir dir
  -- Writing through a redirected standard output.
  let old ← IO.setStdout (IO.FS.Stream.ofHandle h)
  IO.println "into the removed temporary file"
  let _ ← IO.setStdout old
  IO.println "back"
