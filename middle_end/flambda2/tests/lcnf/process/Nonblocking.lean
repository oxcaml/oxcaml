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

/-! Reads from standard input in turn with a writer. The program waits for
a line on the FIFO nonblocking.go before each read, prints the result of the
read, and then writes a line to the FIFO nonblocking.ack. The first argument
selects the reads: one getLine (empty), two reads of at most 8 bytes
(partial), or two getLines (line). -/

def main (args : List String) : IO Unit := do
  let mode := args.headD "empty"
  let go ← IO.FS.Handle.mk "nonblocking.go" .read
  let ack ← IO.FS.Handle.mk "nonblocking.ack" .write
  let s ← IO.getStdin
  for _ in [0:if mode == "empty" then 1 else 2] do
    discard go.getLine
    try
      if mode == "partial" then IO.println (← s.read 8)
      else IO.println (repr (← s.getLine))
    catch e => IO.println s!"caught: {e}"
    ack.putStrLn "read"
