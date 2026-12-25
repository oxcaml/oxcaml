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

/-! Opens as many handles as the first argument states and keeps them open.
Prints the number of heartbeats that 1000 polls of a running child take. -/

@[noinline] def polling (count : Nat) : IO Unit := do
  let child ← IO.Process.spawn
    { cmd := "cat", stdin := .piped, stdout := .null }
  let start ← IO.getNumHeartbeats
  for _ in [0:count] do
    if (← child.tryWait).isSome then throw (IO.userError "cat exited")
  IO.println ((← IO.getNumHeartbeats) - start)
  child.kill
  discard child.wait

def main (args : List String) : IO Unit := do
  let keep ← (List.range (args.headD "0").toNat!).mapM
    fun _ => IO.FS.Handle.mk "/dev/null" .read
  polling 1000
  for h in keep do h.flush
