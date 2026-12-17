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

/-! File locks belong to the handle: another handle of the same file, in the
same process, does not have the lock. -/

/-- Locks the file in a handle that is dropped at the end: Lean closes it
then, which releases the lock. -/
@[noinline] def lockAndDrop (exclusive : Bool) : IO Unit := do
  IO.FS.withFile "filelocks.tmp" .readWrite fun h => do
    h.lock exclusive
    h.putStrLn "locked"
    h.flush

def main : IO Unit := do
  IO.FS.writeFile "filelocks.tmp" "x"
  let h1 ← IO.FS.Handle.mk "filelocks.tmp" .readWrite
  let h2 ← IO.FS.Handle.mk "filelocks.tmp" .readWrite
  h1.lock
  IO.println s!"exclusive: {← h2.tryLock} \
    {← h2.tryLock (exclusive := false)} {← h1.tryLock}"
  h1.unlock
  IO.println s!"unlocked: {← h2.tryLock}"
  IO.println s!"other: {← h1.tryLock} {← h1.tryLock (exclusive := false)}"
  h2.unlock
  h1.lock (exclusive := false)
  IO.println s!"shared: {← h2.tryLock (exclusive := false)} {← h2.tryLock}"
  h2.unlock
  IO.println s!"one shared: {← h2.tryLock}"
  h1.unlock
  IO.println s!"none: {← h2.tryLock}"
  h2.unlock
  let r ← IO.FS.Handle.mk "filelocks.tmp" .read
  IO.println s!"read only: {← r.tryLock} \
    {← h1.tryLock (exclusive := false)}"
  r.unlock
  r.lock (exclusive := false)
  IO.println s!"read only shared: {← h1.tryLock (exclusive := false)} \
    {← h2.tryLock}"
  IO.println s!"position: {← h1.getLine}"
  -- A lock held by a handle that the program has dropped is not held.
  lockAndDrop true
  lockAndDrop true
  IO.println "locked twice"
  lockAndDrop false
  let h3 ← IO.FS.Handle.mk "filelocks.tmp" .readWrite
  IO.println s!"after a dropped shared lock: {← h3.tryLock}"
