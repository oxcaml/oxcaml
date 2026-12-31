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

/-! File locks belong to the handle. Another handle on the same file, in the
same process, does not hold the lock. -/

/-- Locks the file through a handle that is dropped at the end. Lean closes
the handle at that point, which releases the lock. -/
@[noinline] def lockAndDrop (exclusive : Bool) : IO Unit := do
  IO.FS.withFile "filelocks.tmp" .readWrite fun h => do
    h.lock exclusive
    h.putStrLn "locked"
    h.flush

/-- The same for any file, with an exclusive lock. -/
@[noinline] def dropLocked (file : String) : IO Unit := do
  IO.FS.withFile file .readWrite fun h => do
    h.lock
    h.putStrLn "locked"
    h.flush

/-- Whether `b` can acquire the lock on a file while another handle holds
it. -/
@[noinline] def tryWhileHeld (b : IO.FS.Handle) : IO Bool := do
  IO.FS.withFile "filelocks.try" .readWrite fun a => do
    a.lock
    let taken ← b.tryLock
    a.flush
    return taken

def main : IO Unit := do
  -- A lock is released once the handle holding it is dropped. This check
  -- comes first, so that no other handle holds a lock at the time.
  IO.FS.writeFile "filelocks.try" "x"
  let b ← IO.FS.Handle.mk "filelocks.try" .readWrite
  let taken ← tryWhileHeld b
  IO.println s!"while held, then dropped: {taken} {← b.tryLock}"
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
  -- A child waits for the lock held by a dropped handle.
  IO.FS.writeFile "filelocks.child" "x"
  dropLocked "filelocks.child"
  let child ← IO.Process.spawn
    { cmd := "flock", args := #["-w", "5", "filelocks.child", "true"] }
  IO.println s!"child takes a dropped lock: {← child.wait}"
  -- A task needs the lock held by a handle that the main thread has dropped,
  -- while the main thread is blocked opening a FIFO that the task opens
  -- afterwards.
  try IO.FS.removeFile "filelocks.fifo" catch _ => pure ()
  discard <| IO.Process.output { cmd := "mkfifo", args := #["filelocks.fifo"] }
  IO.FS.writeFile "filelocks.cross" "x"
  dropLocked "filelocks.cross"
  let task ← IO.asTask (prio := .dedicated) do
    IO.sleep 75
    dropLocked "filelocks.cross"
    IO.FS.writeFile "filelocks.fifo" "lock taken\n"
  let fifo ← IO.FS.Handle.mk "filelocks.fifo" .read
  IO.println s!"across threads: {(← fifo.getLine).trimAscii}"
  IO.ofExcept (← IO.wait task)
