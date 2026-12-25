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

import Std.Sync.Mutex

/-! Many tasks wait for one mutex, and then for one condition variable. With
OxCaml a task that waits does not occupy a thread of the pool, so all the
tasks wait at the same time. The time that a task takes to start and to join
the others must not depend on how many are already waiting. If it did, this
test would time out. -/

open Std

def waitAll (tasks : List (Task (Except IO.Error α))) : IO (List α) :=
  tasks.mapM fun task => do IO.ofExcept (← IO.wait task)

/-- `main` holds a mutex while it starts the tasks. Each task adds to a
number once it holds the mutex. -/
def queued (tasks : Nat) : IO Nat := do
  let mutex ← BaseMutex.new
  let total ← IO.mkRef 0
  mutex.lock
  let adding ← (List.range tasks).mapM fun _ => IO.asTask do
    mutex.lock
    total.modify (· + 1)
    mutex.unlock
  mutex.unlock
  discard <| waitAll adding
  total.get

/-- Each task waits for a condition variable until `main` has set a flag,
which it does after it has started all the tasks. -/
def released (tasks : Nat) : IO Nat := do
  let flag ← Mutex.new false
  let changed ← Condvar.new
  let total ← IO.mkRef 0
  let waiting ← (List.range tasks).mapM fun _ => IO.asTask do
    flag.atomicallyOnce changed get (pure ())
    total.modify (· + 1)
  flag.atomically (set true)
  changed.notifyAll
  discard <| waitAll waiting
  total.get

def main : IO Unit := do
  IO.println s!"queued {← queued 40000}"
  IO.println s!"released {← released 40000}"
