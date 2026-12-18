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
import Std.Sync.RecursiveMutex
import Std.Sync.SharedMutex
import Std.Sync.Barrier
import Std.Sync.Channel

/-! Locks and condition variables: `Std.Mutex`, `Std.Condvar`,
`Std.RecursiveMutex` and `Std.SharedMutex`, with the barriers and channels
that are built on them. A task that tries a lock held by `main`, or that
waits where Lean blocks its thread until another task of the pool has run,
has a dedicated thread. -/

open Std

def waitAll (tasks : List (Task (Except IO.Error α))) : IO (List α) :=
  tasks.mapM fun task => do IO.ofExcept (← IO.wait task)

/-- The result of `act` on a thread of its own. The caller only waits for the
task once its thread has started it. With OxCaml, a thread that waits for a
task that has not started runs the task itself, and a recursive mutex held by
that thread would then be granted to the task. -/
def elsewhere (act : BaseIO α) : IO α := do
  let started : IO.Promise Unit ← IO.Promise.new
  let task ← IO.asTask (prio := .dedicated) do
    started.resolve ()
    act
  discard <| IO.wait started.result?
  IO.ofExcept (← IO.wait task)

/-- Whether `lock` succeeds on another thread, which then calls `unlock`. -/
def tryElsewhere (lock : BaseIO Bool) (unlock : BaseIO Unit) : IO Bool :=
  elsewhere do
    let locked ← lock
    if locked then unlock
    return locked

/-- Tasks of the pool add to a number under a mutex. -/
def counted (tasks steps : Nat) : IO Nat := do
  let total ← Mutex.new 0
  let adding ← (List.range tasks).mapM fun _ => IO.asTask do
    for _ in [0:steps] do
      total.atomically (modify (· + 1))
  discard <| waitAll adding
  total.atomically get

/-- A task of the pool holds a mutex while it waits for a promise, and more
tasks than the pool has threads ask for the mutex in the meantime. Those
tasks must not prevent the pool from continuing the task that holds it. -/
def heldAcrossWait (tasks : Nat) : IO Nat := do
  let total ← Mutex.new 0
  let locked : IO.Promise Unit ← IO.Promise.new
  let release : IO.Promise Unit ← IO.Promise.new
  let holder ← IO.asTask do
    total.atomically do
      locked.resolve ()
      discard <| IO.wait release.result?
      modify (· + 1000)
  discard <| IO.wait locked.result?
  let asking ← (List.range tasks).mapM fun _ => IO.asTask do
    total.atomically (modify (· + 1))
  IO.sleep 50
  release.resolve ()
  discard <| waitAll (holder :: asking)
  total.atomically get

/-- Takes a number from the list, after waiting until there is one. -/
def take (items : Mutex (List Nat)) (added : Condvar) : IO Nat :=
  items.atomicallyOnce added (return !(← get).isEmpty) do
    match ← get with
    | item :: rest =>
      set rest
      return item
    | [] => return 0

/-- Every number added to the list is taken by one of the waiting tasks. -/
def handedOver (tasks : Nat) : IO Nat := do
  let items ← Mutex.new ([] : List Nat)
  let added ← Condvar.new
  let taking ← (List.range tasks).mapM fun _ => IO.asTask (take items added)
  IO.sleep 20
  for i in [0:tasks] do
    items.atomically (modify ((i + 1) :: ·))
    added.notifyOne
  return (← waitAll taking).foldl (· + ·) 0

/-- A task holds a recursive mutex while it waits, and then locks it again.
The state is marked as busy in the meantime. Returns the number that the
tasks have added to, and how many of the other tasks held the mutex while
the state was busy. -/
def recursiveAcrossWait (tasks : Nat) : IO (Nat × Nat) := do
  let state ← RecursiveMutex.new (0, false)
  let intruders ← IO.mkRef 0
  let locked : IO.Promise Unit ← IO.Promise.new
  let release : IO.Promise Unit ← IO.Promise.new
  let holder ← IO.asTask do
    state.atomically do
      modify fun (total, _) => (total, true)
      locked.resolve ()
      discard <| IO.wait release.result?
      state.atomically (modify fun (total, _) => (total + 1000, false))
  discard <| IO.wait locked.result?
  let asking ← (List.range tasks).mapM fun _ => IO.asTask do
    state.atomically do
      if (← get).2 then intruders.modify (· + 1)
      modify fun (total, busy) => (total + 1, busy)
  IO.sleep 50
  release.resolve ()
  discard <| waitAll (holder :: asking)
  return ((← state.atomically get).1, ← intruders.get)

/-- Returns a task that adds to `total` once a promise is dropped, which is
when this function returns. -/
@[noinline] def addWhenDropped (total : Mutex Nat) : BaseIO (Task Unit) := do
  let promise : IO.Promise Unit ← IO.Promise.new
  BaseIO.mapTask (sync := true) (t := promise.result?) fun _ =>
    total.atomically (modify (· + 1))

/-- A promise is dropped before a mutex is locked. OxCaml only finds that the
promise was dropped while the mutex is held. The thread that holds the mutex
must then not run the task that depends on the promise, which would wait for
the mutex. -/
def droppedBeforeLock : IO Nat := do
  let total ← Mutex.new 0
  let added ← addWhenDropped total
  let release : IO.Promise Unit ← IO.Promise.new
  let releasing ← IO.asTask do
    IO.sleep 200
    release.resolve ()
  total.atomically do
    discard <| IO.wait release.result?
    modify (· + 10)
  IO.wait added
  discard <| waitAll [releasing]
  total.atomically get

@[noinline] def share (a : α) : α := ShareCommon.shareCommon a

def main : IO Unit := do
  IO.println s!"counted {← counted 8 1000}"
  -- The plain mutex.
  let mutex ← BaseMutex.new
  mutex.lock
  let held ← tryElsewhere mutex.tryLock mutex.unlock
  mutex.unlock
  let free ← tryElsewhere mutex.tryLock mutex.unlock
  let tried ← (← Mutex.new 5).tryAtomically (modifyGet fun n => (n, n + 1))
  IO.println s!"mutex {held} {free} {tried}"
  IO.println s!"held across a wait {← heldAcrossWait 300}"
  IO.println s!"dropped before the lock {← droppedBeforeLock}"
  -- A lock is an external object. It cannot be copied, and two locks stay
  -- distinct when their common parts are shared.
  let copied ← (Runtime.deepCopy mutex).toBaseIO
  let (one, two) := share (← BaseMutex.new, ← BaseMutex.new)
  one.lock
  let distinct ← tryElsewhere two.tryLock two.unlock
  one.unlock
  IO.println s!"external {copied.toOption.isSome} {distinct}"
  if let .error error := copied then IO.println error
  -- Condition variables. A notification that no task waits for is lost.
  let unused ← Condvar.new
  unused.notifyOne
  unused.notifyAll
  IO.println s!"handed over {← handedOver 40}"
  let barrier ← Barrier.new 5
  let met ← (List.range 5).mapM fun _ =>
    IO.asTask (prio := .dedicated) barrier.wait
  let leaders := (← waitAll met).filter id
  IO.println s!"barrier {leaders.length}"
  -- The recursive mutex.
  let nested ← RecursiveMutex.new 0
  nested.atomically do
    modify (· + 1)
    nested.atomically (modify (· + 10))
    discard <| nested.tryAtomically (modify (· + 100))
  let recursive ← BaseRecursiveMutex.new
  recursive.lock
  let again ← recursive.tryLock
  let other ← tryElsewhere recursive.tryLock recursive.unlock
  recursive.unlock
  let stillHeld ← tryElsewhere recursive.tryLock recursive.unlock
  recursive.unlock
  let released ← tryElsewhere recursive.tryLock recursive.unlock
  IO.println s!"recursive {← nested.atomically get} {again} {other} \
    {stillHeld} {released}"
  IO.println s!"recursive across a wait {← recursiveAcrossWait 100}"
  -- The shared mutex. Two readers hold it at the same time.
  let shared ← SharedMutex.new 5
  shared.atomically (modify (· + 1))
  let both ← elsewhere <| shared.atomicallyRead do
    let inner ← IO.asTask (prio := .dedicated) (shared.atomicallyRead read)
    return (← read) + (← IO.wait inner).toOption.getD 0
  let lock ← BaseSharedMutex.new
  lock.read
  let reader ← tryElsewhere lock.tryRead lock.unlockRead
  let writer ← tryElsewhere lock.tryWrite lock.unlockWrite
  lock.unlockRead
  lock.write
  let reader' ← tryElsewhere lock.tryRead lock.unlockRead
  let writer' ← tryElsewhere lock.tryWrite lock.unlockWrite
  lock.unlockWrite
  let writer'' ← tryElsewhere lock.tryWrite lock.unlockWrite
  IO.println s!"shared {both} {reader} {writer} {reader'} {writer'} \
    {writer''}"
  -- A writer waits for the reader.
  let entered : IO.Promise Unit ← IO.Promise.new
  let leave : IO.Promise Unit ← IO.Promise.new
  let first ← IO.asTask (prio := .dedicated) <| shared.atomicallyRead do
    entered.resolve ()
    discard <| IO.wait leave.result?
    read
  discard <| IO.wait entered.result?
  let writing ← IO.asTask (prio := .dedicated) <|
    shared.atomically (modifyGet fun n => (n, n * 10))
  IO.sleep 50
  leave.resolve ()
  let seen ← waitAll [first, writing]
  IO.println s!"writer {seen} {← shared.atomicallyRead read}"
  -- A channel, whose state is guarded by a mutex.
  let channel ← Std.Channel.new (α := Nat)
  let senders ← (List.range 4).mapM fun i => IO.asTask do
    for j in [0:100] do
      channel.sync.send (100 * i + j)
  let mut sum := 0
  for _ in [0:400] do
    sum := sum + (← channel.sync.recv)
  discard <| waitAll senders
  IO.println s!"channel {sum}"
