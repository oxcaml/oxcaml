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

/-! Operations of the runtime that have little to do with each other: the
identity of references, marking and forgetting values, heartbeats, the
platform, and the debugging helpers, which print on standard error and give
their argument back. -/

structure Config where
  name : String
  sizes : Array Nat
  nested : List (Option String)
  deriving Repr, BEq

def config : Config :=
  { name := "cfg", sizes := #[1, 2, 3], nested := [some "x", none] }

unsafe def markedUnsafe : IO (List String) := do
  let persistent ← Runtime.markPersistent config
  let shared ← Runtime.markMultiThreaded { config with name := "mt" }
  -- A marked array is still updated like any other.
  let sizes ← Runtime.markPersistent #[10, 20, 30]
  let longer := sizes.push 40
  let task := Task.spawn fun _ => shared.sizes.foldl (· + ·) 0
  Runtime.forget (config.sizes.push 4)
  Runtime.forget "a string"
  Runtime.forget (2 ^ 80 : Nat)
  return [toString (persistent == config), persistent.name, shared.name,
    toString sizes, toString longer, toString (sizes.set! 0 11),
    toString task.get]

@[implemented_by markedUnsafe]
def marked : IO (List String) := pure []

def references : IO (List String) := do
  let r1 ← IO.mkRef 1
  let r2 ← IO.mkRef 1
  let alias := r1
  let same ← r1.ptrEq alias
  let different ← r1.ptrEq r2
  r1.set 2
  let afterSet ← r1.ptrEq alias
  let viaTask ← IO.wait (← IO.asTask (r1.ptrEq alias))
  let viaTask := match viaTask with
    | .ok b => toString b
    | .error e => toString e
  let strings ← IO.mkRef "a"
  let strings' ← IO.mkRef "a"
  return [toString same, toString different, toString afterSet, viaTask,
    toString (← strings.ptrEq strings), toString (← strings.ptrEq strings')]

/-- Heartbeats count allocations, so only bounds are printed. The number is a
`UInt64`: one that does not fit is set modulo `2 ^ 64`. -/
def heartbeats : IO (List String) := do
  IO.setNumHeartbeats 1000000
  IO.setNumHeartbeats 0
  let reset ← IO.getNumHeartbeats
  IO.setNumHeartbeats (2 ^ 62)
  let large ← IO.getNumHeartbeats
  IO.setNumHeartbeats (2 ^ 64 + 5)
  let reduced ← IO.getNumHeartbeats
  return [toString (decide (reset < 1000000)),
    toString (decide (2 ^ 62 ≤ large ∧ large < 2 ^ 62 + 2 ^ 40)),
    toString (decide (5 ≤ reduced ∧ reduced < 2 ^ 40))]

def platform : List String :=
  [toString System.Platform.isOSX, toString System.Platform.isWindows,
   toString System.Platform.isEmscripten, toString System.Platform.numBits,
   toString (System.Platform.isOSX || !System.Platform.isOSX),
   toString
     (decide (System.Platform.Internal.getHardwareConcurrency () > 0)),
   toString (Lean.Internal.isStage0 ()),
   toString (Lean.Internal.hasLLVMBackend ())]

def debugging : IO (List String) := do
  let traced := dbgStackTrace fun _ => 6 * 7
  let slept := dbgSleep 5 fun _ => "slept"
  let shared := #[1, 2, 3]
  let a := dbgTraceIfShared "shared array" shared
  let b := dbgTraceIfShared "new string" ("x" ++ toString shared.size)
  let profiled ← allocprof "allocations" (pure (List.range 5))
  let failing ← (allocprof "failing" (throw (IO.userError "inside")) :
    IO Nat).toBaseIO
  let failing := match failing with
    | .ok n => toString n
    | .error e => s!"error: {e}"
  return [toString traced, slept, toString a, b, toString shared,
    toString profiled, failing]

def main : IO Unit := do
  IO.println s!"initialising: {← IO.initializing}"
  for line in ← marked do IO.println line
  for line in ← references do IO.println line
  for line in ← heartbeats do IO.println line
  for line in platform do IO.println line
  for line in ← debugging do IO.println line
  let kept := (Array.range 1000).map toString
  Runtime.releaseFreeMemory
  IO.println s!"after releasing: {kept.size} {kept[999]!}"
