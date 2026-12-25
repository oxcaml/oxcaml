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

/-! Arrays used by several tasks. Each task that updates an array must obtain
its own copy, regardless of what the other tasks do. -/

structure Table where
  name : String
  rows : Array (Array Nat)
  bytes : ByteArray
  floats : FloatArray

def checksum (a : Array Nat) : Nat :=
  a.foldl (fun acc x => (acc * 31 + x) % 1000000007) 7

/-- An array defined once for the whole module, which every task can reach. -/
def squares : Array Nat := (Array.range 200).map fun i => i * i

def work (base : Array Nat) (i : Nat) : Nat :=
  let a := (List.range 200).foldl
    (fun a j => a.set! ((i * 7 + j * 13) % a.size) (i + j)) base
  let a := (List.range (i % 10)).foldl (fun a j => a.push (i * j)) a
  let a := if i % 3 == 0 then a.pop else a
  checksum a

def tableWork (t : Table) (i : Nat) : Nat :=
  let rows := t.rows.modify (i % t.rows.size) fun row => row.push i
  let rows := rows.push #[i, i + 1]
  let bytes := (t.bytes.push i.toUInt8).set! (i % 16) 255
  let floats := t.floats.push i.toFloat
  let floatSum := floats.foldl (· + ·) 0
  rows.foldl (fun acc row => acc + checksum row) 0
    + bytes.foldl (fun acc b => acc + b.toNat) 0 + floatSum.toUInt64.toNat

def main : IO Unit := do
  let base := Array.range 1000
  let tasks := (List.range 64).map fun i => Task.spawn fun _ => work base i
  IO.println s!"shared {checksum (tasks.map Task.get).toArray}"
  IO.println s!"base {checksum base}"
  -- The same from the main thread, after the tasks have seen the array.
  IO.println s!"main {checksum ((List.range 64).map (work base)).toArray}"
  IO.println s!"base {checksum (base.set! 3 5)} {checksum base}"
  -- A module-level array.
  let tasks := (List.range 64).map fun i => Task.spawn fun _ => work squares i
  IO.println s!"global {checksum (tasks.map Task.get).toArray}"
  IO.println s!"squares {checksum squares}"
  -- Arrays that start empty in each task.
  let tasks := (List.range 64).map fun i => Task.spawn fun _ =>
    Id.run do
      let mut a := #[]
      for j in [0:500] do
        a := a.push (i * j)
      return checksum a
  IO.println s!"fresh {checksum (tasks.map Task.get).toArray}"
  -- An array returned by a task and updated by other tasks and by this one.
  let made := Task.spawn fun _ => (Array.range 300).map (· * 3)
  let tasks := (List.range 32).map fun i => made.map fun a => work a i
  let mine := made.get.set! 0 99
  IO.println s!"returned {checksum (tasks.map Task.get).toArray} \
    {checksum mine} {checksum made.get}"
  -- An older version of an array, shared after the array was updated.
  let old := Array.range 100
  let new := old.set! 0 1000
  let tasks := (List.range 32).map fun i => Task.spawn fun _ => work old i
  let new := new.push 5
  IO.println s!"old {checksum (tasks.map Task.get).toArray} {checksum old} \
    {checksum new}"
  -- Arrays inside other data, and scalar arrays.
  let table : Table :=
    { name := "t"
      rows := (Array.range 20).map fun i => Array.range i
      bytes := ByteArray.mk ((Array.range 16).map Nat.toUInt8)
      floats := FloatArray.mk #[1.5, 2.5] }
  let tasks := (List.range 64).map fun i =>
    Task.spawn fun _ => tableWork table i
  IO.println s!"table {checksum (tasks.map Task.get).toArray}"
  IO.println s!"table {tableWork table 0} {table.rows.size} {table.bytes.size} \
    {table.floats.size} {table.name}"
