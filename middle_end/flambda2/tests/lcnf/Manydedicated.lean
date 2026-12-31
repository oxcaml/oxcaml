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

/-! More dedicated tasks run at the same time than OxCaml has domains to give
them (128 by default), and they are started before any task of the pool. The
tasks of the pool still run, and every dedicated task runs in the end. -/

def main : IO Unit := do
  let stop ← IO.mkRef false
  let dedicated ← (List.range 150).mapM fun i =>
    BaseIO.asTask (prio := .dedicated) do
      while !(← stop.get) do
        IO.sleep 1
      return i
  let p ← IO.Promise.new (α := Nat)
  let waiting ← BaseIO.asTask (IO.wait p.result?)
  let resolving ← BaseIO.asTask do
    IO.sleep 10
    p.resolve 5
  IO.println s!"pool: {← IO.wait waiting}"
  IO.wait resolving
  stop.set true
  IO.println s!"dedicated: {(dedicated.map Task.get).foldl (· + ·) 0}"
