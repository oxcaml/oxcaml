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

import Lean

/-! A program that imports all of `Lean`. Every module of Lean's library
that has initialisers is linked with it, and each module that it refers to,
about 1,570 in all, and they are initialised before `main` runs. The program
then uses definitions of several parts of the library, and reads what the
initialisers registered: the options and the builtin parsers.

run.sh only runs this test if `LEAN_TEST_IMPORT_ALL` is set, since the first
build compiles all of these modules. -/

open Lean

structure Point where
  x : Nat
  y : Int
  name : String
  deriving ToJson, FromJson, Repr

def expressions : List String :=
  let nat := mkConst ``Nat
  let body := mkApp2 (mkConst ``Nat.add) (.bvar 0) (mkNatLit 1)
  let lam := Expr.lam `x nat body .default
  let fvar := mkFVar ⟨`a⟩
  let app := mkAppN (mkConst `f) #[fvar, mkConst `b]
  [toString (mkNatLit 1), toString lam,
   toString (lam.instantiate1 (mkNatLit 5)),
   toString (lam.bindingBody!.instantiate1 (mkRawNatLit 41)),
   toString (app.abstract #[fvar]), toString app.getAppArgs,
   toString app.hash, toString (body.hasLooseBVars, lam.hasLooseBVars),
   toString (mkLevelMax (.param `u) (.succ .zero))]

def names : List String :=
  let n := `Foo.bar.baz
  let m := Name.mkNum (Name.mkStr n "q") 7
  [toString m, toString (m.components.map toString),
   toString (n.isPrefixOf m, Name.quickLt n m, n == m),
   toString (m.replacePrefix `Foo `Qux), toString "«odd name».x".toName]

def json : List String :=
  let text := "{\"x\": 3, \"y\": -4, \"name\": \"p\\u00e9\"}"
  match Json.parse text with
  | .error e => [e]
  | .ok j =>
    [j.compress,
     match (fromJson? j : Except String Point) with
     | .ok p => s!"{repr p} {(toJson { p with x := p.x + 1 }).compress}"
     | .error e => e,
     match Json.parse "[1, 2," with
     | .ok j => j.compress
     | .error e => e]

/-- The options that the initialisers of Lean's modules registered. Lean's
interpreter, which is written in C++, registers one more, which has no
declaration. -/
def options : IO (List String) := do
  let decls ← getOptionDecls
  let count :=
    decls.foldl (fun n _ d => if d.declName.isAnonymous then n else n + 1) 0
  let defaults := [`timeout, `verbose, `maxHeartbeats, `pp.all].map fun n =>
    s!"{n} {(decls.find? n).map (·.defValue)}"
  return toString count :: defaults

/-- Lean's parser, with the builtin parsers that the initialisers of Lean's
modules registered. -/
def parsed : IO (List String) := do
  let env ← mkEmptyEnvironment
  let parse (category : Name) (input : String) :=
    match Parser.runParserCategory env category input with
    | .ok stx => toString stx
    | .error e => e
  return [parse `term "fun x => f x (g 1)", parse `term "(1 +",
    parse `command "def f (x : Nat) : Nat := x"]

def main : IO Unit := do
  for line in expressions ++ names ++ json do IO.println line
  for line in ← options do IO.println line
  for line in ← parsed do IO.println line
