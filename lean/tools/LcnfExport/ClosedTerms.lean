/-
                                OxCaml
                             Jane Street

                          Apache License 2.0

  Copyright (c) 2026 Jane Street Group LLC
  opensource-contacts@janestreet.com

  Parts of this file are derived from Lean 4, which is
  Copyright (c) Microsoft Corporation, Lean FRO, LLC, Amazon.com, Inc. or its
  affiliates, and other contributors, and is released under the Apache
  License, Version 2.0. Those parts have been modified.

  Licensed under the Apache License, Version 2.0 (the "License"); you may
  not use this file except in compliance with the License. You may obtain a
  copy of the License in the file LICENSE in this directory, or at

      http://www.apache.org/licenses/LICENSE-2.0

  Unless required by applicable law or agreed to in writing, software
  distributed under the License is distributed on an "AS IS" BASIS, WITHOUT
  WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied. See the
  License for the specific language governing permissions and limitations
  under the License.
-/

import LcnfExport.Basic
import Lean

/-!
The closed terms that Lean's `extractClosed` pass moved out of the
declarations of a module when it compiled the module.
-/

open Lean Compiler LCNF

namespace LcnfExport

/-- The start of the last component of the name of a closed term that Lean's
`extractClosed` pass creates. The number of the closed term follows it. -/
def closedTermPrefix : String := "_closed_"

/-- Whether a declaration is a closed term that Lean's `extractClosed` pass
moved out of a declaration, when the module was compiled, into a constant
computed on first use. Lean stores these with the code of the mono phase.
However, the code stored for the declaration from which they were extracted
predates that pass, so `lower` moves the same computations out of that code
again (see `useClosedTerms`). A declaration of the program with such a name
is not a closed term. The declarations that the compiler derives from a
declaration, such as its closed terms, have code but are not constants of the
environment. A module in which a constant has a name of this form is
rejected (see `checkNameForms`).

When the compiler derives a closed term from a hygienic declaration, such as
the action of an `initialize`, it adds the suffix before the macro scopes of
the name. -/
def isClosedTerm (env : Environment) (n : Name) : Bool :=
  !env.contains n
    && match n.eraseMacroScopes with
      | .str _ s =>
        s.startsWith closedTermPrefix
          && (s.drop closedTermPrefix.length).all Char.isDigit
          && s.length > closedTermPrefix.length
      | _ => false

/-- The closed terms to which code of the mono phase refers. -/
partial def closedTerms (env : Environment) (c : Code .pure)
    (acc : Array Name := #[]) : Array Name :=
  match c with
  | .let d k =>
    let acc :=
      match d.value with
      | .const f _ #[] => if isClosedTerm env f then acc.push f else acc
      | _ => acc
    closedTerms env k acc
  | .fun d k _ | .jp d k => closedTerms env k (closedTerms env d.value acc)
  | .cases cs =>
    cs.alts.foldl (init := acc) fun acc a => closedTerms env a.getCode acc
  | _ => acc

/-- The code without universe levels. The mono code that Lean stores has
none. The exporter records the type of a constructor index in those of its
call (see Rerun.lean). -/
def withoutLevels (c : Code .pure) : Code .pure :=
  mapValues (c := c) fun l =>
    match l.value with
    | .const n (_ :: _) args _ => .const n [] args
    | v => v

/-- The closed term that Lean stored for the computation of a binding, if
its `extractClosed` pass moved that computation out of a declaration when the
module was compiled. The computation consists of the binding and of those on
which it depends, as in `ExtractClosed.visitCode.performExtraction`. It is
looked up in Lean's cache of closed terms, which `exportModule` fills with
the closed terms stored for the module. The computation is returned with the
closed term, since it has the types of the constructor indices, which the
stored closed term does not have. -/
def closedTermOf? (decl : LetDecl .pure) :
    CompilerM (Option (Name × Code .pure)) := do
  let ((), decls) ← (ExtractClosed.extractLetValue decl.value).run #[]
  let decls := decls.reverse.push (.let decl)
  let decls ← decls.mapM Internalize.internalizeCodeDecl |>.run' {}
  let closed := attachCodeDecls decls (.return decls.back!.fvarId)
  let name? := getClosedTermName? (← getEnv) (withoutLevels closed).toExpr
  eraseCode closed
  return name?.map (·, closed)

/-- The closed terms that Lean's `extractClosed` pass created for the
declaration `n`, and stored. The pass numbers the closed terms of a
declaration from 0, and names each after the declaration. A declaration of
the program with such a name is not a closed term (see `isClosedTerm`). -/
def ownClosedTerms (n : Name) : CoreM (Array Name) := do
  let env ← getEnv
  let mut names := #[]
  repeat
    let name := n ++ Name.mkSimple s!"{closedTermPrefix}{names.size}"
    if !isClosedTerm env name || (← getMonoDecl? name).isNone then break
    names := names.push name
  return names

/-- Makes Lean's cache of closed terms return the closed terms `names`, and
those to which their stored code refers, directly or indirectly, each for
its code. Another closed term of the module can have the same code as one
of them (see `withClosedTermsUsed`), and the cache has one closed term for
each code. -/
def preferClosedTerms (names : Array Name) : CoreM Unit := do
  let env ← getEnv
  let mut seen : NameSet := {}
  let mut stack := names
  while !stack.isEmpty do
    let name := stack.back!
    stack := stack.pop
    if seen.contains name then continue
    seen := seen.insert name
    if let some { value := .code c, .. } ← getMonoDecl? name then
      modifyEnv (cacheClosedTermName · c.toExpr name)
      stack := stack ++ closedTerms env c

/-- The closed terms `names`, and those to which their stored code refers,
directly or indirectly. Lean can store two closed terms that have the same
code (it compiles some declarations, such as the auxiliary declarations of
a `match`, apart from the others). The cache of closed terms then has one
of them (see `closedTermOf?`), which is added for the other. -/
def withClosedTermsUsed (names : Array Name) : CoreM NameSet := do
  let env ← getEnv
  let mut found : NameSet := {}
  let mut stack := names
  while !stack.isEmpty do
    let name := stack.back!
    stack := stack.pop
    if found.contains name then continue
    found := found.insert name
    if let some { value := .code c, .. } ← getMonoDecl? name then
      stack := stack ++ closedTerms env c
      if let some cached := getClosedTermName? env c.toExpr then
        stack := stack.push cached
  return found

/-- The state of `useClosedTerms`. -/
structure ClosedTermUses where
  /-- The closed terms that Lean created for the declaration, and those to
  which their stored code refers (see `withClosedTermsUsed`). Lean replaced
  computations of the declaration by these. -/
  certain : NameSet := {}
  /-- The bindings that `ExtractClosed.visitCode` would move out, but for
  which no closed term is stored. -/
  kept : FVarIdSet := {}
  /-- The closed terms to which the code now refers, each with the
  computation that it replaces. -/
  replaced : Array (Name × Code .pure) := #[]

/-- Replaces each computation that Lean's `extractClosed` pass moved out of
the code, when the module was compiled, by a reference to the closed term
that Lean stored for it. The traversal is that of `ExtractClosed.visitCode`.
Where that function would move a computation out, the computation is moved
out only if Lean stored a closed term for it (see `closedTermOf?`).
Otherwise Lean left it in place, and it is computed at each use. This is the
case throughout a declaration compiled under
`set_option compiler.extract_closed false`, and for a call of a function
that Lean compiled together with the declaration.

Lean left in place every computation that uses one that it left in place, so
such a computation is not looked up, unless Lean created closed terms for the
declaration (`certain`): every binding is then looked up.

`ExtractClosed.shouldExtractLetValue` answers here for the environment that
the exporter loaded, and Lean asked it in the environment in which it
compiled the declaration. The two differ in the attributes added after the
declaration (`[never_extract]`), and in what the module sees of the modules
that it imports. The closed terms that Lean created for the declaration
itself (those named after it) are therefore decisive, with the closed terms
to which their code refers: every computation of the declaration that has
the code of one of them is replaced by it, whatever the function answers.
Lean replaces all the computations of a declaration that have the same code
by one closed term. -/
partial def useClosedTerms (code : Code .pure) :
    StateRefT ClosedTermUses ExtractClosed.M (Code .pure) := do
  match code with
  | .let decl k =>
    let replace (decl : LetDecl .pure) (k : Code .pure)
        (closed : Name × Code .pure) := do
      modify fun s => { s with replaced := s.replaced.push closed }
      let decl ← decl.updateValue (.const closed.1 [] #[])
      return code.updateLet! decl (← useClosedTerms k)
    -- An empty array is moved out. An array with a capacity is not, unless
    -- it is the start of an array literal.
    let empty? ←
      match decl.value with
      | .const ``Array.mkEmpty _ #[_, .fvar size]
      | .const ``Array.emptyWithCapacity _ #[_, .fvar size] =>
        match ← findLetValue? (pu := .pure) size with
        | some (.lit (.nat n)) => pure (some (n == 0))
        | _ => pure none
      | _ => pure none
    if empty?.isNone then
      if let some (last, rest) ← ExtractClosed.searchArrayLiteral decl k then
        if let some closed ← closedTermOf? last then
          return ← replace last rest closed
    let wanted ←
      match empty? with
      | some empty => pure empty
      | none => ExtractClosed.shouldExtractLetValue true decl.value
    let wanted := wanted && !decl.value.dependsOn (← get).kept
    if wanted || !(← get).certain.isEmpty then
      if let some closed ← closedTermOf? decl then
        if wanted || (← get).certain.contains closed.1 then
          return ← replace decl k closed
    if wanted then
      modify fun s => { s with kept := s.kept.insert decl.fvarId }
    return code.updateLet! decl (← useClosedTerms k)
  | .fun decl k _ | .jp decl k =>
    let decl ← decl.updateValue (← useClosedTerms decl.value)
    return code.updateFun! decl (← useClosedTerms k)
  | .cases cases =>
    let alts ← cases.alts.mapMonoM fun alt =>
      return alt.updateCode (← useClosedTerms alt.getCode)
    return code.updateAlts! alts
  | .jmp .. | .return _ | .unreach .. => return code

end LcnfExport
