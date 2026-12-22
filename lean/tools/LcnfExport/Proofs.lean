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

import LcnfExport.Casts
import Lean

/-!
The check of the proofs of a module of the program.

The check of casts (see Casts.lean) trusts a hypothesis: a proof bound by a
function, a `match` or a parameter is not examined where a cast uses it.
That is sound only if every proof that the code of the program can pass is
genuine, and is true of the code that runs. A module of the program is
therefore rejected if a declaration of the module, or a declaration of the
program that it uses, is one of these:

- A declaration that depends on `sorry`, or on an axiom other than Lean's
  three standard axioms.
- A declaration that refers to a definition `f._unsafe_rec` of another
  group of mutually recursive functions. Lean makes `f._unsafe_rec` for the
  code of a recursive function `f`. Lean's kernel unfolds it and does not
  check that it ends. For `partial def stream (n : Nat) := 0 :: stream n`,
  the kernel accepts that `stream._unsafe_rec 0` is
  `0 :: stream._unsafe_rec 0`, which is true of no list. The kernel unfolds
  the definition when it compares two types as well as in a proof, so the
  reference is rejected wherever it is. A reference within the group is
  accepted: Lean elaborates the body of a recursive function with the
  functions of its group as variables, so the body is well typed for any
  functions of those types.
- An unsafe declaration with a proof that refers to an unsafe declaration.
  Lean's kernel unfolds an unsafe declaration and does not check that it
  ends either: `unsafe def forged : A = B := forged` is accepted for every
  `A` and `B`.

The search starts from every declaration of the module that is not a
theorem. It follows each reference, in a type or in a value, to a
declaration of the program, of any module, and examines that declaration in
the same way. A theorem is therefore examined where a declaration uses it,
and a theorem that nothing uses is not. The declarations of Lean's
libraries are trusted: the search does not enter them, and only a reference
from the program to one of their axioms is rejected.

The start is not the set of the declarations with compiled code, because
the code of a declaration is not always compiled from its own value: Lean
compiles `f._unsafe_rec` for a recursive function `f`, the implementation
for a declaration with `@[implemented_by]`, and the other side of a
`@[csimp]` theorem. Each of these is a declaration that is not a theorem,
and is a start in its own module. A `@[csimp]` theorem is used by the
compiler without a reference, so it is a start too. The search also
follows an implementation and a csimp theorem from a declaration that it
examines, as it follows a reference.

The search does not rely on the checks made when another module of the
program was compiled: it examines the declarations of that module that this
one uses. Each declaration is examined once in a run of the exporter.

lean/doc/LEAN-SEMANTIC-DIFFERENCES.md states the rule, and what it does not
cover.
-/

open Lean Meta

namespace LcnfExport

/-- Whether a constant is a definition that Lean makes for the code of a
recursive function (`f._unsafe_rec`): its safety is `partial`. -/
def isPartialConst (env : Environment) (n : Name) : Bool :=
  (env.find? n).any (·.isPartial)

/-- Whether a constant is unsafe. -/
def isUnsafeConst (env : Environment) (n : Name) : Bool :=
  (env.find? n).any (·.isUnsafe)

/-- The unsafe constant to which a proof in the value of the unsafe
declaration `info` refers, if there is one. A proof is a subterm whose type
is a proposition.

The value of a `let` replaces its variable. A local function is not
replaced by its body where it is applied, so no subterm is copied: each
subterm is visited at most once in each scope, and only if it refers to
such a constant. -/
partial def unsafeProof? (info : ConstantInfo) : MetaM (Option Name) := do
  let env ← getEnv
  if !info.isUnsafe then return none
  let some value := info.value? (allowOpaque := true) | return none
  let unsafe? (e : Expr) : Option Name :=
    (e.find? fun c => c.isConst && isUnsafeConst env c.constName!).map
      (·.constName!)
  if (unsafe? value).isNone then return none
  let found ← IO.mkRef none
  let rec visit (e : Expr) : StateRefT (Std.HashSet Expr) MetaM Unit := do
    if (← found.get).isSome || (← get).contains e then return
    modify (·.insert e)
    let some n := unsafe? e | return
    if ← isProof e then
      found.set (some n)
      return
    match e with
    | .app .. =>
      visit e.getAppFn
      e.getAppArgs.forM visit
    | .lam n type body bi | .forallE n type body bi =>
      visit type
      withLocalDecl n bi type fun x => visit (body.instantiate1 x)
    | .letE _ type value body _ =>
      visit type
      visit value
      -- The value replaces the variable, so that a proof that takes a
      -- field of the variable is seen to use what computes the value.
      visit (body.instantiate1 value)
    | .mdata _ e | .proj _ _ e => visit e
    | _ => return
  (visit value).run' {}
  found.get

/-- The constants to which a declaration refers in its type and in its
value, and the constructors of an inductive type, as for `#print axioms`. -/
def references (info : ConstantInfo) : Array Name := Id.run do
  let mut found := info.type.foldConsts #[] fun c found => found.push c
  if let some value := info.value? (allowOpaque := true) then
    found := value.foldConsts found fun c found => found.push c
  if let .inductInfo type := info then found := found ++ type.ctors
  return found

/-- The implementation from which Lean compiles the code of the declaration
`n` of the program, if `n` has the attribute `@[implemented_by]`. -/
def replacements (env : Environment) (n : Name) : Array Name :=
  (Compiler.getImplementedBy? env n).toArray

/-- The csimp theorem by which Lean's compiler replaces the constant `n`,
and the constant that replaces it. -/
def csimpReplacement (env : Environment) (n : Name) : Array Name :=
  match (Compiler.CSimp.ext.getState env).map.find? n with
  | some entry => #[entry.thmName, entry.toDeclName]
  | none => #[]

/-- Whether the constant `c` belongs to the group of mutually recursive
functions of the declaration `info`, where Lean made `info` for the code
of a recursive function. The set of the names of a group is computed once
for its functions. -/
def inGroupOf (info : ConstantInfo) (c : Name) :
    StateRefT ProofSearch CoreM Bool := do
  if !info.isPartial then return false
  let some first := info.all.head? | return false
  if let some group := (← get).groups[first]? then return group.contains c
  let group := Std.HashSet.ofList info.all
  modify fun s => { s with groups := s.groups.insert first group }
  return group.contains c

/-- Whether the module of index `idx` belongs to Lean's libraries, as
`library` decides for the name of a module. -/
def moduleOfLibrary (library : Name → IO Bool) (idx : ModuleIdx) :
    StateRefT ProofSearch CoreM Bool := do
  if let some answer := (← get).libraries[idx.toNat]? then return answer
  let answer ← library (← getEnv).header.moduleNames[idx]!
  modify fun s => { s with libraries := s.libraries.insert idx.toNat answer }
  return answer

/-- Whether a constant belongs to a module of Lean's libraries. -/
def ofLibrary (library : Name → IO Bool) (n : Name) :
    StateRefT ProofSearch CoreM Bool := do
  let some idx := (← getEnv).getModuleIdxFor? n | return false
  moduleOfLibrary library idx

/-- The description of an axiom in a message. -/
def axiomInWords (a : Name) : MessageData :=
  if a == ``sorryAx then m!"`sorry`"
  else if isNativeComputationAxiomName a then
    m!"the axiom {.ofConstName a}, which `native_decide` declares for a proof"
  else m!"the axiom {.ofConstName a}"

/-- The reason for which the check of proofs rejects a declaration of the
program. -/
inductive Unproved where
  /-- The declaration `user` refers to the axiom `a`, which is not
  standard. -/
  | usesAxiom (user a : Name)
  /-- The declaration is itself an axiom. -/
  | isAxiom
  /-- The declaration `user` refers to the definition `c`, which Lean made
  for the code of a recursive function of another group. -/
  | unfolds (user c : Name)
  /-- The declaration `user` is unsafe, and a proof in it refers to the
  unsafe declaration `c`. -/
  | unsafeProof (user c : Name)

/-- The message for the reason for which the declaration `root`, or a
declaration on which it depends, is rejected. `subject` is the phrase that
denotes `root` in the message. -/
def Unproved.inWords (root : Name) (subject : String) :
    Unproved → MessageData
  | .usesAxiom user a =>
    let through :=
      if user == root then m!"{subject} uses"
      else m!"{subject} depends on {.ofConstName user}, which uses"
    m!"{through} {axiomInWords a}. Compiled code trusts each proof that \
      it is given, so a declaration of the program must not depend on \
      `sorry` or on an axiom other than Lean's standard axioms. Remove \
      the dependency."
  | .isAxiom =>
    m!"{subject} is an axiom. Compiled code trusts each proof that it is \
      given, so the program must not depend on an axiom other than \
      Lean's standard axioms. Prove the statement."
  | .unfolds user c =>
    let through :=
      if user == root then m!"{subject} refers to"
      else m!"{subject} depends on {.ofConstName user}, which refers to"
    let made :=
      match Compiler.isUnsafeRecName? c with
      | some f =>
        m!"which Lean made for the code of the recursive function \
          {.ofConstName f}. Lean's kernel unfolds that definition and \
          does not check that it ends, so a term that refers to it can \
          pass for a proof of a false statement. Refer to \
          {.ofConstName f} itself."
      | none =>
        m!"a definition that Lean's kernel unfolds without a check that \
          it ends, so a term that refers to it can pass for a proof of a \
          false statement. Remove the reference."
    m!"{through} {.ofConstName c}, {made}"
  | .unsafeProof user c =>
    let inProof :=
      if user == root then m!"a proof in the declaration uses"
      else m!"{subject} depends on {.ofConstName user}, in which a proof \
        uses"
    m!"{inProof} {.ofConstName c}, which is unsafe. Lean does not check \
      what such a declaration computes, so the proof shows nothing. \
      Remove the proof."

/-- Examines the declaration `n`, to which the declaration `user` refers,
in the search from `root`. Returns the reason for which `n` is rejected, if
there is one, and the declarations that `n` uses, which the search
examines in turn. A declaration of a module for which `library` holds is
not examined. Its csimp theorem is followed, because that theorem can be
one of the program. -/
def examine (library : Name → IO Bool) (root n user : Name) :
    StateRefT ProofSearch CoreM (Option Unproved × Array Name) := do
  let env ← getEnv
  let some info := env.find? n | return (none, #[])
  if info matches .axiomInfo _ then
    if standardAxioms.contains n then return (none, #[])
    return (some (if n == root then .isAxiom else .usesAxiom user n), #[])
  let replaced := csimpReplacement env n
  if ← ofLibrary library n then return (none, replaced)
  let referred := references info
  let used := replaced ++ replacements env n ++ referred
  for c in referred do
    if isPartialConst env c && !(← inGroupOf info c) then
      return (some (.unfolds n c), used)
  if let some unsafeConst ← (unsafeProof? info).run' then
    -- Lean moves a proof of an unsafe declaration into an auxiliary
    -- unsafe declaration. The message names the constant that the proof
    -- of that declaration uses.
    let mut unsafeConst := unsafeConst
    let mut auxiliaries := [n]
    while !auxiliaries.contains unsafeConst do
      auxiliaries := unsafeConst :: auxiliaries
      let some auxiliary := env.find? unsafeConst | break
      if ← ofLibrary library unsafeConst then break
      let some inner ← (unsafeProof? auxiliary).run' | break
      unsafeConst := inner
    return (some (.unsafeProof n unsafeConst), used)
  return (none, used)

/-- The reason for which the declaration `root` of the program is rejected,
if there is one: the reason for `root` itself, or for a declaration of the
program that `root` uses (see the top of this file). The search goes
through the declarations that were not reached before, and examines each
once. -/
def unprovedIn? (library : Name → IO Bool) (root : Name) :
    StateRefT ProofSearch CoreM (Option Unproved) := do
  if (← get).seen.contains root then return none
  modify fun s => { s with seen := s.seen.insert root }
  -- Each declaration to examine, with the declaration that refers to it.
  let mut todo := #[(root, root)]
  while !todo.isEmpty do
    let (n, user) := todo.back!
    todo := todo.pop
    let (unproved?, used) ← examine library root n user
    if unproved?.isSome then return unproved?
    for c in used do
      if !(← get).seen.contains c then
        modify fun s => { s with seen := s.seen.insert c }
        todo := todo.push (c, n)
  return none

/-- Whether the search starts from the declaration `info` of the module
being checked. A theorem is examined where a declaration refers to it. The
compiler uses a csimp theorem without a reference. -/
def isStart (info : ConstantInfo) : MetaM Bool := do
  match info with
  | .thmInfo _ | .axiomInfo _ =>
    return Compiler.hasCSimpAttribute (← getEnv) info.name
  | _ => return true

/-- Fails with the message of the check for the start `root` of the search
of the module `modName`, for which `unproved` is the reason. -/
def proofError (modName root : Name) (unproved : Unproved) : CoreM α := do
  let (why, subject) := (m!"", "the declaration")
  inDecl modName root <| throwError "{why}{unproved.inWords root subject} \
    Otherwise pass {allowCastsOption} to ocamlopt, which does not check \
    the module: the behaviour of the program is then undefined where it \
    reads a value after a cast by a proof that is not genuine."

/-- Checks the proofs of a module of the program (see the top of this
file), unless `allowCastsArg` was given. A module of Lean's libraries is
not checked. -/
def checkModuleProofs (modName : Name) (modIdx : ModuleIdx) :
    ExportM Unit := do
  if (← getOptions).getBool allowCastsName then return
  if ← isToolchainModule modName then return
  let env ← getEnv
  let some data := env.header.moduleData[modIdx.toNat]? | return
  let starts ← data.constNames.filterM fun n => do
    let some info := env.find? n | return false
    (isStart info).run'
  let examine (root : Name) : StateRefT ProofSearch CoreM Unit := do
    -- A failure of Lean while a declaration is examined is an error that
    -- names the declaration.
    let unproved? ← tryCatchRuntimeEx (unprovedIn? isToolchainModule root)
      fun e => inDecl modName root <|
        if e.isRuntime then
          throwError "the check of proofs failed: {e.toMessageData}"
        else throw e
    if let some unproved := unproved? then proofError modName root unproved
  let search : StateRefT ProofSearch CoreM Unit := do
    -- A declaration comes before those that Lean derives from it, so that
    -- the message names it.
    for root in starts.qsort Name.lt do examine root
  let examined ← modifyGet fun shared =>
    (shared.proofs, { shared with proofs := {} })
  let ((), proofs) ← search.run examined
  modify fun shared => { shared with proofs }

end LcnfExport
