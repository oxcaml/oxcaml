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
- A declaration named `f._unsafe_rec` that Lean did not make. Lean's
  compiler compiles `f` from a constant of that name if one exists, and
  compiles a reference to that name as a reference to `f`. It does not
  check that Lean made the constant, and a program can declare the name
  with `def`. A theorem about `f`, or about that definition, can then be
  false of the code that runs. The name is therefore reserved for the
  definition that Lean makes, which is recognised by its safety, `partial`.
  Lean's elaborator assigns that safety only where it elaborates a
  recursive function, to a definition with that name and the body of the
  function.
- A declaration with the attribute `[init f]` or `[builtin_init f]` that
  is not an opaque constant. The program computes a definition that has
  code with `f` when it starts, so a theorem about the definition can be
  false of the program. Lean accepts the attribute on other declarations,
  such as a constructor, for which a program that Lean builds does not run
  `f`. These are rejected too: the exporter does not examine what Lean's
  compiler does with the attribute there.

A proof in an unsafe declaration is not examined, apart from its axioms.
Lean accepts `unsafe def forged : A = B := forged` for every `A` and `B`,
and a module that passes `forged` to a cast is accepted here.

The search starts from every declaration of the module that has code or
that code can name. A theorem, an axiom and a definition of a proposition
that is not unsafe have no code. Each is examined where a declaration
refers to it, so a theorem that nothing uses can contain `sorry`. The
search follows each reference, in a type or in a value, to a declaration of
the program, of any module, and examines that declaration in the same way.
The declarations of Lean's libraries are trusted: the search does not enter
them, and only a reference from the program to one of their axioms is
rejected.

The code of a declaration is not always compiled from its own value. Lean
compiles `f._unsafe_rec` for a recursive function `f`, the implementation
for a declaration with `@[implemented_by]`, the action of `[init f]` for an
opaque constant, and the other side of a `@[csimp]` theorem. The search
follows the first three from the declaration, as it follows a reference.

A csimp theorem replaces a constant in the code of every module that
imports the module of the theorem, without a reference. The replaced
constant can be one that the code names only after Lean's compiler has
replaced a library function by its value. The compiled file of a module
does not record the attribute where it is `local`. Every theorem whose
statement has the form that the attribute accepts (`@f = @g`) is therefore
a start of the search, with or without the attribute, if it belongs to the
module or to a module of the program that the module imports.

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

/-- For a declaration named `f._unsafe_rec` that is not the definition that
Lean makes under that name for the code of a recursive function `f`,
returns `f`. The name is reserved for that definition. -/
def reservedFor? (info : ConstantInfo) : Option Name :=
  if info.isPartial then none else Compiler.isUnsafeRecName? info.name

/-- The two constants of a statement of the form that the attribute
`csimp` accepts: `@f = @g`, with the same universe parameters on both
sides. Lean's compiler replaces `f` by `g` if a theorem with this statement
has the attribute. -/
def csimpSides? (type : Expr) : Option (Name × Name) :=
  match type.eq? with
  | some (_, .const f us, .const g vs) =>
    let params := Std.HashSet.ofList us
    if params.size == us.length && params.all Level.isParam && us == vs then
      some (f, g)
    else none
  | _ => none

/-- The action that the attribute `[init f]` or `[builtin_init f]` names
for a constant. The program may compute the constant with the action when
it starts: it does not for a definition that has no code. -/
def initAction? (env : Environment) (n : Name) : Option Name :=
  getInitFnNameFor? env n

/-- The constants to which a declaration refers in its type and in its
value, and the constructors of an inductive type, as for `#print axioms`. -/
def references (info : ConstantInfo) : Array Name := Id.run do
  let mut found := info.type.foldConsts #[] fun c found => found.push c
  if let some value := info.value? (allowOpaque := true) then
    found := value.foldConsts found fun c found => found.push c
  if let .inductInfo type := info then found := found ++ type.ctors
  return found

/-- The declarations from which Lean compiles the code of the declaration
`n` of the program in place of its value: the implementation of a
declaration with `@[implemented_by]`, the definition `n._unsafe_rec` of a
recursive function, and the action of `[init f]`. -/
def replacements (env : Environment) (n : Name) : Array Name := Id.run do
  let mut found := #[]
  if let some implementation := Compiler.getImplementedBy? env n then
    found := found.push implementation
  let unsafeRec := Compiler.mkUnsafeRecName n
  if env.contains unsafeRec then found := found.push unsafeRec
  if let some action := initAction? env n then found := found.push action
  return found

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

/-- Whether the modules whose names have the same first component as the
module of index `idx` belong to Lean's libraries. Lean looks for all the
modules with one first component in one directory (see `findOLean`). The
answer for the first of them is therefore used for the others, and the
file of each is not examined. The answer is wrong only for a file that is
a symbolic link out of the directory of Lean's libraries or into it. -/
def rootOfLibrary (library : Name → IO Bool) (idx : ModuleIdx) :
    StateRefT ProofSearch CoreM Bool := do
  let root := (← getEnv).header.moduleNames[idx]!.getRoot
  if let some answer := (← get).libraryRoots[root]? then return answer
  let answer ← moduleOfLibrary library idx
  modify fun s =>
    { s with libraryRoots := s.libraryRoots.insert root answer }
  return answer

/-- Whether a constant belongs to a module of Lean's libraries. -/
def ofLibrary (library : Name → IO Bool) (n : Name) :
    StateRefT ProofSearch CoreM Bool := do
  let some idx := (← getEnv).getModuleIdxFor? n | return false
  moduleOfLibrary library idx

/-- The tactic that declared an axiom for a proof that it made by running
compiled code (`native_decide`, `bv_decide`), from the name that Lean gives
such an axiom (see `nativeComputationAxiomPrefix?`). -/
def nativeTactic? (a : Name) : Option String :=
  match a.eraseMacroScopes with
  | .str (.str (.str _ "_native") tactic) s =>
    if s.startsWith "ax" then some tactic else none
  | _ => none

/-- The description of an axiom in a message. -/
def axiomInWords (a : Name) : MessageData :=
  if a == ``sorryAx then m!"`sorry`"
  else match nativeTactic? a with
    | some tactic =>
      m!"the axiom {.ofConstName a}, which `{tactic}` declares for a \
        proof that it makes by running compiled code"
    | none => m!"the axiom {.ofConstName a}"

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
  /-- The declaration `user` is not an opaque constant, and has the action
  `action`, which `[init action]` or `[builtin_init action]` names. The
  program may compute `user` with the action if `user` is a definition
  (`defined`). -/
  | initialised (user action : Name) (defined : Bool)
  /-- The declaration `c` has the name that is reserved for the definition
  that Lean makes for the code of a recursive function `f`, and is not that
  definition. -/
  | reserved (c f : Name)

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
  | .initialised user action defined =>
    let through :=
      if user == root then m!"{subject} has"
      else m!"{subject} depends on {.ofConstName user}, which has"
    if defined then
      m!"{through} a definition and the initialiser \
        {.ofConstName action}. The program may compute the constant with \
        {.ofConstName action} when it starts, so the constant need not \
        have the value of its definition, and a theorem about the \
        definition can be false of the program. Declare the constant with \
        `initialize`, or as an opaque constant."
    else
      m!"{through} the initialiser {.ofConstName action}, and is neither \
        a definition nor an opaque constant. An initialiser computes a \
        constant of one of those two kinds when the program starts. The \
        exporter does not examine what Lean's compiler does with the \
        initialiser of another declaration. Remove the initialiser from \
        {.ofConstName user}."
  | .reserved c f =>
    let through :=
      if c == root then m!"{subject} has"
      else m!"{subject} depends on {.ofConstName c}, which has"
    m!"{through} a reserved name. Lean reserves the name \
      {.ofConstName c} for the definition from which it compiles a \
      recursive function {.ofConstName f}. Lean's compiler compiles \
      {.ofConstName f} from any constant with that name, and compiles a \
      reference to the name as a reference to {.ofConstName f}. The code \
      that runs can therefore differ from the definition, and a theorem \
      about the definition can be false of the program. Rename \
      {.ofConstName c}."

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
  -- The reserved name is tested before the kind of the declaration, so that
  -- the message for an axiom of the program with such a name is to rename
  -- it.
  let inLibrary ← ofLibrary library n
  let reserved? := if inLibrary then none else reservedFor? info
  if info matches .axiomInfo _ then
    if standardAxioms.contains n then return (none, #[])
    if let some f := reserved? then return (some (.reserved n f), #[])
    return (some (if n == root then .isAxiom else .usesAxiom user n), #[])
  let replaced := csimpReplacement env n
  if inLibrary then return (none, replaced)
  if let some f := reserved? then return (some (.reserved n f), #[])
  let referred := references info
  let used := replaced ++ replacements env n ++ referred
  for c in referred do
    if isPartialConst env c && !(← inGroupOf info c) then
      return (some (.unfolds n c), used)
  if let some action := initAction? env n then
    if !(info matches .opaqueInfo _) then
      let defined := info matches .defnInfo _
      return (some (.initialised n action defined), used)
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
being checked. A theorem has no code. Neither has a definition of a
proposition that is not unsafe, such as the definition that Lean makes for
a theorem proved by recursion. The definition `f._unsafe_rec` that Lean
makes for a recursive definition `f` of a proposition is one of these: its
value is a proof, which Lean's compiler erases. Each is examined where a
declaration refers to it, and `f._unsafe_rec` where one refers to `f`. A
declaration whose statement has the form of a csimp theorem is a start
(see `csimpSides?`). A declaration of any kind with a reserved name is a
start too (see `reservedFor?`). -/
def isStart (info : ConstantInfo) : MetaM Bool := do
  if (csimpSides? info.type).isSome || (reservedFor? info).isSome then
    return true
  match info with
  | .thmInfo _ | .axiomInfo _ => return false
  | .defnInfo _ | .opaqueInfo _ =>
    if info.isUnsafe then return true
    -- If Lean fails here, the declaration is a start.
    try return !(← isProp info.type) catch _ => return true
  | _ => return true

/-- Fails with the message of the check for the start `root` of the search
of the module `modName`, for which `unproved` is the reason. -/
def proofError (modName root : Name) (unproved : Unproved) : CoreM α := do
  let env ← getEnv
  let info? := env.find? root
  let rootModule? :=
    (env.getModuleIdxFor? root).map (env.header.moduleNames[·]!)
  -- A declaration with the statement of a csimp theorem has no code, and
  -- is a start because of the form of its statement.
  let (why, subject) :=
    match info?.bind (csimpSides? ·.type) with
    | some (f, g) =>
      let place :=
        match rootModule? with
        | some m => if m == modName then m!"" else m!" of the module {m}"
        | none => m!""
      (m!"the declaration{place} states that {.ofConstName f} is \
        {.ofConstName g}. With the attribute csimp, Lean's compiler \
        replaces the first by the second in compiled code, and the \
        compiled file of a module does not record that attribute where it \
        is local. The declaration is therefore examined, and ", "it")
    | none => (m!"", "the declaration")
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
    -- A declaration with a reserved name comes first, so that the message
    -- is at that declaration and not at one that uses it.
    let (reserved, others) := starts.partition fun n =>
      (env.find? n).any (reservedFor? · |>.isSome)
    -- A declaration comes before those that Lean derives from it, so that
    -- the message names it.
    for root in reserved ++ others.qsort Name.lt do examine root
    -- The theorems of the form of a csimp theorem of the modules of the
    -- program that this one imports. Most modules import no other module
    -- of the program, and the imports are then not computed.
    let mut imported? : Option (Std.HashSet Nat) := none
    for idx in [0:env.header.moduleNames.size] do
      if idx == modIdx.toNat || (← get).csimpModules.contains idx then
        continue
      if ← rootOfLibrary isToolchainModule idx then continue
      let imported :=
        imported?.getD (addImports env (withMeta := true) modIdx {})
      imported? := some imported
      if !imported.contains idx then continue
      let some data := env.header.moduleData[idx]? | continue
      for info in data.constants do
        if (csimpSides? info.type).isSome then examine info.name
      modify fun s => { s with csimpModules := s.csimpModules.insert idx }
  let examined ← modifyGet fun shared =>
    (shared.proofs, { shared with proofs := {} })
  let ((), proofs) ← search.run examined
  modify fun shared => { shared with proofs }

end LcnfExport
