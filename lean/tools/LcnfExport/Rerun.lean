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

import LcnfExport.ClosedTerms
import LcnfExport.Basic
import Lean

/-!
The types of constructor indices, taken from a rerun of Lean's mono passes.

Lean compiles `T.ctorIdx x` to `getObjTagNat (T ..) x`, which returns the tag
of the object. The tag is the constructor index in Lean's representation
only, so the exporter replaces the call by a match on `x` at the type `T`
(see `ctorIndex` in ToSexp.lean), for which it needs the name of `T`. Lean's
conversion to the mono phase erases the type argument, and the mono code
that Lean stores does not name `T`.

Lean also stores the base-phase form of each declaration, in which every call
still has its type argument. For each group of declarations that Lean
compiled together, `rerunGroup` runs Lean's own passes of the mono phase
again on the stored base forms, up to the pass that stores the mono code.
Each call of `getObjTagNat` is tracked through the passes: the name of `T` is
recorded in the universe levels of the constant, where the mono code has
none. The result is compared with the mono code that Lean stored. Where the
two are equal, the stored code is exported, and each of its calls has the
type of the corresponding call of the rerun. No type is inferred from the
types of variables. A declaration for which the comparison fails is rejected,
except in the case described under "Code that Lean merged".

### Why the type of a call of the rerun is right

The rerun starts from Lean's own base code, in which each call names its
type. A pass of the mono phase copies a call together with its levels (when
it inlines a function or duplicates a join point), deletes it, or moves it to
another declaration. A pass treats two values as one only if they are equal,
universe levels included. This holds for `cse`, for the alternatives of a
`cases` that `simp` merges, and for the cache of lifted functions, which all
use the equality of `LetValue` or `Code.alphaEqv`. A call in the result of
the rerun therefore computes the index of a value of the type in its levels.
The test module `Mergedindices` contains programs that print a wrong index
if a later Lean merges two calls of different types.

### What "equal" means

`matchDecl` traverses the declaration of the rerun and the stored
declaration together, one instruction at a time, and builds a one-to-one
correspondence between their variables. The two are equal if every pair of
instructions is the same instruction on corresponding variables. Types,
constructor names, literals and the names of the constants called must be
identical. Binder names, which are hints, are not compared. There are three
exceptions.

- A call of `getObjTagNat` of the rerun has levels, and the stored call must
  have none. The levels are recorded for the stored variable that is bound to
  the result. The type of a stored call is therefore that of the call of the
  rerun at the same place in equal code. The calls are never counted or
  matched by their order alone.
- The parameters of a join point may be in another order, since Lean's
  `extendJoinPointContext` pass orders them by the identifiers of variables,
  which are not stored. A parameter is matched with the stored parameter
  that the code of the join point uses in its place, or, if the code does not
  use it, with a stored parameter of the same type that receives the same
  argument at the first jump. Every jump must then pass corresponding
  arguments for corresponding parameters, so the permutation is the same at
  each jump.
- A function that the rerun lifted out of a declaration (`f._lam_N`) has a
  name of its own. Lean numbers these functions for the module, and uses one
  function for two lambdas with the same mono code. A call of such a function
  matches a call of any stored function at the same place. `reproduce` then
  compares the two functions in the same way, and requires the stored
  function to have the types that the function of the rerun gives it. A
  stored function receives its types from the first declaration compared.
  Every other declaration that calls it must give it the same types, or it
  is not reproduced.

A stored declaration that refers to a lifted function that needs types needs
the comparison itself (see `needingTypes`). A lifted function has lost the
types of its parameters, so only the comparison shows that a caller passes
values of the types of its indices. A stored declaration that needs the
comparison is never visible to a rerun as it is stored. A rerun finds it with
its types once it is reproduced, and without its code otherwise (`viewOf`),
so code that was not compared is never inlined into code that is.

A closed term is not rerun. Lean extracts closed terms after it stores the
mono code, and the exporter replaces each computation by the stored closed
term that has the same code (see `useClosedTerms`). The types of the indices
of a closed term are those of the computations that it replaces, which must
all agree (see `closedTermTypes`).

### Code that Lean merged

Lean merges two calls that compute the indices of two different types where
their mono code is the same: two lambdas lifted to one function, or two
alternatives of a `cases` replaced by a default. No type is right for the
stored call. The rerun keeps the two apart, since their levels differ, so
its result is not the stored code.

Such a declaration is exported from the tracked rerun instead of from the
stored code (see `merged?` and `exportedFromRerun`), under these conditions.

- The rerun without tracking gives the stored code of every declaration of
  the group that the tracked rerun did not reproduce. The tracking is then
  the only cause of the difference. Without this, the difference could come
  from a view or an option that the rerun has wrong, and then the code of the
  rerun is not known to be what Lean compiles.
- Every index of the tracked rerun has a type.
- The code of the rerun is the stored code with more matches and no other
  computation (`refines`): it may match on a variable where the stored code
  does not, with the stored code in each alternative, and it may keep a join
  point where the stored code has the code of the join point in place of
  each jump. Nothing else may be added. Lean merges two alternatives whose
  code is the same, and then removes the code that computed the value
  matched on. The rerun keeps that code. A match on a parameter, or on a
  field of a value that the stored code has, costs nothing. A call would be
  made where Lean's code does not make it, so a rerun that needs one is
  rejected. The comparison is of the two codes as they stand, so it also
  rejects a rerun that makes the same computations in another order, and
  one in which an alternative that cannot run lacks the stored code.
- The rerun gives the declaration the name, the parameters, the type and
  the attributes of the stored one. Stored code that calls the declaration
  is then right for the new one. A declaration that the rerun does not
  produce is rejected: where the code that is kept apart uses a parameter
  that the merged code does not, Lean's stored code has a function without
  that parameter, which stored callers call and the rerun does not create.
- Each declaration to which the new code refers is exported with the code
  that the rerun gave for it: another declaration that is exported from the
  rerun, a function that the rerun lifted, a stored declaration that the
  rerun reproduced, or a declaration outside the group, which the rerun saw
  as the exporter exports it.

One more case is rejected after these conditions hold. Where the merged
index does not depend on the parameters, Lean moves it into a closed term.
The declaration of the rerun has that computation twice, with two types, and
a closed term has one (`closedTermTypes`).

The code of the tracked rerun is right for the same reason as Lean's: it is
the result of Lean's passes on the base form that Lean stored. The levels
change what the passes find equal and nothing else, so the result is the
stored code except where two computations stay apart. Each index then has
the type of its own computation, as in every other declaration.

The functions that the rerun lifted out of these declarations are new. Each
keeps the name that the rerun gave it, with a number added if that name is
a prefix of a name in use: of a constant, or of a declaration or signature
that Lean's compiler stored. The lowering derives the names of the boxed
version and of the boxed constants of a function from its name. The suffix
of a boxed constant (`_boxed_const_1`) comes before the macro scopes of a
hygienic name, and the suffix of the boxed version (`_boxed`) after them, so
the names are compared both as they are and without their macro scopes. The
choice of the name only avoids a clash. The export fails wherever a
declaration that it creates has the name of a declaration that exists or
that it created before, and wherever its code refers to a boxed version
under a name that another declaration has (see `exportModule`). Only the
declaration out of which it was lifted refers to it.

A stored function that Lean lifted, and that no reproduced declaration
calls, is not exported (`Tracked.unused`), even where the rerun lifted a
function with the same code. No exported code refers to it.
Every stored declaration that refers to a lifted function with an index is
compared (see `needingTypes`), and Lean shares a lifted function with the
declarations that it compiles later. Whether the function is exported is
therefore decided when every group of the module has been rerun (see
`rerunModule`). A declaration of a later group that calls it is reproduced
if its rerun gives the function the types that the function has, and the
function is then exported. The function has the types of the function of
the rerun that has its name, which is the first of those that Lean merged.
A later declaration that needs the types of another one is not reproduced.
It is exported from the rerun in its turn, although nothing is merged in
it. A closed term that Lean moved out of a declaration that is exported
from the rerun, or out of such a function, is exported only if the code
that is exported has its computation (`unusedClosedTerms` in
ExportModule.lean).

A later rerun sees a declaration that is exported from the rerun without its
code, as it sees a rejected one (`viewOf`). A stored declaration into which
Lean inlined the merged code is therefore not reproduced, and is rejected.

### What the rerun assumes about Lean

Each assumption fails closed: if it does not hold, the declarations concerned
are rejected. `--check-index-types` checks all of Lean's libraries, and is
the check to run when the pinned Lean changes.

- The passes of the mono phase are those of `builtinPassManager`, in its
  order, up to the pass named `saveMono`. They are used as data. If the name
  is missing, every rerun fails. A pass that a module installs with
  `@[cpass]` is not run, so the result differs from the stored code.
- The conversion to the mono phase keeps the variable of each binding of a
  call of `getObjTagNat`. Otherwise the call stays without levels, and a
  declaration with such a call is rejected.
- No pass of the mono phase removes or changes the universe levels of a
  constant. Otherwise a call loses its levels, with the same result.
- The stored mono code has no universe levels. A stored constant with levels
  matches nothing.
- Lean compiles together the declarations of a mutual block and the
  specialisations and lifted functions that the base phase created for them
  (see `groupsOf`). Lean compiles a declaration after those to which it
  refers. A module of the module system sees of another the public
  declarations, with their code where Lean exports it, their signatures and
  no function summary, and it sees everything of a module that it imports
  with `import all` (see `showViewsFor`). The declarations are compiled with
  the default compiler options. Where any of this is wrong, the rerun
  inlines other functions than Lean did, and its result differs from the
  stored code.
- The type argument of `getObjTagNat` in the base code is represented by an
  inductive type in the mono phase. A call at another type, such as a type
  variable, is not tracked.
- The value has that type in the base code, or a type that no inductive type
  represents, or `NonScalar`, as which Lean's library stores values of any
  type. A value of another inductive type has been cast, and the declaration
  is rejected (see `baseIndexType`).

### Fresh names

Lean looks a declaration up first in the entries that it stored for the
interpreter, which no public function replaces. For a module outside the
module system these entries contain the stored mono code, so it cannot be
hidden while its group is rerun, nor replaced by its tracked form afterwards.
Every declaration of such a module is therefore rerun and registered under a
fresh name (`toFresh`), which is only found in the local state, and the
result is renamed back. A result that still refers to a declaration of such a
module by its own name is rejected.

A fresh name must not be the name of anything that a pass can find,
otherwise the rerun compiles the code of another declaration, and the
comparison cannot tell: it ignores the types of the indices, which may be
all that differs. The fresh name of `f` is `p.f`, where the first component
`p` is chosen so that no name in use starts with it: no constant of the
environment, and no declaration, signature or function summary that Lean's
compiler stored for any module (`freshPrefixFor`). These are the tables in
which the passes look names up. A prefix that is fixed in advance would not
do, since a program can declare a constant under any name that it can write,
and a metaprogram under any name at all. For the same reason the prefix is
removed only from names that were given it: a name that starts with `p` was
made by `toFresh`, or by a pass from such a name.

A pass that creates a declaration gives it a name that is free. Under fresh
names it finds `p.f._lam_0` free where Lean found `f._lam_0` taken by a
declaration of the program, if that declaration is rerun later. A rerun that
creates a declaration which, without the prefix, has the name of a constant
or of a declaration with a base form is rejected (see `rerunModule`). The
functions that the rerun lifted are otherwise compared by their places in
the callers (`reproduce`). Only a function that no reproduced caller has
claimed is compared with the stored function of its name, and the types
that this gives are used by reproduced callers alone. A declaration of the
program that is named as a lifted function is not taken for one
(`isLifted`), nor grouped as a specialisation (`groupsOf`).

The only other names that the rerun writes are those of inductive types, in
the universe levels of `getObjTagNat`. Every such constant in the code that
is rerun gets its levels from the rerun, and loses those of the program
(`rerunGroup`), so a universe parameter that is named as a type is never
read as one. The levels of the stored code are ignored.

The passes of the mono phase look up by name, besides the declaration itself:
the signature of the impure phase (`floatLetIn`), the function summary
(`elimDeadBranches`) and the attribute `never_extract` (`cse`). The first two
are registered under the fresh name. For the attribute, Lean's test
(`hasNeverExtractAttribute`) also holds for a name that the compiler made,
one with a component that starts with `_`, if a prefix of the name has the
attribute: `panic._at_.f.spec_0` has it because `panic` has. The fresh name
of `f` is given the attribute where the test holds for `f`, and the first
component of the fresh names does not start with `_`, so that a fresh name
is a name of the compiler exactly where the name itself is one. The test
then gives for a fresh name, and for a name that a pass derives from one,
what it gave Lean for the name itself.

The passes also test that no declaration has the name that they give to a
lifted function (see above). The attributes that control inlining and
specialisation are fields of the declaration, or are read in the base phase
only. The marker `inline` requires a declaration of
the module that is being compiled. A rerun of a module of the module system
finds the declarations of the module among the imported ones, so a
declaration that uses the marker on a declaration of its own module is
rejected there.
-/

open Lean Compiler LCNF

namespace LcnfExport

namespace Rerun

/-! ### Names -/

/-- Whether a declaration is a function that Lean's `lambdaLifting` pass
created (`f._lam_N`). As for a closed term, the suffix comes before the macro
scopes of a hygienic name, and a declaration of the program with such a name
is not a lifted function. -/
def isLifted (env : Environment) (n : Name) : Bool :=
  !env.contains n
    && match n.eraseMacroScopes with
      | .str _ s =>
        s.startsWith "_lam_" && (s.drop 5).all Char.isDigit && s.length > 5
      | _ => false

/-- The declaration, among those that have a base form, from which Lean's
mono passes created the declaration `n`: `f` for `f._redArg`, `f._lam_N` and
`f._closed_N`, repeatedly. -/
partial def origin (env : Environment) (n : Name) : Name :=
  if env.contains n then n
  else
    let derived :=
      match n.eraseMacroScopes with
      | .str _ s => s == "_redArg"
      | _ => false
    if derived || isLifted env n || isClosedTerm env n then
      origin env (parentName n)
    else n

/-- The name under which the declaration `n` of a module is rerun when the
stored forms of the module cannot be hidden (see `rerunModule`). `pre` is the
first component of these names (see `freshPrefixFor`). -/
def toFresh (pre n : Name) : Name := Name.appendCore pre n

/-- The inverse of `toFresh`. No other name starts with `pre`, so a name that
does was made by `toFresh`, or by a pass from such a name. -/
def ofFresh (pre n : Name) : Name := n.replacePrefix pre .anonymous

/-! ### Code -/

/-- The constants to which a declaration refers. -/
def references (d : Decl .pure) : Array Name :=
  foldDecl d #[] fun acc l =>
    match l.value with
    | .const n .. => acc.push n
    | _ => acc

/-- Applies `f` to the name of a declaration and to the names of the
constants to which its code refers. -/
def mapNames (f : Name → Name) (d : Decl .pure) : Decl .pure :=
  { d with
    name := f d.name
    value := d.value.mapCode <| mapValues fun l =>
      match l.value with
      | .const n us args _ =>
        let n' := f n
        if n' == n then l.value else .const n' us args
      | v => v }

/-- A declaration without its code, as another module sees a declaration
whose code Lean does not export. -/
def opaqueDecl (d : Decl .pure) : Decl .pure :=
  { d with value := .extern { entries := [.opaque] } }

/-! ### Constructor indices

Lean compiles `T.ctorIdx x` to `getObjTagNat (T ..) x`. The conversion to the
mono phase erases the type argument. The rerun writes the name of `T` in the
universe levels of the constant instead, as a level parameter. The mono code
has no universe levels otherwise. -/

/-- Whether a value is a call of `getObjTagNat`, or the function itself. -/
def isIndex : LetValue .pure → Bool
  | .const ``getObjTagNat .. => true
  | _ => false

def hasIndex (d : Decl .pure) : Bool :=
  foldDecl d false fun found l => found || isIndex l.value

/-- What the universe levels of a call of `getObjTagNat` record. -/
inductive IndexType where
  /-- The index is that of the inductive type `typeName`. -/
  | known (typeName : Name)
  /-- The index is that of `typeName`, and the base code gave the value the
  inductive type `valueType`. -/
  | cast (typeName valueType : Name)
  /-- The constant is not applied to a value: the program uses the function
  itself, or applies it to its type argument only. -/
  | function
  /-- The type `typeName` is a structure that Lean represents as its only
  field that exists at run time, from the impure phase on. The value is
  that field, and its tag is not a constructor index of `typeName`. -/
  | wrapper (typeName : Name)
  /-- The call is not tracked. -/
  | unknown

def indexType : List Level → IndexType
  | [.param typeName] => .known typeName
  | [.param typeName, .param valueType] => .cast typeName valueType
  | [.zero] => .function
  | [.param typeName, .zero] => .wrapper typeName
  | _ => .unknown

/-- The type whose constructor index a call computes, if the call is tracked
and its value was not cast. -/
def indexTypeOf? : LetValue .pure → Option Name
  | .const ``getObjTagNat us .. =>
    match indexType us with
    | .known typeName => some typeName
    | _ => none
  | _ => none

/-- The declaration with the given universe levels at its calls of
`getObjTagNat`, indexed by the variables bound to their results. -/
def withTypes (types : Std.HashMap FVarId (List Level)) (d : Decl .pure) :
    Decl .pure :=
  if types.isEmpty then d
  else
    { d with
      value := d.value.mapCode <| mapValues fun l =>
        match l.value, types[l.fvarId]? with
        | .const ``getObjTagNat _ args _, some us =>
          .const ``getObjTagNat us args
        | v, _ => v }

/-! ### Comparison of a rerun declaration with a stored one -/

structure Matching where
  /-- The variable of the stored declaration for each bound variable of the
  rerun one. -/
  vars : Std.HashMap FVarId FVarId := {}
  /-- The variables of the stored declaration that are matched. -/
  taken : Std.HashSet FVarId := {}
  /-- The parameters of each join point of the rerun declaration, and those of
  the stored join point. -/
  joins : Std.HashMap FVarId (Array (Param .pure) × Array (Param .pure)) := {}
  /-- The parameters of join points that are not matched yet, with the join
  point of the rerun declaration. -/
  free : Std.HashMap FVarId FVarId := {}
  freeStored : Std.HashMap FVarId FVarId := {}
  /-- The universe levels of each call of `getObjTagNat` of the rerun
  declaration, indexed by the variable of the stored declaration that is bound
  to the result of the corresponding call. -/
  types : Std.HashMap FVarId (List Level) := {}
  /-- The lifted functions that the rerun declaration calls, each with the
  function that the stored declaration calls at the same place. -/
  lifted : Array (Name × Name) := #[]
  /-- Whether the rerun declaration may tell apart what the stored one does
  not (see `refines`): it may match on a variable where the stored code has
  no match, with the stored code in each alternative, and it may have a join
  point where the stored code has the code of the join point in place of
  each jump. -/
  refine : Bool := false
  /-- With `refine`, the join points of the rerun declaration that the
  stored one does not have. -/
  inlined : Std.HashMap FVarId (FunDecl .pure) := {}
  /-- The number of pairs of pieces of code compared so far. It is kept
  where the comparison returns to an earlier state (see `maxSteps`). -/
  steps : Nat := 0

/-- The comparison knows which names are those of the functions that the
rerun lifted. -/
abbrev MatchM := ReaderT (Name → Bool) (StateM Matching)

def bindVar (x y : FVarId) : MatchM Unit :=
  modify fun s =>
    { s with vars := s.vars.insert x y, taken := s.taken.insert y,
             free := s.free.erase x, freeStored := s.freeStored.erase y }

def matchVar (x y : FVarId) : MatchM Bool := do
  let s ← get
  match s.vars[x]? with
  | some y' => return y' == y
  | none =>
    -- Two parameters of one join point that nothing has used so far.
    match s.free[x]?, s.freeStored[y]? with
    | some j, some j' =>
      if j == j' && !s.taken.contains y then
        bindVar x y
        return true
      else return false
    | _, _ => return false

def matchArg (a b : Arg .pure) : MatchM Bool :=
  match a, b with
  | .erased, .erased => pure true
  | .fvar x, .fvar y => matchVar x y
  | .type e _, .type e' _ => pure (e == e')
  | _, _ => pure false

def matchArgs (as bs : Array (Arg .pure)) : MatchM Bool := do
  if as.size != bs.size then return false
  for a in as, b in bs do
    if !(← matchArg a b) then return false
  return true

def matchValue (a b : LetValue .pure) : MatchM Bool := do
  match a, b with
  | .lit v, .lit v' => return v == v'
  | .erased, .erased => return true
  | .proj t i x _, .proj t' i' x' _ =>
    if t == t' && i == i' then matchVar x x' else return false
  | .const n us as _, .const n' us' as' _ =>
    if n == ``getObjTagNat then
      -- The levels of the rerun call are recorded by `matchCode`.
      if n' == n && us'.isEmpty then matchArgs as as' else return false
    else if (← read) n then
      -- A function that the rerun lifted has a name and universe levels of
      -- its own. `reproduce` compares it with the stored function.
      if us'.isEmpty && (← matchArgs as as') then
        modify fun s => { s with lifted := s.lifted.push (n, n') }
        return true
      else return false
    else if n == n' && us == us' then matchArgs as as'
    else return false
  | .fvar f as, .fvar f' as' =>
    if ← matchVar f f' then matchArgs as as' else return false
  | _, _ => return false

def matchParams (ps qs : Array (Param .pure)) : MatchM Bool := do
  if ps.size != qs.size then return false
  for p in ps, q in qs do
    if p.type != q.type || p.borrow != q.borrow then return false
    bindVar p.fvarId q.fvarId
  return true

/-- The type of the result of a join point with `arity` parameters. -/
def joinResult (type : Expr) : Nat → Expr
  | 0 => type
  | arity + 1 =>
    match type with
    | .forallE _ _ body _ => joinResult body arity
    | _ => type

/-- The number of steps after which a comparison with `refine` is
abandoned, and fails. Such a comparison compares the code of a join point of
the rerun at each jump, and the stored code in each alternative of a match
that the stored code does not have, so its work can double with each match
of a chain. A comparison without `refine` visits each instruction once. -/
def maxSteps : Nat := 100000

partial def matchCode (a b : Code .pure) : MatchM Bool := do
  let { steps, refine, .. } ← get
  if refine && steps >= maxSteps then return false
  modify fun s => { s with steps := steps + 1 }
  match a, b with
  | .let d k, .let d' k' =>
    if d.type != d'.type then return false
    if !(← matchValue d.value d'.value) then return false
    if let .const ``getObjTagNat us .. := d.value then
      modify fun s => { s with types := s.types.insert d'.fvarId us }
    bindVar d.fvarId d'.fvarId
    matchCode k k'
  | .fun d k _, .fun d' k' _ =>
    if d.type != d'.type then return false
    if !(← matchParams d.params d'.params) then return false
    if !(← matchCode d.value d'.value) then return false
    bindVar d.fvarId d'.fvarId
    matchCode k k'
  | .jp d k, b@(.jp d' k') =>
    let state ← get
    let paired : MatchM Bool := do
      let (ps, qs) := (d.params, d'.params)
      if ps.size != qs.size then return false
      -- The type of a join point lists the types of its parameters in their
      -- order. The types of the parameters are compared once these are
      -- matched.
      if joinResult d.type ps.size != joinResult d'.type qs.size then
        return false
      modify fun s =>
        { s with
          joins := s.joins.insert d.fvarId (ps, qs)
          free := ps.foldl (fun m p => m.insert p.fvarId d.fvarId) s.free
          freeStored :=
            qs.foldl (fun m q => m.insert q.fvarId d.fvarId) s.freeStored }
      if !(← matchCode d.value d'.value) then return false
      let s ← get
      for p in ps do
        if let some y := s.vars[p.fvarId]? then
          let some q := qs.find? (·.fvarId == y) | return false
          if p.type != q.type || p.borrow != q.borrow then return false
      bindVar d.fvarId d'.fvarId
      matchCode k k'
    if ← paired then return true
    -- The join point of the rerun may also be one that the stored code
    -- does not have, before the join point of the stored code.
    if !state.refine then return false
    set { state with
      inlined := state.inlined.insert d.fvarId d, steps := (← get).steps }
    matchCode k b
  | .jmp j as, b =>
    if let some d := (← get).inlined[j]? then
      -- The stored code has the code of the join point in place of the
      -- jump. Each parameter stands for the argument of this jump, and for
      -- nothing if the argument is not a variable of the stored code: a
      -- use of the parameter then matches nothing. The parameters stand for
      -- these arguments at this jump only.
      if as.size != d.params.size then return false
      for p in d.params, a in as do
        let vars := (← get).vars
        let counterpart :=
          match a with
          | .fvar x => vars[x]?
          | _ => none
        modify fun s =>
          { s with
            vars :=
              match counterpart with
              | some y => s.vars.insert p.fvarId y
              | none => s.vars.erase p.fvarId }
      let same ← matchCode d.value b
      modify fun s =>
        { s with vars := d.params.foldl (·.erase ·.fvarId) s.vars }
      return same
    let .jmp j' as' := b | return false
    if !(← matchVar j j') then return false
    let some (ps, qs) := (← get).joins[j]? | return false
    if as.size != ps.size || as'.size != qs.size then return false
    for p in ps, a in as do
      let s ← get
      match s.vars[p.fvarId]? with
      | some y =>
        let some i := qs.findIdx? (·.fvarId == y) | return false
        if !(← matchArg a as'[i]!) then return false
      | none =>
        -- The code of the join point does not use the parameter. It is
        -- matched with a parameter that is not matched yet, has the same
        -- type and receives the same argument at this jump. The later jumps
        -- then pass the same arguments for the two.
        let mut found := false
        for q in qs, b in as' do
          if s.taken.contains q.fvarId || q.type != p.type
              || q.borrow != p.borrow then continue
          let same :=
            match a, b with
            | .erased, .erased => true
            | .fvar x, .fvar y => s.vars[x]? == some y
            | _, _ => false
          if same then
            bindVar p.fvarId q.fvarId
            found := true
            break
        if !found then return false
    return true
  | .cases cs, b =>
    let state ← get
    -- With `refine`, the two match on the same variable, or the match is
    -- one that the stored code does not have. A parameter of a join point
    -- that is not matched yet is matched here if it can be.
    let same ←
      match b with
      | .cases cs' =>
        if !state.refine then pure true
        else if cs.typeName == cs'.typeName then
          matchVar cs.discr cs'.discr
        else pure false
      | _ => pure false
    if !same then
      if !state.refine then return false
      -- The stored code does not match on this variable. Each alternative
      -- must be the stored code, compared from the same state. A variable
      -- that an alternative binds corresponds to no stored variable, so the
      -- alternative can only match on it again. The comparison of an
      -- alternative may settle which parameter of an enclosing join point
      -- of the stored code a parameter of the rerun is. The next
      -- alternatives are compared with that choice, so that they cannot
      -- make another one.
      let mut current := state
      for alt in cs.alts do
        set { current with lifted := (← get).lifted, steps := (← get).steps }
        if !(← matchCode alt.getCode b) then return false
        let after ← get
        for (x, _) in state.free.toList do
          if let some y := after.vars[x]? then
            current :=
              { current with
                vars := current.vars.insert x y
                taken := current.taken.insert y
                free := current.free.erase x
                freeStored := current.freeStored.erase y }
      set { current with lifted := (← get).lifted, steps := (← get).steps }
      return true
    let .cases cs' := b | return false
    if cs.typeName != cs'.typeName || cs.resultType != cs'.resultType
        || cs.alts.size != cs'.alts.size then return false
    if !(← matchVar cs.discr cs'.discr) then return false
    for x in cs.alts, y in cs'.alts do
      match x, y with
      | .default k, .default k' => if !(← matchCode k k') then return false
      | .alt c ps k _, .alt c' ps' k' _ =>
        if c != c' then return false
        if !(← matchParams ps ps') then return false
        if !(← matchCode k k') then return false
      | _, _ => return false
    return true
  | .return x, .return y => matchVar x y
  | .unreach t, .unreach t' => return t == t'
  | .jp d k, b =>
    -- The stored code has no join point here: it has the code of this one
    -- in place of each jump.
    if !(← get).refine then return false
    modify fun s => { s with inlined := s.inlined.insert d.fvarId d }
    matchCode k b
  | _, _ => return false

/-- Compares the declaration `r` of the rerun with the stored declaration
`s`. `isLifted` recognises the functions that the rerun lifted. The names of
the two declarations and their universe level parameters are not compared.
Returns whether the two are equal (see the head of this file), and the
matching, which is complete if they are. -/
def compareDecl (isLifted : Name → Bool) (r s : Decl .pure)
    (refine := false) : Bool × Matching :=
  let same := r.type == s.type && r.safe == s.safe
    && r.recursive == s.recursive && r.inlineAttr? == s.inlineAttr?
  match same, r.value, s.value with
  | true, .code c, .code c' =>
    let act : MatchM Bool := do
      if ← matchParams r.params s.params then matchCode c c' else pure false
    (act isLifted).run { refine }
  | _, _, _ => (false, { refine })

/-- The matching of the declaration `r` of the rerun with the stored
declaration `s`, if the two are equal (see `compareDecl`). -/
def matchDecl (isLifted : Name → Bool) (r s : Decl .pure) (refine := false) :
    Option Matching :=
  let (equal, matching) := compareDecl isLifted r s refine
  if equal then some matching else none

/-! ### The environment of a rerun -/

section Extensions

variable {α β σ : Type} [Inhabited σ]

/-- Replaces the entries that the environment has for module `i` in a
persistent extension. -/
def setImported (ext : PersistentEnvExtension α β σ) (env : Environment)
    (i : Nat) (entries : Array α) : Environment :=
  let old := ext.toEnvExtension.getState (asyncMode := .sync) env
  ext.toEnvExtension.setState (asyncMode := .sync) (log := .unlogged) env
    { old with importedEntries := old.importedEntries.set! i entries }

/-- The entries that a persistent extension has for the module that is being
compiled. -/
def localState (ext : PersistentEnvExtension α β σ) (env : Environment) : σ :=
  (ext.toEnvExtension.getState (asyncMode := .sync) env).state

def setLocalState (ext : PersistentEnvExtension α β σ) (env : Environment)
    (state : σ) : Environment :=
  let old := ext.toEnvExtension.getState (asyncMode := .sync) env
  ext.toEnvExtension.setState (asyncMode := .sync) (log := .unlogged) env
    { old with state }

end Extensions

open UnreachableBranches (functionSummariesExt)

/-- A function that gives an environment the local state that `env` has in
the three extensions that the mono passes read and write: the mono
declarations, the signatures of the impure phase and the function
summaries. -/
def localStateOf (env : Environment) : Environment → Environment :=
  let decls := localState monoExt env
  let sigs := localState impureSigExt env
  let summaries := localState functionSummariesExt env
  fun env =>
    let env := setLocalState monoExt env decls
    let env := setLocalState impureSigExt env sigs
    setLocalState functionSummariesExt env summaries

/-- What the mono passes can find about the declarations of a module. -/
structure View where
  decls : Array (Decl .pure) := #[]
  sigs : Array (Signature .impure) := #[]
  summaries : Array (Name × UnreachableBranches.Value) := #[]
  deriving Inhabited

/-- Gives the environment the view `v` of module `i`. -/
def setView (i : Nat) (v : View) : CoreM Unit :=
  modifyEnv fun env =>
    let env := setImported monoExt env i v.decls
    let env := setImported impureSigExt env i v.sigs
    setImported functionSummariesExt env i v.summaries

/-- The stored mono declaration `d` as a rerun sees it: with the types of its
constructor indices if the rerun has reproduced it, and without its code if
it needs these types and the rerun has not, or if it is exported from the
rerun. A declaration that another module sees without its code stays so. -/
def viewOf (table : NameMap Tracked) (d : Decl .pure) : Decl .pure :=
  match d.value, table.find? d.name with
  | .code _, some (.decl tracked) => tracked
  | .code _, some _ => opaqueDecl d
  | _, _ => d

structure State where
  /-- The first component of the fresh names (see `freshPrefixFor`). -/
  freshPrefix : Name
  /-- For each module, everything that Lean stored for it. A module outside
  the module system, or one that imports the module with `import all`, sees
  this. -/
  whole : Array View
  /-- For each module, what another module of the module system sees of it:
  the public declarations, without their code unless Lean exports it. -/
  exported : Array View
  /-- For each module of the module system, whether the environment has its
  whole view. -/
  showsWhole : Array Bool
  /-- The stored declarations that need the types of constructor indices
  (see `needingTypes`), each with the outcome of the rerun. -/
  table : NameMap Tracked := {}
  /-- The lifted functions among them. -/
  typed : NameSet := {}
  /-- The declarations of the modules whose stored forms cannot be hidden,
  which are rerun under fresh names. -/
  fresh : NameSet := {}

abbrev M := StateRefT State CoreM

def isModule (env : Environment) (i : Nat) : Bool :=
  (env.header.moduleData[i]?.map (·.isModule)).getD false

/-- The mono declarations that Lean stored for module `i`. -/
def storedDecls (env : Environment) (i : Nat) : Array (Decl .pure) :=
  let ir := monoExt.getModuleIREntries env i
  if ir.isEmpty then monoExt.getModuleEntries env i else ir

/-- A first component for the fresh names that no name in use has: no
constant of the environment, and no declaration, signature or function
summary that Lean's compiler stored for a module, in the base or the mono
phase, as any module sees them (`views`). These are all the names that the
passes of the mono phase can look up. A program can declare a constant under
any name that it can write, so a fixed prefix would not do: a declaration
`p.f` of the program, where `p` is the prefix, would be found in place of the
declaration `f` that is rerun under the name `p.f`. The component does not
start with `_`, which would make every fresh name a name of the compiler for
Lean (`Name.isInternal`). -/
def freshPrefixFor (env : Environment) (views : Array View) : Name :=
  Id.run do
  let stem := "rerun"
  let add (roots : Std.HashSet String) (n : Name) : Std.HashSet String :=
    match n.getRoot with
    | .str _ s => if s.startsWith stem then roots.insert s else roots
    | _ => roots
  let mut roots := env.constants.fold (fun roots n _ => add roots n) {}
  for v in views do
    roots := v.decls.foldl (fun roots d => add roots d.name) roots
    roots := v.sigs.foldl (fun roots s => add roots s.name) roots
    roots := v.summaries.foldl (fun roots (n, _) => add roots n) roots
  for i in [0:env.header.moduleNames.size] do
    for d in baseExt.getModuleIREntries env i
        ++ baseExt.getModuleEntries env i do
      roots := add roots d.name
  let mut pre := stem
  let mut k := 0
  while roots.contains pre do
    k := k + 1
    pre := s!"{stem}_{k}"
  return Name.mkSimple pre

/-- The views of the loaded modules. The exported views are read from a
second import of the modules of the module system, at the level at which
such a module imports another. -/
def initialState : CoreM State := do
  let env ← getEnv
  let names := env.header.moduleNames
  let whole := (Array.range names.size).map fun i =>
    { decls := storedDecls env i
      sigs := impureSigExt.getModuleEntries env i
      summaries := functionSummariesExt.getModuleEntries env i : View }
  let roots := (Array.range names.size).filterMap fun i =>
    if isModule env i then some ({ module := names[i]! } : Import) else none
  let mut exported := whole
  if !roots.isEmpty then
    let exportedEnv ← importModules roots {} (level := .exported)
    let mut index : Std.HashMap Name Nat := {}
    for name in exportedEnv.header.moduleNames,
        j in [0:exportedEnv.header.moduleNames.size] do
      index := index.insert name j
    for i in [0:names.size] do
      if isModule env i then
        let view : View :=
          match index[names[i]!]? with
          | some j =>
            { decls := monoExt.getModuleEntries exportedEnv j
              sigs := impureSigExt.getModuleEntries exportedEnv j }
          | none => {}
        exported := exported.set! i view
  return {
    freshPrefix := freshPrefixFor env (whole ++ exported)
    whole, exported, showsWhole := Array.replicate names.size false }

/-- Gives the environment the views that module `i` has of the other modules
of the module system: the whole view if `i` is outside the module system or
imports the module with `import all`, and the exported view otherwise. -/
def showViewsFor (i : Nat) : M Unit := do
  let env ← getEnv
  let all : Std.HashSet Nat :=
    (env.header.moduleData[i]!.imports.filter (·.importAll)).foldl
      (init := {}) fun all imp =>
        match env.getModuleIdx? imp.module with
        | some j => all.insert j.toNat
        | none => all
  for j in [0:env.header.moduleNames.size] do
    if j == i || !isModule env j then continue
    let whole := !isModule env i || all.contains j
    let state ← get
    if state.showsWhole[j]! != whole then
      setView j (if whole then state.whole[j]! else state.exported[j]!)
      set { state with showsWhole := state.showsWhole.set! j whole }

/-! ### Which declarations need types, and which are compiled together -/

/-- The stored declarations of a module that need the types of constructor
indices, and `typed` with the lifted functions among them. These are the
declarations that compute a constructor index, and those that refer to a
lifted function that needs types. A lifted function has lost the types of its
parameters, and Lean uses one for two lambdas with the same mono code, so
the types of its indices are only right for the callers whose rerun calls an
equal function with the same types. A closed term is not rerun: the types of
its indices are those of the code that it replaces (see `closedTermTypes`). -/
def needingTypes (env : Environment) (typed : NameSet)
    (stored : Array (Decl .pure)) : NameSet × NameSet := Id.run do
  let needs (typed : NameSet) (d : Decl .pure) : Bool :=
    foldDecl d false fun found l =>
      found || match l.value with
        | .const n .. => n == ``getObjTagNat || typed.contains n
        | _ => false
  let lifted := stored.filter (isLifted env ·.name)
  let mut typed := typed
  -- A lifted function may call another one.
  let mut changed := true
  while changed do
    changed := false
    for d in lifted do
      if !typed.contains d.name && needs typed d then
        typed := typed.insert d.name
        changed := true
  let mut needed : NameSet := {}
  for d in stored do
    if !isClosedTerm env d.name && needs typed d then
      needed := needed.insert d.name
  return (needed, typed)

/-- The declaration with which Lean compiled the base declaration `n`, if
the name of `n` shows it: the declaration for which a specialisation was
created (`g._at_.f.spec_N` for `f`), or out of which a function was lifted
before specialisation (`f._elam_N`). `isBase` recognises the base
declarations of the module. -/
def compiledWith? (isBase : Name → Bool) (n : Name) : Option Name := Id.run do
  if let .str p s := n then
    if s.startsWith "_elam_" && isBase p then return some p
  let components := n.components.toArray
  for i in [0:components.size] do
    if components[i]! == `_at_ then
      let caller := (components.extract (i + 1) (components.size - 1)).foldl
        Name.appendCore .anonymous
      if isBase caller then return some caller
  return none

/-- The base declarations of a module in the groups in which Lean compiled
them: the declarations of a mutual block, with the specialisations and the
lifted functions that the base phase created for them. Each group is in an
order in which a declaration comes after those of the group to which it
refers. -/
def groupsOf (env : Environment) (base : Array (Decl .pure)) :
    Array (Array (Decl .pure)) := Id.run do
  let byName : NameMap (Decl .pure) :=
    base.foldl (fun m d => m.insert d.name d) {}
  -- Union-find: `parent` leads from each declaration to the representative
  -- of its group.
  let find (parent : NameMap Name) (n : Name) : Name := Id.run do
    let mut n := n
    for _ in [0:base.size] do
      match parent.find? n with
      | some p => if p == n then break else n := p
      | none => break
    return n
  let mut parent : NameMap Name := {}
  for d in base do
    let mut linked := #[]
    if let some info := env.find? d.name then
      linked := info.all.toArray.filter byName.contains
    -- A constant of the program may have the name of a specialisation, but
    -- Lean compiled it on its own.
    if !env.contains d.name then
      if let some other := compiledWith? byName.contains d.name then
        linked := linked.push other
    for other in linked do
      let a := find parent d.name
      let b := find parent other
      if a != b then parent := parent.insert a b
  let mut members : NameMap (Array Name) := {}
  let mut representatives := #[]
  for d in base do
    let r := find parent d.name
    match members.find? r with
    | some names => members := members.insert r (names.push d.name)
    | none =>
      members := members.insert r #[d.name]
      representatives := representatives.push r
  let mut groups := #[]
  for r in representatives do
    let names := (members.find? r).getD #[]
    let inGroup : NameSet := names.foldl (·.insert ·) {}
    -- Depth-first, from the constants of the program first.
    let roots := names.filter env.contains ++ names.filter (!env.contains ·)
    let mut seen : NameSet := {}
    let mut group := #[]
    for root in roots do
      if seen.contains root then continue
      seen := seen.insert root
      let mut stack : Array (Decl .pure × Array Name × Nat) := #[]
      if let some d := byName.find? root then
        stack := stack.push (d, (references d).filter inGroup.contains, 0)
      while !stack.isEmpty do
        let (d, refs, next) := stack.back!
        if h : next < refs.size then
          stack := stack.pop.push (d, refs, next + 1)
          let callee := refs[next]
          if !seen.contains callee then
            seen := seen.insert callee
            if let some d' := byName.find? callee then
              stack := stack.push
                (d', (references d').filter inGroup.contains, 0)
        else
          stack := stack.pop
          group := group.push d
    groups := groups.push group
  return groups

/-- The indices of the groups in an order in which each comes after the
groups to which its base code refers. A cycle between groups is cut where it
is met. -/
def orderOf (groups : Array (Array (Decl .pure))) : Array Nat := Id.run do
  let mut groupOf : NameMap Nat := {}
  for group in groups, g in [0:groups.size] do
    for d in group do
      groupOf := groupOf.insert d.name g
  let callees (g : Nat) : Array Nat :=
    groups[g]!.foldl (init := #[]) fun acc d =>
      (references d).foldl (init := acc) fun acc n =>
        match groupOf.find? n with
        | some h => if h != g then acc.push h else acc
        | none => acc
  let mut seen := Array.replicate groups.size false
  let mut order := #[]
  for start in [0:groups.size] do
    if seen[start]! then continue
    seen := seen.set! start true
    let mut stack : Array (Nat × Array Nat × Nat) :=
      #[(start, callees start, 0)]
    while !stack.isEmpty do
      let (g, hs, next) := stack.back!
      if h : next < hs.size then
        stack := stack.pop.push (g, hs, next + 1)
        let callee := hs[next]
        if !seen[callee]! then
          seen := seen.set! callee true
          stack := stack.push (callee, callees callee, 0)
      else
        stack := stack.pop
        order := order.push g
  return order

/-! ### The rerun of a group -/

/-- Runs passes of Lean's pass manager on declarations of the pure phases. -/
def runPasses (passes : Array Pass) (decls : Array (Decl .pure)) :
    CompilerM (Array (Decl .pure)) := do
  let mut state : (pu : Purity) × Array (Decl pu) := ⟨.pure, decls⟩
  for pass in passes do
    let decls ← withPhase pass.phase do
      state.fst.withAssertPurity pass.phase.toPurity fun h =>
        pass.run (h ▸ state.snd)
    state := ⟨_, decls⟩
  return state.fst.withAssertPurity .pure fun h => h ▸ state.snd

/-- Applies `f` to every binding of a value in the code, and records the new
bindings in the local context of the compiler. -/
partial def mapLetsM (f : LetDecl .pure → CompilerM (LetDecl .pure))
    (c : Code .pure) : CompilerM (Code .pure) := do
  match c with
  | .let d k => return c.updateLet! (← f d) (← mapLetsM f k)
  | .fun d k _ | .jp d k =>
    let d ← d.updateValue (← mapLetsM f d.value)
    return c.updateFun! d (← mapLetsM f k)
  | .cases cs =>
    let alts ← cs.alts.mapMonoM fun alt =>
      return alt.updateCode (← mapLetsM f alt.getCode)
    return c.updateAlts! alts
  | _ => return c

/-- The universe levels that record what the base code shows of a call of
`getObjTagNat` with the type argument `type` and the value `value` (see
`IndexType`). The type recorded is the inductive type that represents the
type argument in the mono phase, as given by Lean's `toMonoType`: the type
itself, except that `Decidable` is represented by `Bool` and a structure
that Lean compiles to its field by the type of that field. The call is not
tracked if there is no such type. -/
def baseIndexType (type value : Arg .pure) : CompilerM (List Level) := do
  let env ← getEnv
  let represented (type : Expr) : CompilerM (Option Name) := do
    let .const typeName _ := (← toMonoType type).getAppFn | return none
    return if env.find? typeName matches some (.inductInfo _) then
      some typeName else none
  let .type type _ := type | return []
  let some typeName ← represented type | return []
  -- `toMonoType` gives the type of the field for a structure that Lean
  -- represents as its field in the mono phase. Lean's `toImpure` does the
  -- same for more structures: those whose other fields are of a void type,
  -- such as the result of an `ST` action. The value is then the field, and
  -- Lean's `getObjTagNat` returns the tag of the field. The exporter would
  -- match at `typeName`, which has one constructor, and give 0.
  if (← hasTrivialImpureStructure? typeName).isSome then
    return [.param typeName, .zero]
  if let .fvar x := value then
    let valueType ← getType x
    -- Lean's library stores a value of any type as a `NonScalar`.
    let isOpaque := valueType.getAppFn.isConstOf ``NonScalar
      || valueType.getAppFn.isConstOf ``PNonScalar
    if !isOpaque then
      if let some valueType ← represented valueType then
        if valueType != typeName then
          return [.param typeName, .param valueType]
  return [.param typeName]

/-- Reruns Lean's passes of the mono phase on the base declarations `group`,
which Lean compiled together. Each constructor index is tracked, unless
`tracked` is unset. Returns the declarations as Lean's `saveMono` pass stores
them. -/
def rerunGroup (group : Array (Decl .pure)) (tracked := true) :
    CompilerM (Array (Decl .pure)) := do
  let manager := builtinPassManager
  let some last :=
      manager.monoPassesNoLambda.findIdx? (·.name == Pass.saveMono.name)
    | throwError "Lean's pass manager has no pass {Pass.saveMono.name}"
  let decls ← group.mapM (·.internalize)
  -- The conversion to the mono phase keeps the variable of each binding.
  let mut types : Std.HashMap FVarId (List Level) := {}
  for d in decls do
    let calls := foldDecl d #[] fun calls l =>
      match l.value with
      | .const ``getObjTagNat _ #[type, value] _ =>
        calls.push (l.fvarId, type, value)
      | _ => calls
    for (x, type, value) in calls do
      if tracked then types := types.insert x (← baseIndexType type value)
  let decls ← runPasses #[toMono] decls
  let decls ← decls.mapM fun d => do
    let value ← d.value.mapCodeM <| mapLetsM fun l => do
      match l.value with
      -- The levels of this constant are those that the rerun writes, and
      -- never those of the program, whose universe parameters may be named
      -- as types are.
      | .const ``getObjTagNat _ args _ =>
        -- A constant without both arguments is marked as such, for the
        -- message.
        let untracked := if args.size == 2 then [] else [.zero]
        l.updateValue
          (.const ``getObjTagNat (types[l.fvarId]?.getD untracked) args)
      | _ => pure l
    let d := { d with value }
    d.saveMono
    pure d
  let decls ← runPasses manager.monoPasses decls
  let mut result := #[]
  for scc in ← splitScc decls do
    result := result
      ++ (← runPasses (manager.monoPassesNoLambda.extract 0 (last + 1)) scc)
  return result

/-! ### The rerun of a module -/

/-- Why the rerun gives no type to a call of `getObjTagNat` with the levels
`us` in the declaration `name`, if it gives none (see `IndexType`). -/
def untypedCause (name : Name) (us : List Level) : Option String :=
  match indexType us with
  | .known _ => none
  | .cast typeName valueType =>
    some s!"{name} takes the constructor index of a value of type \
      {valueType} as that of a value of type {typeName}, which the \
      constructors of {valueType} cannot give"
  | .function =>
    some s!"{name} uses getObjTagNat as a function, without the value \
      whose constructor index it computes, so the index has no type"
  | .wrapper typeName =>
    some s!"{name} takes the constructor index of a value of type \
      {typeName}, which Lean represents as the only field of the \
      structure that exists at run time, so the index would be that of \
      the field"
  | .unknown =>
    some s!"{name} takes a constructor index (getObjTagNat) at a type \
      that is not an inductive type"

/-- Compares the declaration `r` of a rerun with the stored declaration `s`,
and the functions that the rerun lifted for `r`, given by `lifted`, with the
stored functions that `s` calls at the same places. `stored` contains the
stored declarations of the module. Returns `found` with the stored
declarations compared, each with the types of its constructor indices, or the
reason why the rerun does not give these types. -/
partial def reproduce (lifted stored : NameMap (Decl .pure))
    (table : NameMap Tracked) (r s : Decl .pure)
    (found : NameMap (Decl .pure)) : Except String (NameMap (Decl .pure)) := do
  let some matching := matchDecl lifted.contains r s
    | throw s!"the rerun of Lean's mono passes does not give the code that \
        Lean stored for {s.name}"
  let mut found := found
  for (a, b) in matching.lifted do
    let some ra := lifted.find? a
      | throw s!"the rerun of {s.name} calls {a}, which it did not create"
    let some sb := stored.find? b
      | throw s!"{s.name} calls {b} where its rerun calls a function that \
          it lifted, and {b} is not a declaration of the module"
    found ← reproduce lifted stored table ra sb found
  for (_, us) in matching.types.toList do
    if let some cause := untypedCause s.name us then throw cause
  let tracked := withTypes matching.types s
  let earlier ←
    match found.find? s.name, table.find? s.name with
    | some d, _ | none, some (.decl d) => pure (some d)
    | none, some (.refused cause) => throw cause
    | none, some _ =>
      throw s!"{s.name} is not exported, since Lean shares it between two \
        pieces of code that take the constructor index of two different \
        types"
    | none, none => pure none
  if earlier.any (· != tracked) then
    throw s!"Lean shares {s.name} between two pieces of code that take the \
      constructor index of two different types"
  return found.insert s.name tracked

/-- Whether the declaration `r` of a rerun without tracking is the stored
declaration `s`, and the functions that the rerun lifted for `r`, given by
`lifted`, are the stored functions that `s` calls at the same places.
Returns `seen` with the stored declarations compared. -/
partial def reproducesUntracked (lifted stored : NameMap (Decl .pure))
    (r s : Decl .pure) (seen : NameSet) : Option NameSet := do
  let matching ← matchDecl lifted.contains r s
  let mut seen := seen.insert s.name
  for (a, b) in matching.lifted do
    seen ← reproducesUntracked lifted stored (← lifted.find? a)
      (← stored.find? b) seen
  return seen

/-- Whether the declaration `r` of the tracked rerun evaluates what the
stored declaration `s` evaluates, and nothing else: `r` is the code of `s`,
except that it may match on a variable where `s` does not, with the code of
`s` in each alternative, and may have a join point where `s` has the code of
the join point in place of each jump. The functions that the rerun lifted
for `r`, given by `lifted`, are compared in the same way with the stored
functions that `s` calls at the same places. Returns `seen` with the pairs
of functions compared. Otherwise returns what to add to the message that
the two cannot be shown to make the same computations: nothing, or that a
comparison was abandoned (see `maxSteps`).

The variables of `r` correspond to those of `s` throughout. A parameter of a
join point that both have is the same parameter of the stored join point in
every alternative of an added match. A parameter of a join point that only
`r` has stands, at each jump, for the argument of that jump, and matches
nothing if that argument is not a variable of `s`.

Lean merges two alternatives whose code is the same, and then removes the
code that computed the value matched on, if nothing else uses it. The rerun
keeps the alternatives apart, and with them that code. Where it is a call,
the rerun would make a call that Lean's code does not make. -/
partial def refines (lifted stored : NameMap (Decl .pure)) (r s : Decl .pure)
    (seen : Array (Name × Name)) : Except String (Array (Name × Name)) := do
  let (equal, matching) := compareDecl lifted.contains r s (refine := true)
  if !equal then
    throw <|
      if matching.steps < maxSteps then ""
      else s!": the comparison of {s.name} with its rerun was abandoned \
        after {maxSteps} steps"
  let mut seen := seen
  for (a, b) in matching.lifted do
    if seen.contains (a, b) then continue
    seen := seen.push (a, b)
    let (some ra, some sb) := (lifted.find? a, stored.find? b) | throw ""
    seen ← refines lifted stored ra sb seen
  return seen

/-- `found` with the functions that a rerun lifted, given by `lifted`, to
which `d` refers directly or through one another, each after those to which
it refers. -/
partial def liftedFor (lifted : NameMap (Decl .pure)) (d : Decl .pure)
    (found : Array (Decl .pure)) : Array (Decl .pure) :=
  (references d).foldl (init := found) fun found n =>
    match lifted.find? n with
    | some l =>
      let found := liftedFor lifted l found
      if found.any (·.name == n) then found else found.push l
    | none => found

/-- The outcomes for the stored declarations `failed` of a group in which
Lean merged code that takes the constructor index of two types (see
`merged?`). `tracked` is the result of the tracked rerun. Each declaration is
exported from it (see `Tracked.rerun`), provided that callers cannot tell the
difference: the rerun must produce the declaration, with the parameters and
the type of the stored one. The stored lifted functions among `failed` are no
longer used. Otherwise returns the reason why the rerun cannot replace the
stored code, or no reason if an index of the rerun has no type, in which
case the declarations stay rejected for that. `stored` contains the stored
declarations of the module, and `isTaken` recognises the names that a new
function must not have. -/
def exportedFromRerun (env : Environment) (stored : NameMap (Decl .pure))
    (isTaken : Name → Bool) (failed : Array Name)
    (tracked : Array (Decl .pure)) :
    Except (Option String) (Array (Name × Tracked)) := do
  let lifted : NameMap (Decl .pure) := tracked.foldl (init := {}) fun m d =>
    if isLifted env d.name then m.insert d.name d else m
  let products : NameSet := tracked.foldl (·.insert ·.name) {}
  let sameAsStored (m : Name) : Bool :=
    match tracked.find? (·.name == m), stored.find? m with
    | some r, some s => (reproduce lifted stored {} r s {}).toBool
    | _, _ => false
  let mut reruns := #[]
  let mut new := #[]
  let mut partners := #[]
  for n in failed do
    if isLifted env n then continue
    let some r := tracked.find? (·.name == n)
      | throw (some s!"does not produce {n}, to which other declarations \
          may refer")
    let some s := stored.find? n
      | throw (some s!"produces {n}, which is not stored")
    let sameParams := r.params.size == s.params.size
      && (r.params.zip s.params).all fun (p, q) =>
        p.type == q.type && p.borrow == q.borrow
    if !(sameParams && r.type == s.type && r.safe == s.safe
        && r.inlineAttr? == s.inlineAttr?) then
      throw (some s!"gives {n} other parameters or another type")
    let pairs ←
      match refines lifted stored r s #[] with
      | .ok pairs => pure pairs
      | .error abandoned =>
        throw (some s!"cannot be shown to make the same computations as \
          Lean's code for {n}{abandoned}")
    new := liftedFor lifted r new
    reruns := reruns.push r
    partners := partners.push pairs
  for d in reruns ++ new do
    let typed := foldDecl d true fun typed l =>
      typed && match l.value with
        | .const ``getObjTagNat us .. => (indexType us matches .known _)
        | _ => true
    if !typed then throw none
    -- The code refers to other declarations of the rerun. A lifted function
    -- is exported with it, and a declaration of `failed` is exported from
    -- the rerun under the same name. For any other one the stored
    -- declaration is exported, so it must be the declaration of the rerun.
    let missing := foldDecl d none fun missing l =>
      match l.value with
      | .const m .. =>
        if lifted.contains m || !products.contains m || failed.contains m
            || sameAsStored m
        then missing else some m
      | _ => missing
    if let some m := missing then
      throw (some s!"gives code for {d.name} that refers to {m}, for which \
        it does not give the stored code")
  -- A new function keeps the name that the rerun gave it, unless a stored
  -- declaration has that name.
  let mut names : NameMap Name := {}
  for l in new do
    let stem :=
      match l.name.eraseMacroScopes with
      | .str _ s => s
      | _ => "_lam"
    let mut name := l.name
    let mut i := 0
    while isTaken name || names.any (fun _ n => n == name) do
      i := i + 1
      name := parentName l.name ++ Name.mkSimple s!"{stem}_{i}"
    names := names.insert l.name name
  let rename (d : Decl .pure) : Decl .pure :=
    { mapNames (fun n => (names.find? n).getD n) d with levelParams := [] }
  let mut outcomes := #[]
  for r in reruns, pairs in partners do
    let pairs := pairs.map fun (l, s) => ((names.find? l).getD l, s)
    outcomes := outcomes.push
      (r.name, .rerun (rename r) ((liftedFor lifted r #[]).map rename) pairs)
  for n in failed do
    if isLifted env n then outcomes := outcomes.push (n, .unused)
  return outcomes

/-- Whether Lean merged code that takes the constructor index of two types
in the stored declarations `failed` of a group, which the tracked rerun did
not reproduce. This is the case if the rerun without tracking, whose result
is `untracked`, gives the stored code of each of them: the difference then
comes from the tracking alone. No type is right for the stored code. -/
def merged? (env : Environment) (stored : NameMap (Decl .pure))
    (failed : Array Name) (untracked : Array (Decl .pure)) : Bool :=
  let lifted : NameMap (Decl .pure) := untracked.foldl (init := {}) fun m d =>
    if isLifted env d.name then m.insert d.name d else m
  let seen : Option NameSet := do
    let mut seen : NameSet := {}
    for n in failed do
      if isLifted env n then continue
      seen ← reproducesUntracked lifted stored
        (← untracked.find? (·.name == n)) (← stored.find? n) seen
    return seen
  seen.any fun seen => failed.all seen.contains

/-- Whether a declaration refers to a constant for which `stale` holds. -/
def refersTo (stale : Name → Bool) (d : Decl .pure) : Bool :=
  foldDecl d false fun found l =>
    found || match l.value with
      | .const n .. => stale n
      | _ => false

/-- Records that the rerun does not give the types of those of the
declarations `names` that have no outcome yet. -/
def refuse (names : Array Name) (cause : String) : M Unit :=
  modify fun s =>
    let table := names.foldl (init := s.table) fun table n =>
      if table.contains n then table else table.insert n (.refused cause)
    { s with table }

def rerunModule (i : Nat) : M Unit := do
  let env ← getEnv
  let stored := (← get).whole[i]!.decls
  let (needed, typed) := needingTypes env (← get).typed stored
  modify fun s => { s with typed }
  if needed.isEmpty then return
  let storedMap : NameMap (Decl .pure) :=
    stored.foldl (fun m d => m.insert d.name d) {}
  let sigs : NameMap (Signature .impure) :=
    (← get).whole[i]!.sigs.foldl (fun m s => m.insert s.name s) {}
  let summaries : NameMap UnreachableBranches.Value :=
    (← get).whole[i]!.summaries.foldl (fun m (n, v) => m.insert n v) {}
  let ir := baseExt.getModuleIREntries env i
  let base := if ir.isEmpty then baseExt.getModuleEntries env i else ir
  let groups := groupsOf env base
  let mut groupOf : NameMap Nat := {}
  for group in groups, g in [0:groups.size] do
    for d in group do
      groupOf := groupOf.insert d.name g
  -- The stored declarations that Lean created from each group, and the
  -- groups to rerun.
  let mut members : Array (Array Name) := Array.replicate groups.size #[]
  let mut wanted := Array.replicate groups.size false
  let mut hidden : NameSet := {}
  for d in stored do
    match groupOf.find? (origin env d.name) with
    | some g =>
      members := members.modify g (·.push d.name)
      if needed.contains d.name then wanted := wanted.set! g true
    | none =>
      if needed.contains d.name then
        let cause := s!"Lean stored no base form from which to rerun {d.name}"
        refuse #[d.name] cause
  for g in [0:groups.size] do
    if wanted[g]! then
      hidden := members[g]!.foldl (·.insert ·) hidden
  showViewsFor i
  -- Lean compiled a declaration before the mono forms, the signatures and
  -- the summaries of its group existed. The stored ones are therefore hidden
  -- until their group is rerun. Lean looks a declaration up first in what it
  -- stored for the interpreter, which no public function changes. A module
  -- whose declarations are stored there is rerun under fresh names, which
  -- are only found in the local state.
  /- CR mshinwell: the fresh names would not be needed if Lean had a public
     function that replaces the entries of an extension that
     `PersistentEnvExtension.getModuleIREntries` reads (the field
     `irBaseExts` of `Kernel.Environment`). -/
  let isFresh := !(monoExt.getModuleIREntries env i).isEmpty
  let restore := localStateOf env
  let toFresh := toFresh (← get).freshPrefix
  let ofFresh := ofFresh (← get).freshPrefix
  if isFresh then
    let names := stored.map (·.name) ++ base.map (·.name)
    modify fun s => { s with fresh := names.foldl (·.insert ·) s.fresh }
    -- The attribute `never_extract`, which Lean's `cse` pass looks up by the
    -- name of the function called, is given to the fresh names for which
    -- Lean's test holds. The test also holds for a name of the compiler of
    -- which a prefix has the attribute.
    modifyEnv fun env => names.foldl (init := env) fun env n =>
      if hasNeverExtractAttribute env n
          && !neverExtractAttr.hasTag env (toFresh n) then
        neverExtractAttr.ext.addEntry env (toFresh n)
      else env
  let fresh := (← get).fresh
  let enter (n : Name) : Name := if fresh.contains n then toFresh n else n
  -- Makes the stored declarations `names` visible to the groups rerun later.
  let reveal (names : Array Name) : M Unit := do
    let table := (← get).table
    modifyEnv fun env => names.foldl (init := env) fun env n =>
      let env :=
        match storedMap.find? n with
        | some d => monoExt.addEntry env (mapNames enter (viewOf table d))
        | none => env
      let env :=
        match sigs.find? n with
        | some sig => impureSigExt.addEntry env { sig with name := enter n }
        | none => env
      match summaries.find? n with
      | some v => functionSummariesExt.addEntry env (enter n, v)
      | none => env
  if isFresh then
    reveal ((stored.map (·.name)).filter (!hidden.contains ·))
  else
    let whole := (← get).whole[i]!
    let table := (← get).table
    setView i
      { decls := (whole.decls.filter (!hidden.contains ·.name)).map
          (viewOf table)
        sigs := whole.sigs.filter (!hidden.contains ·.name)
        summaries := whole.summaries.filter (!hidden.contains ·.1) }
  -- The stored lifted functions of the groups in which Lean merged code.
  let mut mergedLifted : Array Name := #[]
  for g in orderOf groups do
    if !wanted[g]! then continue
    let restoreGroup := localStateOf (← getEnv)
    let group := groups[g]!.map (mapNames enter)
    let rerun (tracked : Bool) : M (Except String (Array (Decl .pure))) := do
      -- Lean keeps the cache of lifted functions for the module. It is
      -- emptied for each group, so that the result does not depend on the
      -- order of the groups. `reproduce` finds the functions that Lean
      -- shared between groups.
      modifyEnv fun env =>
        auxDeclCacheExt.toEnvExtension.setState env ([], {})
      let result ← Core.tryCatchRuntimeEx
        (do
          let decls ← (rerunGroup group tracked).run (phase := .base)
          pure (Except.ok decls))
        fun e => do
          pure (Except.error s!"the rerun of Lean's mono passes failed: \
            {← e.toMessageData.toString}")
      modifyEnv restoreGroup
      return result.bind fun decls =>
        -- A reference to the stored form of a declaration that is rerun
        -- under a fresh name could bring in code that is not tracked.
        match decls.find? (refersTo fresh.contains) with
        | some d =>
          .error s!"the rerun of {ofFresh d.name} refers to a stored \
            declaration of a module that is rerun under fresh names"
        | none =>
          let decls := decls.map (mapNames ofFresh)
          -- The passes give a name that is free to each declaration that
          -- they create, as they did when Lean compiled the group. Under
          -- fresh names they may choose a name that, without the prefix, is
          -- that of a declaration of the program. The code of the rerun
          -- would then be compared with that declaration.
          let created := decls.find? fun d =>
            !group.any (ofFresh ·.name == d.name)
              && (env.contains d.name || groupOf.contains d.name)
          match created with
          | some d =>
            .error s!"the rerun of Lean's mono passes creates a declaration \
              named {d.name}, which the program declares"
          | none => .ok decls
    let result ← rerun true
    let names := members[g]!.filter needed.contains
    match result with
    | .error cause => refuse names cause
    | .ok decls =>
      let lifted : NameMap (Decl .pure) := decls.foldl (init := {}) fun m d =>
        if isLifted env d.name then m.insert d.name d else m
      -- The declarations that have their own names in the rerun, each
      -- with the functions that the rerun lifted for it, which are compared
      -- with the stored functions called at the same places. Then the
      -- functions that the rerun lifted and that have no outcome yet, each
      -- compared with the stored function of the same name. The types that
      -- such a comparison gives a stored function are used only by a
      -- declaration that is reproduced, whose rerun must give the function
      -- the same types (`reproduce`). In a group with merged code, the
      -- function is not exported unless such a declaration calls it.
      for d in decls.filter (!lifted.contains ·.name) ++ decls.filter
          (lifted.contains ·.name) do
        let table := (← get).table
        if !needed.contains d.name || table.contains d.name then continue
        let some s := storedMap.find? d.name | continue
        match reproduce lifted storedMap table d s {} with
        | .ok found =>
          modify fun s =>
            let table := found.foldl (init := s.table) fun table n d =>
              table.insert n (.decl d)
            { s with table }
        | .error cause =>
          if !lifted.contains d.name then
            modify fun s =>
              { s with table := s.table.insert d.name (.refused cause) }
      refuse names "the rerun of Lean's mono passes does not produce it"
      let table := (← get).table
      let failed := names.filter fun n =>
        !(table.find? n matches some (.decl _))
      -- An index of the rerun that has no type is not the result of a
      -- merge, and the declarations stay rejected for that.
      let typed := decls.all fun d =>
        foldDecl d true fun typed l =>
          typed && match l.value with
            | .const ``getObjTagNat us .. => (indexType us matches .known _)
            | _ => true
      if !failed.isEmpty && !typed then
        -- The declarations are rejected for that index, whether or not the
        -- rest of their code is the stored code. Lean may have merged the
        -- call with another one, in which case the comparison fails first.
        let cause := decls.findSome? fun d =>
          foldDecl d none fun cause l =>
            cause <|> match l.value with
              | .const ``getObjTagNat us .. => untypedCause d.name us
              | _ => none
        if let some cause := cause then
          modify fun s =>
            let table := failed.foldl (init := s.table) fun table n =>
              if isLifted env n then table
              else table.insert n (.refused cause)
            { s with table }
      if !failed.isEmpty && typed then
        if let .ok untracked ← rerun false then
          if merged? env storedMap failed untracked then
            -- A new function has a name that is a prefix of no name in
            -- use: of no constant, and of no declaration or signature that
            -- Lean's compiler stored for a module. The names that the
            -- lowering derives from it (`f._boxed`, `f._boxed_const_N`) are
            -- then free as well. Lean puts the suffix `_boxed_const_N`
            -- before the macro scopes of a hygienic name and the suffix
            -- `_boxed` after them, so the names are compared both as they
            -- are and without their macro scopes. This only avoids the
            -- names: the export fails if a declaration that it creates has
            -- the name of another one (see `exportModule`).
            let mut inUse : Array Name :=
              env.constants.fold (fun names n _ => names.push n) #[]
            for v in (← get).whole ++ (← get).exported do
              inUse := v.decls.foldl (·.push ·.name) inUse
              inUse := v.sigs.foldl (·.push ·.name) inUse
            let isTaken (n : Name) :=
              let erased := n.eraseMacroScopes
              inUse.any fun m =>
                n.isPrefixOf m || erased.isPrefixOf m.eraseMacroScopes
            let outcomes :=
              match exportedFromRerun env storedMap isTaken failed decls with
              | .ok outcomes => outcomes
              | .error (some cause) =>
                failed.map fun n => (n, .refused s!"Lean's code for {n} takes \
                  the constructor indices of two types at one call, and the \
                  rerun of Lean's mono passes that keeps the two apart \
                  {cause}")
              | .error none => #[]
            modify fun s =>
              let table := outcomes.foldl (init := s.table) fun table (n, t) =>
                table.insert n t
              { s with table }
            if !outcomes.isEmpty then
              mergedLifted :=
                mergedLifted ++ members[g]!.filter (isLifted env)
    reveal members[g]!
  -- A stored lifted function of a group with merged code that the rerun
  -- reproduced under the same name is exported only if a declaration of
  -- the module that the rerun reproduced calls it. Otherwise only
  -- declarations that are exported from the rerun, or rejected, called it.
  -- This is decided here, when every group has been rerun, since Lean
  -- shares a lifted function with the declarations that it compiles later.
  -- Until then the function has the types that its comparison gave it. A
  -- declaration of a later group that calls it is reproduced only if its
  -- rerun gives the function these types (`reproduce`).
  let table := (← get).table
  let isKept (n : Name) := table.find? n matches some (.decl _)
  let mut reached : NameSet := {}
  let mut stack := (stored.map (·.name)).filter fun n =>
    !isLifted env n && isKept n
  while !stack.isEmpty do
    let n := stack.back!
    stack := stack.pop
    let some d := storedMap.find? n | continue
    for m in references d do
      if isLifted env m && !reached.contains m then
        reached := reached.insert m
        stack := stack.push m
  let unreached := mergedLifted.filter fun n =>
    isKept n && !reached.contains n
  modify fun s =>
    { s with table := unreached.foldl (·.insert · .unused) s.table }
  let table := (← get).table
  modify fun s =>
    { s with
      whole := s.whole.modify i fun v =>
        { v with decls := v.decls.map (viewOf table) }
      exported := s.exported.modify i fun v =>
        { v with decls := v.decls.map (viewOf table) } }
  if !isFresh then
    modifyEnv restore
    setView i (← get).exported[i]!
    modify fun s => { s with showsWhole := s.showsWhole.set! i false }

/-- The stored declarations that need the types of constructor indices, in
all the loaded modules, each with the outcome of the rerun of the group in
which Lean compiled it. The environment is left as it was. -/
def run : CoreM (NameMap Tracked) := do
  let env ← getEnv
  try
    withAtLeastMaxRecDepth 8192 do
      let state ← initialState
      for i in [0:env.header.moduleNames.size] do
        if isModule env i then setView i state.exported[i]!
      let act : M Unit := do
        for i in [0:env.header.moduleNames.size] do
          rerunModule i
      let ((), state) ← act.run state
      return state.table
  finally
    setEnv env

end Rerun

end LcnfExport
