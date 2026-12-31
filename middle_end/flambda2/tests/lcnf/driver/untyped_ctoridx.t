A constructor index is rejected where the rerun of Lean's mono passes gives
it no type (see lean/tools/LcnfExport/Rerun.lean). The cases are an index
at a type that is not an inductive type, the primitive used as a function
without its value, an index at a type of the runtime or at a structure
that Lean represents as its field, a declaration compiled under a compiler
option that changes its code, an index of a value that the program cast
from another inductive type, and code that Lean compiled once for the
indices of two types where the rerun cannot replace it: the rerun makes a
call that Lean's code has removed, so that it cannot be shown to make the
same computations, Lean moved the merged index into a closed term, or the
rerun keeps a parameter that Lean's code has removed. Mergedindices.lean
has the merged code that the exporter does compile.
The check of casts rejects the cast of Indexcast.lean first. With the
option that accepts the cast, the constructor index is still rejected.

  $ cat > Indexvariable.lean <<'END'
  > unsafe def tagOf {α : Type} (x : α) : Nat := getObjTagNat x
  > END
  $ ocamlopt_lean -O3 -I _lean -c Indexvariable.lean > variable.log 2>&1
  [2]
  $ grep -o -F \
  >   'declaration tagOf._redArg: cannot compile a constructor index' \
  >   variable.log
  declaration tagOf._redArg: cannot compile a constructor index
  $ grep -o -F 'at a type that is not an inductive type' variable.log
  at a type that is not an inductive type
  $ cat > Indexfunction.lean <<'END'
  > inductive Mixed where | none | one (n : Nat) | some
  > @[noinline, nospecialize] def apply (f : Mixed → Nat) (x : Mixed) := f x
  > @[noinline] unsafe def idx (x : Mixed) : Nat := apply getObjTagNat x
  > END

The closed term that Lean moved out of idx is lowered before idx, and the
check of the lowered code rejects it (usesTagAsFunction in
lean/tools/LcnfExport/ToSexp.lean). Without that check the message would
name idx, which the rerun rejects.

  $ ocamlopt_lean -O3 -I _lean -c Indexfunction.lean > function.log 2>&1
  [2]
  $ grep -o -F "declaration idx._closed_0: cannot compile a constructor \
  > index: the code uses getObjTagNat as a function" function.log
  declaration idx._closed_0: cannot compile a constructor index: the code uses getObjTagNat as a function
  $ cat > Indexoption.lean <<'END'
  > inductive Mixed where | none | one (n : Nat) | some
  > def twice (n : Nat) : Nat := n + n
  > set_option compiler.small 0 in
  > @[noinline] def idx (x : Mixed) : Nat := twice x.ctorIdx
  > END
  $ ocamlopt_lean -O3 -I _lean -c Indexoption.lean > option.log 2>&1
  [2]
  $ grep -o -F 'does not give the code that Lean stored for idx' option.log
  does not give the code that Lean stored for idx
  $ cat > Indexruntime.lean <<'END'
  > unsafe def tagOf (n : Nat) : Nat := getObjTagNat n
  > END
  $ ocamlopt_lean -O3 -I _lean -c Indexruntime.lean > runtime.log 2>&1
  [2]
  $ grep -o -F \
  >   'cannot compile a constructor index of a value of type Nat' \
  >   runtime.log
  cannot compile a constructor index of a value of type Nat
  $ cat > Indexwrapper.lean <<'END'
  > inductive Mixed where | none | one (n : Nat) | some
  > unsafe def idx (x : ST.Out Unit Mixed) : Nat := getObjTagNat x
  > END
  $ ocamlopt_lean -O3 -I _lean -c Indexwrapper.lean > wrapper.log 2>&1
  [2]
  $ grep -o -F \
  >   'which Lean represents as the only field of the structure' \
  >   wrapper.log
  which Lean represents as the only field of the structure
  $ cat > Indexlate.lean <<'END'
  > inductive Mixed where | none | one (n : Nat) | some
  > @[noinline] def size (_α : Type) (n : Nat) : Nat := n * 2
  > def idx (m : Mixed) (n : Nat) : Nat :=
  >   size Nat n + size String n + m.ctorIdx
  > attribute [never_extract] size
  > END
  $ ocamlopt_lean -O3 -I _lean -c Indexlate.lean > late.log 2>&1
  [2]
  $ grep -o -F 'does not give the code that Lean stored for idx' late.log
  does not give the code that Lean stored for idx
  $ cat > Indexcast.lean <<'END'
  > inductive Mixed where | none | one (n : Nat) | some
  > inductive Flag where | off | on
  > unsafe def asFlagImpl (m : Mixed) : Flag := unsafeCast m
  > @[implemented_by asFlagImpl] def asFlag (_ : Mixed) : Flag := .off
  > @[noinline] def idx (m : Mixed) : Nat := (asFlag m).ctorIdx
  > END
  $ ocamlopt_lean -O3 -I _lean -c Indexcast.lean > cast.log 2>&1
  [2]
  $ grep -o -F 'asFlag changes the type of a value from Mixed to Flag' cast.log
  asFlag changes the type of a value from Mixed to Flag
  $ ocamlopt_lean -O3 -I _lean -lean-allow-unsafe-casts -c Indexcast.lean \
  >   > cast_allowed.log 2>&1
  [2]
  $ grep -o -F \
  >   'of a value of type Mixed as that of a value of type Flag' \
  >   cast_allowed.log
  of a value of type Mixed as that of a value of type Flag
  $ cat > Indexcall.lean <<'END'
  > inductive Mixed where | none | one (n : Nat) | some
  > inductive Flag where | off | on
  > inductive Tag where | mixed | flag
  > def Tag.type : Tag → Type
  >   | .mixed => Mixed
  >   | .flag => Flag
  > @[noinline] def look (t : Tag) : Tag :=
  >   dbg_trace "looked up"
  >   t
  > structure Dyn where
  >   tag : Tag
  >   val : (look tag).type
  > @[noinline] def idx (d : Dyn) : Nat :=
  >   Tag.casesOn (motive := fun t => t.type → Nat) (look d.tag)
  >     (fun a => Mixed.ctorIdx a) (fun a => Flag.ctorIdx a) d.val
  > END
  $ ocamlopt_lean -O3 -I _lean -c Indexcall.lean > call.log 2>&1
  [2]
  $ grep -o -F "cannot be shown to make the same computations as Lean's \
  > code for idx" call.log
  cannot be shown to make the same computations as Lean's code for idx
  $ cat > Indexrewritten.lean <<'END'
  > inductive Mixed where | none | one (n : Nat) | some
  > inductive Flag where | off | on
  > inductive Tag where | mixed | flag
  > def Tag.type : Tag → Type
  >   | .mixed => Mixed
  >   | .flag => Flag
  > structure Dyn where
  >   tag : Tag
  >   val : tag.type
  > structure Box where
  >   tag : Tag
  >   h : tag = .mixed
  >   x : Mixed
  > def idx (b : Box) : Nat :=
  >   match (⟨b.tag, b.h ▸ b.x⟩ : Dyn) with
  >   | ⟨.mixed, v⟩ => Mixed.ctorIdx v
  >   | ⟨.flag, v⟩ => Flag.ctorIdx v
  > END
  $ ocamlopt_lean -O3 -I _lean -c Indexrewritten.lean > rewritten.log 2>&1
  [2]
  $ grep -o -F "idx takes the constructor index of a value of type Mixed as \
  > that of a value of type Flag" rewritten.log
  idx takes the constructor index of a value of type Mixed as that of a value of type Flag
  $ cat > Indexclosed.lean <<'END'
  > inductive Mixed where | none | one (n : Nat) | some
  > inductive Flag where | off | on
  > inductive Tag where | mixed | flag
  > def Tag.type : Tag → Type
  >   | .mixed => Mixed
  >   | .flag => Flag
  > structure Dyn where
  >   tag : Tag
  >   val : tag.type
  > instance : Inhabited Dyn := ⟨⟨.mixed, .none⟩⟩
  > @[noinline] partial def entry (n : Nat) : Dyn :=
  >   if n > 100 then entry (n - 100)
  >   else if n % 2 == 0 then ⟨.mixed, .one n⟩ else ⟨.flag, .on⟩
  > @[noinline] def value (d : Dyn) : d.tag.type := d.val
  > def idx (k : Nat) : Nat :=
  >   k + (match h : (entry 3).tag with
  >        | .mixed => Mixed.ctorIdx (h ▸ value (entry 3) : Tag.type .mixed)
  >        | .flag => Flag.ctorIdx (h ▸ value (entry 3) : Tag.type .flag))
  > END
  $ ocamlopt_lean -O3 -I _lean -c Indexclosed.lean > closed.log 2>&1
  [2]
  $ grep -o -F "between two computations that take the constructor index of \
  > two different types" closed.log
  between two computations that take the constructor index of two different types
  $ cat > Indexvariant.lean <<'END'
  > inductive Mixed where | none | one (n : Nat) | some
  > inductive Flag where | off | on
  > def Kind : Bool → Type
  >   | true => Mixed
  >   | false => Flag
  > def idx (b : Bool) (x : Kind b) : Nat :=
  >   match b, x with
  >   | true, m => Mixed.ctorIdx m
  >   | false, f => Flag.ctorIdx f
  > END
  $ ocamlopt_lean -O3 -I _lean -c Indexvariant.lean > variant.log 2>&1
  [2]
  $ grep -o -F 'declaration idx: cannot compile a constructor index' \
  >   variant.log
  declaration idx: cannot compile a constructor index
  $ grep -o -F 'takes the constructor indices of two types at one call' \
  >   variant.log
  takes the constructor indices of two types at one call
