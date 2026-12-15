---
layout: documentation-page
collectionName: Kinds
title: Non-modal bounds
---

# Non-modal bounds

## Externality

The externality axis records whether all a type's values may safely be ignored
by the GC.  This may be because they are OCaml "immediates" (values represented
by a tagged integer), because they are unboxed types like `float#` or `int32_u`,
or because they are allocated elsewhere.

The axis has three possible values, with `external_ < external64 < internal`.
* `external_` means that all values of the type are safely ignored by the
  GC.
* `external64` means that all values of the type are safely ignored by the GC
  _on 64-bit systems_. The only 32-bit target currently supported by the OxCaml
  compiler is bytecode. Note that, although JavaScript and WASM are 32-bit
  platforms and the compiler goes through bytecode to reach them, they still
  count as 64-bit systems for the purpose of this axis because of their unique
  data models.
* `internal` means values of the type may need to be scanned.

The compiler uses the externality axis for certain runtime optimizations. In
particular, updating a mutable reference to a type that is `external_` can skip
the write barrier (i.e., it does not need a call to `caml_modify`).

Writes of types with non-scanned layouts never require a write barrier. For this
reason, the layouts `value_or_null non_pointer`, `bits8`, `bits16`, `bits32`,
`bits64`, `float32`, `float64`, `untagged_immediate`, `vec128`, `vec256`,
`vec512`, `void`, and `word` are all inherently `mod external_`, and the layout
`value_or_null non_pointer64` is inherently `mod external64`. (So are their
sublayouts, such as `value non_pointer`, the layout of `immediate`.)

Note that, while `non_pointer`/`non_pointer64` imply
`mod external_`/`mod external64`, the converse does not hold; in particular,
out-of-heap blocks (externally-allocated blocks colored `NOT_MARKABLE`) can be
safely ignored by the GC, but they are still represented as pointers.

In the future, we plan to make externality a mode, rather than just a property
of types.
