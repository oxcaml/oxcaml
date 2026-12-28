---
layout: documentation-page
collectionName: Miscellaneous extensions
title: Bidirectional application typing
---

# Bidirectional application typing

OxCaml uses the expected type of a function call while it checks that call's
arguments. You'll need fewer module paths on constructors or records passed to
polymorphic functions, and many type errors will point at the wrong argument
instead of the whole call. Kinds also propagate mode crossing through
constructors to take advantage of this feature.

```ocaml
type t1 = A | B
type t2 = A | B
let x : t1 option = Option.some A
```

This is also known as bidirectional typechecking. OCaml already did this for
expressions like `let x : t = A`, but not for function applications. This change
imports the upstream [PR #285](https://github.com/ocaml/ocaml/pull/285), first
proposed in 2015.

## Constructors and records

Here are two types that share a constructor name:

```ocaml
type bar = Bar of int
type baz = Bar of string

let bars (xs : int list) : bar list = List.map (fun x -> Bar x) xs
```

The old compiler checked the arguments to `List.map` without looking at the
`bar list` annotation. When it reached `Bar x`, it assumed the type to be `baz`:

```
Error: The value xs has type int list
       but an expression was expected of type string list
       Type int is not compatible with type string
```

Now the compiler unifies the return type of `List.map`, `'b list`, with
`bar list`, and the definition compiles.

This often comes up when you build a container from literals; for example, the
following compiles without qualifying the constructors:

```ocaml
let new_map : My_variant.t Int.Map.t =
  Int.Map.of_alist_exn
    [ 3, Constructor1 34
    ; 5, Constructor2 "hello"
    ]
```

Record literals work the same way. With `type r1 = { x : int }` and
`type r2 = { x : bool }` in scope,
`let recs (xs : int list) : r1 list = List.map (fun x -> { x }) xs` now infers
`r1`.

## More precise errors

Since the expected type is now known before checking, more mismatches get
reported at the argument. Take this Bonsai component:

```ocaml
let component t (_graph @ local) =
  match%sub Bonsai.return false with
  | false -> Bonsai.return 1
  | true -> Bonsai.return 1.0
```

The old error highlighted all of `Bonsai.return 1.0`:

```
Error: This expression has type float Bonsai.t
       but an expression was expected of type int Bonsai.t
       Type float is not compatible with type int
```

The new error highlights just `1.0`:

```
Error: The constant 1.0 has type float
       but an expression was expected of type int
```

## Kinds

OxCaml kind requirements now propagate through type constructors. Take this
example:

```ocaml
type 'a box = Box of 'a
let require_portable : ('a : value mod portable). 'a -> unit = fun _ -> ()

let f x = [ Box x ] |> List.rev |> require_portable
```

The old compiler inferred `'a box list` first, and then couldn't show the list
was portable:

```
Error: This expression has type 'a box list
       but an expression was expected of type ('b : value mod portable)
       The kind of 'a box list is immutable_data with 'a box
         because it's a boxed variant type.
       But the kind of 'a box list must be a subkind of value mod portable
         because of the definition of require_portable at line 2, characters 4-20.
```

Now, the compiler infers `val f : ('a : value mod portable). 'a -> unit`.

## Principality and extension universes

Bidirectional application typing is not principal and is disabled in principal mode.
For example:

```ocaml
let f =
  let k x _ = x in
  fun a b -> (k { x = a } { x = b } : r1)
(* val f : int -> bool -> r1 *)
```

Here `f` gets type `int -> bool -> r1` because `k` has type `'a -> 'b -> 'a`,
so only `{ x = a }` receives the expected type `r1` while `{ x = b }` resolves
to `r2`. If `k` were given the more specific type `'a -> 'a -> 'a`, `f` would
instead get the incomparable type `int -> int -> r1`.

Bidirectional application typing is also not upstream-compatible
and is disabled when the extension universe is limited to erasable extensions.

## Locally abstract types and existentials

In rare cases involving locally abstract types or GADT existentials, unifying
the result type earlier can trigger an existential-escape or ambiguity error
where an annotation was not previously needed. This can happen, for instance,
when a function returns an invariant type abbreviation whose underlying
definition ignores the existential parameter:

```ocaml
type 'a field
type packed = T : 'a field -> packed

module Make (Data : sig type 'a t end) : sig
  type 'a t = 'a Data.t
  val find : 'a field -> 'a t
end = struct
  type 'a t = 'a Data.t
  let find _ = assert false
end

module Sql = Make (struct type 'a t = unit end)

let select (T col) =
  let premium c = Sql.find c in
  premium col
```

Here `premium` has type `'a field -> 'a Sql.t`. Unifying `'a Sql.t` with the
outer expected result type before typing `col` constrains `'a` to live outside
`T`'s scope without expanding `'a Sql.t` to `unit`, so passing `col` then
triggers an existential escape error. Annotating the intermediate result (for
example, `let premium c : unit = Sql.find c`) resolves the error.
