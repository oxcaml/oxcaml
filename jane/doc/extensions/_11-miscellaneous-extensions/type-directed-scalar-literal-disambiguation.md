---
layout: documentation-page
collectionName: Miscellaneous extensions
title: Type-directed disambiguation of scalar literals
---

# Type-directed disambiguation of scalar literals

OCaml already has some type-directed disambiguation. For example, array literals
are disambiguated among `array`s, `iarray`s, and `floatarray`s. More
disambiguation can be enabled with the
`type_directed_scalar_literal_disambiguation` extension (enabled by default).

## Type-directed disambiguation of integer literals

Integer literals with no suffix and no `#` prefix can be disambiguated if their
type can be inferred exactly. Consider the following two expressions:
```ocaml
let four = Int32.add 2 2;;
let my_array = [| #10L; 20; 30 |];;
```
Both of them are accepted, but `my_array` will emit warnings with `-principal`.

A typical pitfall of non-principal type-inference applies: Whether a bare
integer literal is disambiguated or inferred to be `int` can depend on the order
of type-inference.
```ocaml
# let my_array = [| 10; #20L; 30 |];;
                        ^^^^
Error: This constant has type "int64_u" but an expression was expected of type
         "int"

# let four = let two = 2 in Int32.add two two;;
Error: The value two has type int but an expression was expected of type
         int32
```
This can be fixed by changing which literals are disambiguated or adding type
annotations.
```ocaml
# let my_array = [| #10L; 20; 30 |];;
val my_array : int64_u array = [|<abstr>; <abstr>; <abstr>|]
# let four = let two : int32 = 2 in Int32.add two two;;
val four : int32 = 4l
```

Disambiguation also works in patterns.

### Unsigned integer literals

Literals of the types `uint8_u`, `uint16_u`, `uint32_u`, `uint64_u`, and
`unativeint_u` are accessible through type-directed disambiguation.
```ocaml
# let two_two_two : uint8_u = 222;;
val two_two_two : uint8_u = <abstr>
```
Since such literals are interpreted as unsigned, they may not have a leading
"-".

## Type-directed disambiguation of char literals

Char literals may be disambiguated as `uint8_u`.
```ocaml
let _ : uint8_u = 'a';;
let is_alpha (x : uint8_u) =
  match x with
  | 'a'..'z' | 'A'..'Z' -> true
  | _ -> false
;;
```

## Type-directed disambiguation of float literals

Float literals with no suffix and no `#` prefix can be disambiguated if their
type can be inferred exactly.
```ocaml
let four = Float32_u.add 2. 2.
```
Int literals can't be disambiguated to floats:
```ocaml
# let four = Float32_u.add 2 2;;
Error: The constant 2 has type int but an expression was expected of type
         float32_u
```
