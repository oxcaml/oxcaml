(* TEST
 flags = "-extension-universe upstream_compatible";
 oxpect;
*)

module type Test1 = sig
    val unbound_variable : 'a . 'a -> 'b
end

[%%expect.error {|
File "_", line 1, characters 38-40:
Error: The type variable 'b is unbound in this type declaration.
Hint: Explicit quantification requires quantifying all type variables for compatibility with upstream OCaml.
Enable non-erasable extensions to disable this check.
|}]
[%%expect.type {|
|}]

module type Test2 = sig
    val wildcard : 'a . _ option -> 'a
end

[%%expect.error {|
File "_", line 1, characters 24-25:
Error: A type wildcard _ is not allowed in this type declaration.
Hint: Explicit quantification requires quantifying all type variables for compatibility with upstream OCaml.
Enable non-erasable extensions to disable this check.
|}]
[%%expect.type {|
|}]
