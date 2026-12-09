(* TEST
 oxpect;
*)

(* This file tests how unique and once are interpreted in signatures
   especially when currying is involved *)

(* When a [unique] argument appears in a function type with multiple arguments,
return modes are implicitly once until the final argument. *)
type equ_fn = unit
constraint
'a -> 'b @ unique -> 'c -> 'd -> 'e
= 'a -> 'b @ unique -> ('c -> ('d -> 'e) @ once) @ once
[%%expect.type {|
type equ_fn = unit
|}]

(* similar for once *)
type equ_fn = unit
constraint
'a -> 'b @ once -> 'c -> 'd -> 'e
= 'a -> 'b @ once -> ('c -> ('d -> 'e) @ once) @ once
[%%expect.type {|
type equ_fn = unit
|}]

(* uniqueness of closures are by default aliased,
   regardless of anything; unique would be better
   except for some backward compatibility issues *)
type equ_fn = unit
constraint
'a -> 'b @ unique -> 'c -> 'd -> 'e
= 'a -> 'b @ unique -> ('c -> ('d -> 'e) @ unique once) @ unique once
[%%expect.error {|
File "_", lines 2-3, characters 0-69:
Error: The type constraints are not consistent.
       Type 'a -> 'b @ unique -> 'c -> 'd -> 'e is not compatible with type
         'a -> 'b @ unique -> ('c -> ('d -> 'e) @ once unique) @ once unique
       Type 'b @ unique -> 'c -> 'd -> 'e is not compatible with type
         'b @ unique -> ('c -> ('d -> 'e) @ once unique) @ once unique
|}]
[%%expect.type {|
|}]

type distinct_sarg = unit constraint int @ unique -> int = int -> int
[%%expect.error {|
File "_", line 1, characters 37-69:
Error: The type constraints are not consistent.
       Type int @ unique -> int is not compatible with type int -> int
|}]
[%%expect.type {|
|}]
type distinct_sret = unit constraint int -> int @ unique = int -> int
[%%expect.error {|
File "_", line 1, characters 37-69:
Error: The type constraints are not consistent.
       Type int -> int @ unique is not compatible with type int -> int
|}]
[%%expect.type {|
|}]
type distinct_sarg_sret = unit constraint int @ unique -> int = int @ unique -> int @ unique
[%%expect.error {|
File "_", line 1, characters 42-92:
Error: The type constraints are not consistent.
       Type int @ unique -> int is not compatible with type
         int @ unique -> int @ unique
|}]
[%%expect.type {|
|}]
