(* TEST
 oxpect;
*)

type synonym = 'a -> 'a

[%%expect.error {|
File "_", line 1, characters 15-17:
Error: The type variable 'a is unbound in this type declaration.
|}]
[%%expect.type {|
|}]

type record = { contents: 'a }

[%%expect.error {|
File "_", line 1, characters 26-28:
Error: The type variable 'a is unbound in this type declaration.
|}]
[%%expect.type {|
|}]

type wrapper = Wrapper of 'a

[%%expect.error {|
File "_", line 1, characters 26-28:
Error: The type variable 'a is unbound in this type declaration.
|}]
[%%expect.type {|
|}]

(* This type secretly has a type variable in it *)
type polyvariant = [> `C]

[%%expect.error {|
File "_", line 1, characters 0-25:
Error: A type variable is unbound in this type declaration.
       In type [> `C ] as 'a the variable 'a is unbound
|}]
[%%expect.type {|
|}]

type 'a only_one = 'a * 'b

[%%expect.error {|
File "_", line 1, characters 24-26:
Error: The type variable 'b is unbound in this type declaration.
|}]
[%%expect.type {|
|}]

type extensible = ..
type extensible += Extension of 'a

[%%expect.error {|
File "_", line 1, characters 32-34:
Error: The type variable 'a is unbound in this type declaration.
|}]
[%%expect.type {|
|}]
