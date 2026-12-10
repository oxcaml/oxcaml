(* TEST
 oxpect;
*)

let facto n =   (* missing [rec] *)
   if n = 0 then 1 else n * facto (n-1)

[%%expect.error {|
File "_", line 1, characters 28-33:
Error: Unbound value facto
Hint: If this is a recursive definition,
you should add the rec keyword on line 0
|}]
[%%expect.type {|
|}];;

let x = 3 in
let f x = f x in
()

[%%expect.warn {|
File "_", line 1, characters 4-5:
Warning 26 [unused-var]: unused variable x.
File "_", line 1, characters 4-5:
Warning 26 [unused-var]: unused variable f.
|}]
[%%expect.error {|
File "_", line 1, characters 10-11:
Error: Unbound value f
Hint: If this is a recursive definition,
you should add the rec keyword on line 1
|}]
[%%expect.type {|
|}];;

let f x = if x < 0 then x else h (x-1)
and g x = if x < 0 then x else f (x-1)
and h x = if x < 0 then x else g (x-1)

[%%expect.error {|
File "_", line 1, characters 31-32:
Error: Unbound value h
Hint: If this is a recursive definition,
you should add the rec keyword on line 0
|}]
[%%expect.type {|
|}];;

let value1 = 3 in
let value2 = value2 (* typo: should be value1 *) + 1 in
()

[%%expect.warn {|
File "_", line 1, characters 4-10:
Warning 26 [unused-var]: unused variable value1.
File "_", line 1, characters 4-10:
Warning 26 [unused-var]: unused variable value2.
|}]
[%%expect.error {|
File "_", line 1, characters 13-19:
Error: Unbound value value2
Hint:   Did you mean value1?
|}]
[%%expect.type {|
|}];;

let foobar1 () = () in
let foobar2 () = foobar2 () (* typo? or missing "rec"? *) in
()

[%%expect.warn {|
File "_", line 1, characters 4-11:
Warning 26 [unused-var]: unused variable foobar1.
File "_", line 1, characters 4-11:
Warning 26 [unused-var]: unused variable foobar2.
|}]
[%%expect.error {|
File "_", line 1, characters 17-24:
Error: Unbound value foobar2
Hint:   Did you mean foobar1?
Hint: If this is a recursive definition,
you should add the rec keyword on line 1
|}]
[%%expect.type {|
|}];;
