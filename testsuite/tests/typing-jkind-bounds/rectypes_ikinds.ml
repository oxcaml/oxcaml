(* TEST
   flags = "-rectypes";
   oxpect;
*)
[@@@oxpect.stop_after "typing"]

type 'a t constraint 'a = 'a * 'a
[%%expect.type {|

type 'a t constraint 'a = 'a * 'a
|}]

type 'a u = int constraint 'a = 'a * 'a
[%%expect.type {|
type 'a u = int constraint 'a = 'a * 'a
|}]

type bad : value
type other : value
type v : value mod contended = { x : (bad * other ref * 'a as 'a) }
[%%expect.error {|
Line 3, characters 0-67:
3 | type v : value mod contended = { x : (bad * other ref * 'a as 'a) }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This type definition does not satisfy its kind annotation
         value mod contended,
       because
       - bad is not mod contended
       - ref is not mod contended
|}]
[%%expect.type {|
type bad
type other
|}]
