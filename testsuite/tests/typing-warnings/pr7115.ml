(* TEST
 flags = " -w +A -strict-sequence ";
 oxpect;
*)

type t = A : t;;
[%%expect.type {|
type t = A : t
|}]

module X1 : sig end = struct
  let _f ~x (* x unused argument *) = function
    | A -> let x = () in x
end;;
[%%expect.warn {|
File "_", line 1, characters 10-11:
Warning 27 [unused-var-strict]: unused variable x.
|}]
[%%expect.type {|
module X1 : sig end
|}]

module X2 : sig end = struct
  let x = 42 (* unused value *)
  let _f = function
    | A -> let x = () in x
end;;
[%%expect.warn {|
File "_", line 1, characters 6-7:
Warning 32 [unused-value-declaration]: unused value x.
|}]
[%%expect.type {|
module X2 : sig end
|}]

module X3 : sig end = struct
  module O = struct let x = 42 (* unused *) end
  open O (* unused open *)

  let _f = function
    | A -> let x = () in x
end;;
[%%expect.warn {|
File "_", line 1, characters 24-25:
Warning 32 [unused-value-declaration]: unused value x.
File "_", line 2, characters 2-8:
Warning 33 [unused-open]: unused open O.
|}]
[%%expect.type {|
module X3 : sig end
|}]
