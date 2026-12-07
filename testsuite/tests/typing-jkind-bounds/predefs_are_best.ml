(* TEST
   flags = "-no-ikinds";
   oxpect;
*)
[@@@oxpect.stop_after "typing"]

type t : immediate with string
[%%expect.type {|

type t : immutable_data non_pointer
|}]

module M : sig
  type t : immutable_data
end = struct
  type t = string
end
[%%expect.type {|
module M : sig type t : immutable_data end
|}]

type q : value
type t : immediate with q
[%%expect.type {|
type q
type t : immediate with q
|}]

type t : immediate with int
[%%expect.type {|
type t : immediate
|}]

module M : sig
  type t : immutable_data with string
end = struct
  type t = int list
end
[%%expect.type {|
module M : sig type t : immutable_data end
|}]
