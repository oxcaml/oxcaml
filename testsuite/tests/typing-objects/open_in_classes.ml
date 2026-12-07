(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

module M = struct
  type t = int
  let x = 42
end
;;
[%%expect.type {|

module M : sig type t = int val x : int end
|}]
class c =
  let open M in
  object
    method f : t = x
  end
;;
[%%expect.type {|
class c : object method f : M.t end
|}]
class type ct =
  let open M in
  object
    method f : t
  end
;;
[%%expect.type {|
class type ct = object method f : M.t end
|}]
