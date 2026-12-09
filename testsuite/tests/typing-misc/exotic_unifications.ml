(* TEST
 oxpect;
*)

class virtual t = object method virtual x: float end

class x = object(self: <x:int; ..>)
        inherit t
end
[%%expect.error {|
File "_", line 1, characters 8-17:
Error: The method x has type int but is expected to have type float
       Type int is not compatible with type float
|}]
[%%expect.type {|
|}]

let x =
  let module M = struct module type t = sig end end in
  (module struct end: M.t)
[%%expect.error {|
File "_", line 2, characters 2-26:
Error: This expression has type (module M.t)
       but an expression was expected of type 'a
       The module type M.t would escape its scope
|}]
[%%expect.type {|
|}]
