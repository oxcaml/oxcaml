(* TEST
 oxpect;
*)

module X = struct
  let t = ref None
end
[%%expect.error {|
File "_", lines 1-2, characters 0-3:
Error: The type of this module, sig val t : '_weak1 option ref end,
       contains non-generalizable type variable(s).
       (see manual section 6.1.2)
File "_", line 1, characters 6-7:
  The type of this value, '_weak1 option ref,
  contains the non-generalizable type variable(s) '_weak1.
|}]

module type X' = module type of X
[%%expect.error {|
File "_", line 1, characters 32-33:
Error: The type of this module, sig val t : '_weak1 option ref end,
       contains non-generalizable type variable(s).
       (see manual section 6.1.2)
File "_", line 1, characters 6-7:
  The type of this value, '_weak1 option ref,
  contains the non-generalizable type variable(s) '_weak1.
|}]
[%%expect.type {|
|}]
