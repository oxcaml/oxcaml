(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

module X = struct
  let t = ref None
end
[%%expect.error {|
Lines 1-3, characters 0-3:
1 | module X = struct
2 |   let t = ref None
3 | end
Error: The type of this module, sig val t : '_weak1 option ref end,
       contains non-generalizable type variable(s).
       (see manual section 6.1.2)
Line 2, characters 6-7:
2 |   let t = ref None
          ^
  The type of this value, "'_weak1 option ref",
  contains the non-generalizable type variable(s) "'_weak1".
|}]

module type X' = module type of X
[%%expect.error {|
Line 1, characters 32-33:
1 | module type X' = module type of X
                                    ^
Error: The type of this module, sig val t : '_weak1 option ref end,
       contains non-generalizable type variable(s).
       (see manual section 6.1.2)
Line 2, characters 6-7:
2 |   let t = ref None
          ^
  The type of this value, "'_weak1 option ref",
  contains the non-generalizable type variable(s) "'_weak1".
|}]
[%%expect.type {|
|}]
