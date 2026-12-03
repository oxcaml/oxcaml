(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-modules/nongen_through_abbreviations.ml, an expect test. *)

(* The type of a module must not have weak type variables, unless they
   disappear when abbreviations are expanded. *)

type 'a phantom = int
let r = ref []
[%%expect.error {|
File "_", line 1, characters 4-5:
Error: The type of this expression, '_a list ref,
       contains the non-generalizable type variable(s): '_a.
       (see manual section 6.1.2)
|}]


module type S = module type of struct
  let x = (fun (_ : 'a list ref) (n : 'a phantom) -> n) r 0
end


module type S = module type of struct
  let x = (fun (_ : 'a list ref) (n : 'a list) -> n) r []
end
[%%expect.error {|
File "_", lines 1-2, characters 31-3:
Error: The type of this module, sig val x : '_a list end,
       contains non-generalizable type variable(s).
       (see manual section 6.1.2)
File "_", line 1, characters 6-7:
  The type of this value, '_a list,
  contains the non-generalizable type variable(s) '_a.
|}]

