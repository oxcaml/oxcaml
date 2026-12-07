(* TEST
 flags = " -w +A -strict-sequence ";
 oxpect;
*)


module A: sig val f: fpclass -> fpclass end =
  struct
    let f _ = FP_normal
  end;;
[%%expect.type {|
module A : sig val f : fpclass -> fpclass end
|}]

type fpclass = A ;;
[%%expect.type {|
type fpclass = A
|}]

module B: sig val f: fpclass -> fpclass end =
  struct
    let f A = FP_normal
  end
    ;;
[%%expect.error {|
File "_", lines 1-3, characters 2-5:
Error: Signature mismatch:
       Modules do not match:
         sig val f : fpclass -> Stdlib.fpclass end
       is not included in
         sig val f : fpclass -> fpclass end
       Values do not match:
         val f : fpclass -> Stdlib.fpclass
       is not included in
         val f : fpclass -> fpclass
       The type fpclass -> Stdlib.fpclass is not compatible with the type
         fpclass -> fpclass
       Type Stdlib.fpclass is not compatible with type fpclass
       File "<phrase_2>", line 1, characters 14-39: Expected declaration
       File "<phrase_2>", line 2, characters 8-9: Actual declaration
|}]
[%%expect.warn {|
File "_", line 1, characters 14-39:
Warning 32 [unused-value-declaration]: unused value f.
|}]
[%%expect.type {|
|}]
