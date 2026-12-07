(* TEST
 flags = " -w +A -strict-sequence ";
 oxpect;
*)

module A = struct type foo end;;
[%%expect.type {|
module A : sig type foo end
|}]

module rec B : sig
  open A
  type bar = Bar of foo
end = B;;
[%%expect.type {|
module rec B : sig type bar = Bar of A.foo end
|}]

module rec C : sig
  open A
end = C;;
[%%expect.warn {|
File "_", line 1, characters 2-8:
Warning 33 [unused-open]: unused open A.
|}]
[%%expect.type {|
module rec C : sig end
|}]

module rec D : sig
  module M : module type of struct
    module X : sig end = struct
      open A
      let None = None
    end
  end
end = D;;
[%%expect.warn {|
File "_", line 4, characters 10-14:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: Some _
File "_", line 3, characters 6-12:
Warning 33 [unused-open]: unused open A.
|}]
[%%expect.type {|
module rec D : sig module M : sig module X : sig end @@ stateless end end
|}]
