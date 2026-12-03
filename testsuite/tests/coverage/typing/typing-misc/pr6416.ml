(* TEST
 flags = "-no-alias-deps -w +40";
 oxpect;
*)

(* From testsuite/tests/typing-misc/pr6416.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

module Q = struct
  class a = object method m = () end
  module M: sig class b: a end =
  struct
    class a = object method c = let module X = struct type t end in () end
    class b = a
  end
end
[%%expect.error {|
File "_", lines 3-6, characters 2-5:
Error: Signature mismatch:
       Modules do not match:
         sig class a : object method c : unit end class b : a end
       is not included in
         sig class b : a end
       Class declarations do not match:
         class b : a
       does not match
         class b : a/2
       The public method c cannot be hidden
       The first class type has no method m
File "<phrase_0>", line 4, characters 4-74:
  Definition of class type a/1
File "<phrase_0>", line 1, characters 2-36:
  Definition of class type a/2
|}]

module rec M: sig type t type a = M.t end  =
struct type t module M = struct type t end type a = M.t end
[%%expect.error {|
File "_", line 1, characters 0-59:
Error: Signature mismatch:
       Modules do not match:
         sig type t = M.t module M : sig type t = M.M.t end type a = M.t end
       is not included in
         sig type t type a = M.t end
       Type declarations do not match:
         type a = M/1.t
       is not included in
         type a = M/2.t
       The type M/1.t = M/2.M.t is not equal to the type M/2.t
       File "<phrase_1>", line 1, characters 14-42:
         Definition of module M/1
       File "_none_", line 1:
         Definition of module M/2
       File "<phrase_1>", line 1, characters 25-37: Expected declaration
       File "<phrase_1>", line 1, characters 43-55: Actual declaration
|}]
