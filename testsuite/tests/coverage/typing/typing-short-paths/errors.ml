(* TEST
 flags = " -short-paths ";
 oxpect;
*)

(* From testsuite/tests/typing-short-paths/errors.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

module M = struct
  class c = object method foo = 3 end
end
[%%expect.type {|
module M : sig class c : object method foo : int end end
|}]

type c = M.c
[%%expect.type {|
type c = M.c
|}]

let () = (new M.c)#bar
[%%expect.error {|
File "_", line 1, characters 9-18:
Error: This expression has type c
       It has no method bar
|}]



