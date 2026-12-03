(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-objects/pr13495.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

class type gui =
  object
    method sub: 'b. 'b -> 'b
  end
[%%expect.type {|
class type gui = object method sub : 'b -> 'b end
|}]

class virtual local_sub =
  object
    method virtual sub: 'b. 'b -> 'b option
  end
[%%expect.type {|
class virtual local_sub : object method virtual sub : 'b -> 'b option end
|}]


class virtual ['a] compound_gui =
  object (_: #gui)
    constraint 'a = #local_sub
  end
[%%expect.type {|
class virtual ['a] compound_gui :
  object constraint 'a = #local_sub method virtual sub : 'b -> 'b end
|}]

