(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-objects/errors.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

class type virtual ['a] c = object constraint 'a = [<`A of int & float] end
[%%expect.error {|
File "_", line 1, characters 0-75:
Error: The type of this class,
       class virtual ['_a] c :
         object constraint '_a = [< `A of int & float ] as '_weak1 end,
       contains non-collapsible conjunctive types in constraints.
       Type int is not compatible with type float
|}]


class empty = object end
[%%expect.type {|
class empty : object  end
|}]
class also_empty = object inherit! empty end
[%%expect.error {|
File "_", line 1, characters 26-40:
Error: This inheritance does not override any methods or instance variables
       but is explicitly marked as overriding with !.
|}]



