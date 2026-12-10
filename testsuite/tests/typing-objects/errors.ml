(* TEST
 oxpect;
*)

class type virtual ['a] c = object constraint 'a = [<`A of int & float] end
[%%expect.error {|
File "_", line 1, characters 0-75:
Error: The type of this class,
       class virtual ['_a] c :
         object constraint '_a = [< `A of int & float ] as '_weak1 end,
       contains non-collapsible conjunctive types in constraints.
       Type int is not compatible with type float
|}]
[%%expect.type {|
|}]

class type ct = object
  method x : int
end

class c (y : 'a * float) : ct = object
  method x = y
end
[%%expect.error {|
File "_", lines 1-2, characters 32-3:
Error: The class type object method x : 'a * float end
       is not matched by the class type ct
       The class type object method x : 'a * float end
       is not matched by the class type object method x : int end
       The method x has type 'a * float but is expected to have type int
       Type 'a * float is not compatible with type int
|}]
[%%expect.type {|
|}]

let foo = 42#m;;
[%%expect.error {|
File "_", line 1, characters 10-12:
Error: This expression is not an object; it has type int
|}]
[%%expect.type {|
|}]

let foo = object (self) method foo = self#bar end;;
[%%expect.error {|
File "_", line 1, characters 37-41:
Error: This expression has no method bar
|}]
[%%expect.type {|
|}]

class empty = object end
class also_empty = object inherit! empty end
[%%expect.error {|
File "_", line 1, characters 26-40:
Error: This inheritance does not override any methods or instance variables
       but is explicitly marked as overriding with !.
|}]
[%%expect.type {|
|}]


class ['a] c = object val x : 'a list ref = ref [] end
class ['a] x = let r = ref [] in object val x : 'a list ref = r end
[%%expect.error {|
File "_", line 1, characters 0-67:
Error: The type of this class,
       class ['_a] x : object val x : '_a list ref end,
       contains the non-generalizable type variable(s): '_a.
       (see manual section 6.1.2)
|}]
[%%expect.type {|
|}]
