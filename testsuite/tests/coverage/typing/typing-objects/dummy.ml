(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-objects/dummy.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

class virtual child1 parent =
  object
    method private parent = parent
  end

and virtual child2 =
  object(_ : 'self)
    constraint 'parent = < previous: 'self option; .. >
    method private virtual parent: 'parent
  end
[%%expect.type {|
class virtual child1 : 'a -> object method private parent : 'a end
and virtual child2 :
  object ('a)
    method private virtual parent : < previous : 'a option; .. >
  end
|}]

class virtual child1' parent =
  object
    method private parent = parent
  end

and virtual child2' =
  object(_ : 'self)
    constraint 'parent = < previous: 'self option; .. >
    method private virtual parent: 'parent
  end

and foo = object(self)
  method previous = None
  method child =
    object
      inherit child1' self
      inherit child2'
    end
end
[%%expect.error {|
File "_", line 15, characters 22-26:
Error: The value self has type < child : 'a; previous : 'b option; .. >
       but an expression was expected of type 'c
       Self type cannot escape its class
|}]

type gadt = Not_really_though : gadt
[%%expect.type {|
type gadt = Not_really_though : gadt
|}]

class just_to_see3 = object(self)
  method previous = None
  method child Not_really_though =
    object
      inherit child1 self
      inherit child2
    end
end
[%%expect.type {|
class just_to_see3 :
  object method child : gadt -> child1 method previous : child1 option end
|}]

class type ['a] ct = object ('a) end
[%%expect.type {|
class type ['a] ct = object ('a) constraint 'a = < .. > end
|}]
class type closes_via_application = [ <m : int> ] ct
[%%expect.error {|
File "_", line 1, characters 38-47:
Error: The type parameter < m : int >
       does not meet its constraint: it should be < .. >
       Self type cannot be unified with a closed object type
|}]
;;
