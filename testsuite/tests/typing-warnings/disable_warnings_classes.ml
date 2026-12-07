(* TEST
 flags = " -w +A ";
 oxpect;
*)

class c = object

  val a =
    let b = 5 in ()
  [@@warning "-26"]

  val x =
    let y = 5 in ()

end;;
[%%expect.warn {|
File "_", lines 1-9, characters 0-3:
Warning 34 [unused-type-declaration]: unused type c.
File "_", line 7, characters 8-9:
Warning 26 [unused-var]: unused variable y.
|}]
[%%expect.type {|
class c : object val a : unit val x : unit end
|}];;

class c = object

  method a =
    let b = 5 in ()
  [@@warning "-26"]

  method x =
    let y = 5 in ()

end;;
[%%expect.warn {|
File "_", lines 1-9, characters 0-3:
Warning 34 [unused-type-declaration]: unused type c.
File "_", line 7, characters 8-9:
Warning 26 [unused-var]: unused variable y.
|}]
[%%expect.type {|
class c : object method a : unit method x : unit end
|}];;

class c = object

  initializer
    let b = 5 in ()
  [@@warning "-26"]

  initializer
    let y = 5 in ()

end;;
[%%expect.warn {|
File "_", lines 1-9, characters 0-3:
Warning 34 [unused-type-declaration]: unused type c.
File "_", line 7, characters 8-9:
Warning 26 [unused-var]: unused variable y.
|}]
[%%expect.type {|
class c : object  end
|}];;

class c = (object

  val a =
    let b = 5 in ()

end [@warning "-26"])
[%%expect.warn {|
File "_", lines 1-5, characters 0-21:
Warning 34 [unused-type-declaration]: unused type c.
|}]
[%%expect.type {|
class c : object val a : unit end
|}];;

class c = object

  val a =
    let b = 5 in ()

  [@@@warning "-26"]

  val x =
    let y = 5 in ()

end;;
[%%expect.warn {|
File "_", lines 1-10, characters 0-3:
Warning 34 [unused-type-declaration]: unused type c.
File "_", line 3, characters 8-9:
Warning 26 [unused-var]: unused variable b.
|}]
[%%expect.type {|
class c : object val a : unit val x : unit end
|}];;

type dep
[@@deprecated "deprecated"]

class type c = object

  val a : dep
  [@@warning "-3"]

  val x : dep

end;;
[%%expect.warn {|
File "_", line 5, characters 10-13:
Alert deprecated: dep
deprecated
File "_", lines 1-7, characters 0-3:
Warning 34 [unused-type-declaration]: unused type c.
|}]
[%%expect.type {|
class type c = object val a : dep val x : dep end
|}];;

class type c = object

  method a : dep
  [@@warning "-3"]

  method x : dep

end;;
[%%expect.warn {|
File "_", line 5, characters 13-16:
Alert deprecated: dep
deprecated
File "_", lines 1-7, characters 0-3:
Warning 34 [unused-type-declaration]: unused type c.
|}]
[%%expect.type {|
class type c = object method a : dep method x : dep end
|}];;

class type c = object [@warning "-3"]

  val a : dep

end
[%%expect.warn {|
File "_", lines 1-4, characters 0-3:
Warning 34 [unused-type-declaration]: unused type c.
|}]
[%%expect.type {|
class type c = object val a : dep end
|}];;

class type c = object

  val a : dep

  [@@@warning "-3"]

  val x : dep

end;;
[%%expect.warn {|
File "_", line 2, characters 10-13:
Alert deprecated: dep
deprecated
|}]
[%%expect.type {|
class type c = object val a : dep val x : dep end
|}];;
