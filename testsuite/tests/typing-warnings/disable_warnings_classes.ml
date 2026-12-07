(* TEST
 flags = " -w +A ";
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

class c = object

  val a =
    let b = 5 in ()
  [@@warning "-26"]

  val x =
    let y = 5 in ()

end;;
[%%expect.warn {|
Lines 3-12, characters 0-3:
 3 | class c = object
 4 |
 5 |   val a =
 6 |     let b = 5 in ()
 7 |   [@@warning "-26"]
 8 |
 9 |   val x =
10 |     let y = 5 in ()
11 |
12 | end..
Warning 34 [unused-type-declaration]: unused type "c".

Line 10, characters 8-9:
10 |     let y = 5 in ()
             ^
Warning 26 [unused-var]: unused variable "y".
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
Lines 1-10, characters 0-3:
 1 | class c = object
 2 |
 3 |   method a =
 4 |     let b = 5 in ()
 5 |   [@@warning "-26"]
 6 |
 7 |   method x =
 8 |     let y = 5 in ()
 9 |
10 | end..
Warning 34 [unused-type-declaration]: unused type "c".

Line 8, characters 8-9:
8 |     let y = 5 in ()
            ^
Warning 26 [unused-var]: unused variable "y".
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
Lines 1-10, characters 0-3:
 1 | class c = object
 2 |
 3 |   initializer
 4 |     let b = 5 in ()
 5 |   [@@warning "-26"]
 6 |
 7 |   initializer
 8 |     let y = 5 in ()
 9 |
10 | end..
Warning 34 [unused-type-declaration]: unused type "c".

Line 8, characters 8-9:
8 |     let y = 5 in ()
            ^
Warning 26 [unused-var]: unused variable "y".
|}]
[%%expect.type {|
class c : object  end
|}];;

class c = (object

  val a =
    let b = 5 in ()

end [@warning "-26"])
[%%expect.warn {|
Lines 1-6, characters 0-21:
1 | class c = (object
2 |
3 |   val a =
4 |     let b = 5 in ()
5 |
6 | end [@warning "-26"])
Warning 34 [unused-type-declaration]: unused type "c".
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
Lines 1-11, characters 0-3:
 1 | class c = object
 2 |
 3 |   val a =
 4 |     let b = 5 in ()
 5 |
...
 8 |   val x =
 9 |     let y = 5 in ()
10 |
11 | end..
Warning 34 [unused-type-declaration]: unused type "c".

Line 4, characters 8-9:
4 |     let b = 5 in ()
            ^
Warning 26 [unused-var]: unused variable "b".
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
Line 9, characters 10-13:
9 |   val x : dep
              ^^^
Alert deprecated: dep
deprecated

Lines 4-11, characters 0-3:
 4 | class type c = object
 5 |
 6 |   val a : dep
 7 |   [@@warning "-3"]
 8 |
 9 |   val x : dep
10 |
11 | end..
Warning 34 [unused-type-declaration]: unused type "c".
|}]
[%%expect.type {|
type dep
class type c = object val a : dep val x : dep end
|}];;

class type c = object

  method a : dep
  [@@warning "-3"]

  method x : dep

end;;
[%%expect.warn {|
Line 6, characters 13-16:
6 |   method x : dep
                 ^^^
Alert deprecated: dep
deprecated

Lines 1-8, characters 0-3:
1 | class type c = object
2 |
3 |   method a : dep
4 |   [@@warning "-3"]
5 |
6 |   method x : dep
7 |
8 | end..
Warning 34 [unused-type-declaration]: unused type "c".
|}]
[%%expect.type {|
class type c = object method a : dep method x : dep end
|}];;

class type c = object [@warning "-3"]

  val a : dep

end
[%%expect.warn {|
Lines 1-5, characters 0-3:
1 | class type c = object [@warning "-3"]
2 |
3 |   val a : dep
4 |
5 | end
Warning 34 [unused-type-declaration]: unused type "c".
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
Line 3, characters 10-13:
3 |   val a : dep
              ^^^
Alert deprecated: dep
deprecated
|}]
[%%expect.type {|
class type c = object val a : dep val x : dep end
|}];;
