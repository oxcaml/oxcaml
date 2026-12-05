(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-objects/class_signature_errors.ml, an expect test. *)

(* Errors in the signatures of classes: instance variables and methods whose
   declarations conflict, and virtual components of concrete classes. *)

class c = object val virtual x : int end
[%%expect.error {|
File "_", line 1, characters 10-40:
Error: This non-virtual class has virtual variables.
       The following variables are virtual : x
|}]


class virtual c = object val virtual x : int method m = 1 end
[%%expect.type {|
class virtual c : object val virtual x : int method m : int end
|}]
class d = object inherit c val x = 1 end
[%%expect.type {|
class d : object val x : int method m : int end
|}]
class virtual d' = object inherit c end
[%%expect.type {|
class virtual d' : object val virtual x : int method m : int end
|}]


(* Instance variables keep their type and mutability when overridden. *)

class c = object val x = 1 end
[%%expect.type {|
class c : object val x : int end
|}]
class d = object inherit c val mutable x = 2 end
[%%expect.error {|
File "_", line 1, characters 27-44:
Error: The instance variable is immutable; it cannot be redefined as mutable
|}]
[%%expect.warn {|
File "_", line 1, characters 39-40:
Warning 13 [instance-variable-override]: the instance variable x is overridden.
|}]


class c = object val mutable x = 1 end
[%%expect.type {|
class c : object val mutable x : int end
|}]
class d = object inherit c val mutable x = 2 end
[%%expect.warn {|
File "_", line 1, characters 39-40:
Warning 13 [instance-variable-override]: the instance variable x is overridden.
|}]
[%%expect.type {|
class d : object val mutable x : int end
|}]


class c = object val x = 1 end
[%%expect.type {|
class c : object val x : int end
|}]
class d = object inherit c val x = "s" end
[%%expect.error {|
File "_", line 1, characters 27-38:
Error: The instance variable x has type string but is expected to have type
         int
|}]
[%%expect.warn {|
File "_", line 1, characters 31-32:
Warning 13 [instance-variable-override]: the instance variable x is overridden.
|}]


class virtual c = object val virtual x : int end
[%%expect.type {|
class virtual c : object val virtual x : int end
|}]
class d = object inherit c val x = "s" end
[%%expect.error {|
File "_", line 1, characters 27-38:
Error: The instance variable x has type string but is expected to have type
         int
|}]


class virtual c = object val mutable virtual x : int end
[%%expect.type {|
class virtual c : object val mutable virtual x : int end
|}]
class d = object inherit c val x = 1 end
[%%expect.error {|
File "_", line 1, characters 27-36:
Error: The instance variable is mutable; it cannot be redefined as immutable
|}]


class c = object val mutable x = 1 end
[%%expect.type {|
class c : object val mutable x : int end
|}]
class d = object val x = 1 inherit c end
[%%expect.error {|
File "_", line 1, characters 27-36:
Error: The instance variable is immutable; it cannot be redefined as mutable
|}]


class c = object val x = 1 end
[%%expect.type {|
class c : object val x : int end
|}]
class d = object val x = "s" inherit! c end
[%%expect.error {|
File "_", line 1, characters 29-39:
Error: The instance variable x has type int but is expected to have type
         string
|}]


(* Methods keep their type. *)

class c = object method m = 1 end
[%%expect.type {|
class c : object method m : int end
|}]
class d = object (self : < m : string; .. >) inherit c end
[%%expect.error {|
File "_", line 1, characters 45-54:
Error: The method m has type string but is expected to have type int
       Type string is not compatible with type int
|}]


class virtual c = object method virtual m : int end
[%%expect.type {|
class virtual c : object method virtual m : int end
|}]
class d = object (_ : < m : string; .. >) inherit c end
[%%expect.error {|
File "_", line 1, characters 42-51:
Error: The method m has type string but is expected to have type int
       Type string is not compatible with type int
|}]


class virtual c = object method virtual m : int method m = "s" end
[%%expect.error {|
File "_", line 1, characters 59-62:
Error: This constant has type string but an expression was expected of type
         int
|}]


class c = object method m = 1 end
[%%expect.type {|
class c : object method m : int end
|}]
class d = object method m = "s" inherit! c end
[%%expect.error {|
File "_", line 1, characters 28-31:
Error: This constant has type string but an expression was expected of type
         int
|}]


class c = object (_ : 'a) method m : 'a list = [] end
[%%expect.type {|
class c : object ('a) method m : 'a list end
|}]
class d = object (_ : < m : int; .. >) inherit c end
[%%expect.error {|
File "_", line 1, characters 39-48:
Error: The method m has type int but is expected to have type #c list
       Type int is not compatible with type #c list
|}]


(* Methods that are only used through [self] are declared implicitly. *)

class virtual c = object (self) method p : int = self#q end
[%%expect.warn {|
File "_", line 1, characters 49-55:
Warning 17 [undeclared-virtual-method]: the virtual method q is not declared.
|}]
[%%expect.type {|
class virtual c : object method p : int method private virtual q : int end
|}]


class virtual c = object (self : < q : int; .. >) method p : int = self#q end
[%%expect.type {|
class virtual c : object method p : int method virtual q : int end
|}]


class c = object (self) method private p = 1 method q = self#p end
[%%expect.type {|
class c : object method private p : int method q : int end
|}]
class d = object inherit c method p = 2 end
[%%expect.type {|
class d : object method p : int method q : int end
|}]

