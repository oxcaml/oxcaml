(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/letrec-check/local_modules_and_classes.ml, an expect test. *)

(* How the items of a local module, and classes, use the variables being
   recursively defined. *)

(* An expression item is evaluated, but its result is not inspected. *)
let rec x = let module M = struct ;; [fun () -> List.hd x] end in [1]
[%%expect.type {|
val x : int list
|}]


let rec x = let module M = struct ;; ignore (List.hd x) end in [1]
[%%expect.error {|
File "_", line 1, characters 12-66:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]


(* Recursive modules are checked like a [let rec]. *)
let rec x =
  let module M = struct
    module rec A : sig val f : unit -> int end = struct let f () = List.hd x end
  end in
  [1]
[%%expect.type {|
val x : int list
|}]


let rec x =
  let module M = struct
    module rec A : sig val v : int end = struct let v = List.hd x end
  end in
  [1]
[%%expect.error {|
File "_", lines 1-4, characters 2-5:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]


(* Primitives, type extensions, exceptions, module and class types, and
   attributes use nothing. *)
type e = ..
[%%expect.type {|
type e = ..
|}]
type e += A
[%%expect.type {|
type e += A
|}]
let rec x =
  let module M = struct
    external id : 'a -> 'a = "%identity"
    type e += B = A | C
    exception D = Not_found
    exception E
    module type S = sig end
    class type c = object end
    [@@@attr]
    kind_ k = value
    module rec _ : sig end = struct end
  end in
  [fun () -> List.length x]
[%%expect.warn {|
File "_", line 9, characters 4-19:
Warning 191 [unused-kind-declaration]: unused kind k.
|}]
[%%expect.type {|
val x : (unit -> int) list
|}]


(* [open] and [include] of a module path. *)
let rec x = let module M = struct open List let f () = hd x end in [1]
[%%expect.type {|
val x : int list
|}]


let rec x = let module M = struct include List let f () = hd x end in [1]
[%%expect.type {|
val x : int list
|}]


let rec x = let module M = struct include List let y = hd x end in [1]
[%%expect.error {|
File "_", line 1, characters 12-70:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]


(* A module coerced to a signature is copied: its fields are dereferenced,
   so the functions it defines can't use the variables being defined. *)
let rec x = let module M = struct let f () = List.hd x end in [1]
[%%expect.type {|
val x : int list
|}]


let rec x =
  let module M : sig val f : unit -> int end = struct
    let f () = List.hd x let g = 1
  end in
  [1]
[%%expect.error {|
File "_", lines 1-4, characters 2-5:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]


(* Classes. Building a class from a structure, an identifier or under
   [fun], [let], [open] or a constraint is fine. *)
class c = object method m = 1 end
[%%expect.type {|
class c : object method m : int end
|}]
let rec x =
  let module M = struct
    class d0 = c
    class d1 () = let y = List.hd x + 1 in object method m = y end
    class d2 = let y = 1 in object method m = y end
    class d3 : object end = object end
    class d4 = let open List in object end
    class virtual d5 = object method virtual m : int end
  end in
  [1]
[%%expect.type {|
val x : int list
|}]


(* Applying a class evaluates its arguments. *)
class k (_ : int) = object end
[%%expect.type {|
class k : int -> object  end
|}]
let rec x = let module M = struct class d = k (List.hd x) end in [1]
[%%expect.error {|
File "_", line 1, characters 12-68:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]


(* Even when some of them are omitted. *)
class k2 ~a ~b = object method m : int = a + b end
[%%expect.type {|
class k2 : a:int -> b:int -> object method m : int end
|}]
let rec x = let module M = struct class d = k2 ~b:(List.hd x) end in [1]
[%%expect.error {|
File "_", line 1, characters 12-72:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]


(* Instance variables and methods are treated as evaluated. *)
let rec x =
  let module M = struct class d = object val v = List.hd x + 1 end end in [1]
[%%expect.error {|
File "_", line 1, characters 2-77:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]


let rec x =
  let module M = struct class d = object method m = List.hd x + 1 end end in
  [1]
[%%expect.error {|
File "_", lines 1-2, characters 2-5:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]


(* So are initializers; inheriting, type constraints and attributes are
   fine. *)
let rec x = let _ = object initializer ignore (List.hd x) end in [1]
[%%expect.error {|
File "_", line 1, characters 12-68:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]


let rec x =
  let _ = object inherit c constraint 'a = int [@@@attr] end in
  [fun () -> List.length x]
[%%expect.type {|
val x : (unit -> int) list
|}]

