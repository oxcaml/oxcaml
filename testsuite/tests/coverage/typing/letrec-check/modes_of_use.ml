(* TEST
 flags = "-extension-universe alpha -keywords 5.3";
 flags += " -w -53";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/letrec-check/modes_of_use.ml, an expect test. *)

(* How various expressions use their subexpressions, as seen by the check of
   recursive definitions: a variable being defined can't be dereferenced
   (inspected) before the definition is complete, but it can be stored in a
   block (guarded) or used under a function (delayed). A dereference of an
   expression dereferences everything it uses, even under a function. *)

(* Arrays of unboxed floats unbox their elements. Arrays of immediates store
   them. *)
let rec x = [| (let _ = fun () -> x in #1.0) |]
[%%expect.error {|
File "_", line 1, characters 12-47:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]


let rec x = [| (let _ = fun () -> x in 1) |]
[%%expect.type {|
val x : int array
|}]


(* Reading a mutable variable dereferences its contents, and assigning it
   dereferences the new contents. A variable bound by a [let] is merely
   guarded. *)
let rec x = let m = (fun () -> List.length x) in [m]
[%%expect.type {|
val x : (unit -> int) list
|}]


let rec x = let mutable m = (fun () -> List.length x) in m <- m; [m]
[%%expect.error {|
File "_", line 1, characters 12-68:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]


let rec x = let mutable m = (fun () -> 0) in m <- (fun () -> List.length x); [1]
[%%expect.warn {|
File "_", line 1, characters 24-25:
Warning 26 [unused-var]: variable m was mutated but never used.
|}]
[%%expect.error {|
File "_", line 1, characters 12-80:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]


(* [%atomic.loc r.f] stores [r]. *)
type r = { mutable f : int list [@atomic] }
[%%expect.type {|
type r = { mutable f : int list [@atomic]; }
|}]
let rec x = let _ = [%atomic.loc x.f] in { f = [1] }
[%%expect.type {|
val x : r @@ stateless
|}]


(* Reading an unboxed field dereferences the record. *)
type u = #{ u1 : int list; u2 : int }
[%%expect.type {|
type u = #{ u1 : int list; u2 : int; }
|}]
type b = { b : u }
[%%expect.type {|
type b = { b : u; }
|}]
let rec x = let _ = x.b.#u1 in { b = #{ u1 = [1]; u2 = 2 } }
[%%expect.error {|
File "_", line 1, characters 12-60:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]


(* The fields of an unboxed record are returned as they are. *)
type two = #{ p : int; q : int }
[%%expect.type {|
type two = #{ p : int; q : int; }
|}]
let rec x =
  let y = #{ p = 1; q = 2 } in
  let _z = #{ y with p = (let _ = fun () -> x in 3) } in
  [1]
[%%expect.type {|
val x : int list @@ stateless
|}]


(* A block index into a field uses nothing; one into an array dereferences
   the index. *)
type v = { v1 : int; v2 : int }
[%%expect.type {|
type v = { v1 : int; v2 : int; }
|}]
let rec x = let _ = (.v1) in [1]
[%%expect.type {|
val x : int list @@ stateless
|}]


let f (i : (_, _) idx_imm) =
  let rec x = let _ = (.idx_imm(let _ = fun () -> x in i)) in [1] in x
[%%expect.error {|
File "_", line 1, characters 14-65:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]


(* Comprehensions have no statically known size, so they can't use the
   variables being defined at all. *)
let rec x = [ (fun () -> List.length x) for i = 1 to 3 ]
[%%expect.warn {|
File "_", line 1, characters 12-56:
Warning 26 [unused-var]: unused variable i.
|}]
[%%expect.error {|
File "_", line 1, characters 12-56:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]


let rec x = [| (fun () -> Array.length x) for i = 1 to 3 |]
[%%expect.warn {|
File "_", line 1, characters 12-59:
Warning 26 [unused-var]: unused variable i.
|}]
[%%expect.error {|
File "_", line 1, characters 12-59:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]


let rec x = [ y for y = 1 to List.length x ]
[%%expect.error {|
File "_", line 1, characters 12-44:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]


let rec x = [ y for y in x ]
[%%expect.error {|
File "_", line 1, characters 12-28:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]


let rec x = [ y for y in [1] when List.length x > 0 ]
[%%expect.error {|
File "_", line 1, characters 12-53:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]


(* Neither do [try] and effect handlers. *)
let rec x = try [fun () -> List.length x] with Not_found -> []
[%%expect.error {|
File "_", line 1, characters 12-62:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]


type _ Effect.t += E : int Effect.t
[%%expect.type {|
type _ Stdlib.Effect.t += E : int Effect.t
|}]
let rec x =
  match [1] with
  | v -> v
  | effect E, k -> Effect.Deep.continue k (List.hd x : int)
[%%expect.error {|
File "_", lines 1-3, characters 2-59:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]


let rec x =
  try [1] with effect E, k -> Effect.Deep.continue k (List.hd x : int)
[%%expect.error {|
File "_", line 1, characters 2-70:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]


(* A local exception does not affect the uses of the body. *)
let rec x = let exception E in [fun () -> List.length x]
[%%expect.type {|
val x : (unit -> int) list @@ portable
|}]


(* The default value of an optional argument is only evaluated when the
   function is applied. *)
let rec x = let _ = fun ?(d = List.hd x) () -> d in [1]
[%%expect.type {|
val x : int list @@ stateless
|}]


(* A binding operator is applied immediately to the bound expression. *)
let ( let* ) x f = f x
[%%expect.type {|
val ( let* ) : 'a -> ('a -> 'b) -> 'b
|}]
let rec x = let* y = List.hd x in [y]
[%%expect.error {|
File "_", line 1, characters 12-37:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]


(* An unreachable case uses nothing. *)
type _ t = I : int t
[%%expect.type {|
type _ t = I : int t
|}]
let f (v : bool t) = let rec x = match v with _ -> . in x
[%%expect.type {|
val f : bool t -> 'a
|}]


(* An extension constructor is not a recursive variable. *)
exception Ex
[%%expect.type {|
exception Ex
|}]
let rec x = [ [%extension_constructor Ex] ]
[%%expect.type {|
val x : extension_constructor list @@ stateless
|}]


(* The bindings of a local [open] are checked like a [let]. *)
let rec x = let open struct let f () = List.hd x end in [1]
[%%expect.type {|
val x : int list @@ stateless
|}]


let rec x = let open struct let y = List.hd x end in [1]
[%%expect.error {|
File "_", line 1, characters 12-56:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]


(* [exclave_] does not change how its body is used. *)
let rec x = let _ = fun () -> exclave_ [List.length x] in [1]
[%%expect.type {|
val x : int list @@ stateless
|}]


(* An instance variable is not a recursive variable. *)
let o = object val v = [1] method m = let rec y = [fun () -> v] in y end
[%%expect.type {|
val o : < m : (unit -> int list) list >
|}]


(* An object copy has no statically known size. *)
let o = object val v = 1 method m = let rec y = {< v = (let _ = fun () -> y in 2) >} in y end
[%%expect.error {|
File "_", line 1, characters 48-84:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]


(* A layout-polymorphic local function can be used under a function, but its
   size is not tracked. *)
let rec x = let poly_ id y = y in (id, fun () -> fst x)
[%%expect.type {|
val x : ('a -> 'a) * (unit -> 'a -> 'a) @@ portable
|}]


let rec x = let poly_ id y = y in let _ = fun () -> x in id
[%%expect.error {|
File "_", line 1, characters 12-59:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]


let rec x = let poly_ f = function y -> y in [fun () -> List.length x]
[%%expect.warn {|
File "_", line 1, characters 22-23:
Warning 26 [unused-var]: unused variable f.
|}]
[%%expect.type {|
val x : (unit -> int) list
|}]


(* A splice in a quote dereferences its contents. *)
#syntax quotations on
let rec x = let _ = <[ $(let _ = fun () -> x in <[ 1 ]>) ]> in [1]
[%%expect.error {|
File "_", line 1, characters 12-66:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]

