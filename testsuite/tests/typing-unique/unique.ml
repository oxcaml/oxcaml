(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

(* unique means the value is the only usage *)
let dup x = ((x, x) : @ unique)
[%%expect.error {|
Line 4, characters 17-18:
4 | let dup x = ((x, x) : @ unique)
                     ^
Error: This value is used here, but it is also being used as unique at:
Line 4, characters 14-15:
4 | let dup x = ((x, x) : @ unique)
                  ^

|}]

(* unique value can be used more than once *)
let dup (x @ unique) = (x, x)
[%%expect.type {|
val dup : 'a @ unique -> 'a * 'a
|}]

(* once value can be used only once*)
let dup (x @ once) = (x, x)
[%%expect.error {|
Line 1, characters 25-26:
1 | let dup (x @ once) = (x, x)
                             ^
Error: This value is used here,
       but it is defined as once and is also being used at:
Line 1, characters 22-23:
1 | let dup (x @ once) = (x, x)
                          ^

|}]

let dup (x @ unique) = ((x : @ unique), x, x)
[%%expect.error {|
Line 1, characters 40-41:
1 | let dup (x @ unique) = ((x : @ unique), x, x)
                                            ^
Error: This value is used here, but it is also being used as unique at:
Line 1, characters 24-38:
1 | let dup (x @ unique) = ((x : @ unique), x, x)
                            ^^^^^^^^^^^^^^

|}]

let dup (x @ unique) = (x, (x : @ unique), x)
[%%expect.error {|
Line 1, characters 27-41:
1 | let dup (x @ unique) = (x, (x : @ unique), x)
                               ^^^^^^^^^^^^^^
Error: This value is used here as unique, but it is also being used at:
Line 1, characters 24-25:
1 | let dup (x @ unique) = (x, (x : @ unique), x)
                            ^

|}]


let dup (x @ unique) = ((x : @ unique), x)
[%%expect.error {|
Line 1, characters 40-41:
1 | let dup (x @ unique) = ((x : @ unique), x)
                                            ^
Error: This value is used here, but it is also being used as unique at:
Line 1, characters 24-38:
1 | let dup (x @ unique) = ((x : @ unique), x)
                            ^^^^^^^^^^^^^^

|}]

(* below we define a tuple that can be used multiple times,
  but manually relax it to once *)
let dup x = ((x, x) : @ once)
[%%expect.type {|
val dup : 'a -> 'a * 'a @ once
|}]

(* closing over unique values gives once closure  *)
let f () =
  let (k @ unique) = [1;2;3] in
  let g () = (k : @ unique) @ [1;2;3] in
  g () @ g ()
[%%expect.error {|
Line 4, characters 9-10:
4 |   g () @ g ()
             ^
Error: This value is used here,
       but it is defined as once and is also being used at:
Line 4, characters 2-3:
4 |   g () @ g ()
      ^

|}]

(* but if the closure doesn't utilize the uniqueness,
  then it's not once *)
let f () =
  let (k @ unique) = [1;2;3] in
  let g () = k @ [1;2;3] in
  g () @ g ()
[%%expect.type {|
val f : unit -> int list
|}]

(* closing over once values gives once closure *)
(* note that in g we don't annotate k; because once is already the most relaxed mode *)
let f () =
  let (k @ once) = [(fun x -> x)] in
  let g () = k @ [(fun x -> x)] in
  g () @ g ()
[%%expect.error {|
Line 3, characters 13-14:
3 |   let g () = k @ [(fun x -> x)] in
                 ^
Error: This value is "once" but is expected to be "many".
|}]

(* variables inside loops will be made both aliased and many *)
(* the following is fine, because k inside loop is aliased *)
let f () =
  let (k @ unique) = "foo" in
  for i = 1 to 5 do
    ignore k
  done
[%%expect.type {|
val f : unit -> unit
|}]


(* The following is bad, because k is once and cannot be used more than once*)
let f () =
  let (k @ once) = fun x -> x in
  for i = 1 to 5 do
    k
  done
[%%expect.error {|
Line 4, characters 4-5:
4 |     k
        ^
Error: The value "k" is "once"
       but is expected to be "many"
         because it is used in a loop (at lines 3-5, characters 2-6).
|}]

(* The following is bad, because k is used uniquely *)
let f () =
  let (k @ unique) = "foo" in
  for i = 1 to 5 do
    (k : @ unique)
  done
[%%expect.error {|
Line 4, characters 5-6:
4 |     (k : @ unique)
         ^
Error: This value is "aliased"
         because it is used in a loop (at lines 3-5, characters 2-6).
       However, the highlighted expression is expected to be "unique".
|}]

let f =
  let (a @ unique) = "hello" in
  let g (a @ unique) = a in
  for i = 0 to 5 do
    let _ = g a in ()
  done;
  ()
[%%expect.error {|
Line 5, characters 14-15:
5 |     let _ = g a in ()
                  ^
Error: This value is "aliased"
         because it is used in a loop (at lines 4-6, characters 2-6).
       However, the highlighted expression is expected to be "unique".
|}]

let f =
  let g (a @ unique) = a in
  for i = 0 to 5 do
    let (a @ unique) = 3 in
    let _ = g a in ()
  done;
  ()
[%%expect.type {|
val f : unit
|}]

let x = "foo"
[%%expect.type {|
val x : string
|}]

(* Top-level must be many *)
let (foo @ once) = "foo"
[%%expect.error {|
Line 1, characters 5-24:
1 | let (foo @ once) = "foo"
         ^^^^^^^^^^^^^^^^^^^
Error: This value is "once" but is expected to be "many".
|}]

(* the following is fine - we relax many to once *)
let foo () = (x : @ once)
[%%expect.type {|
val foo : unit -> string @ once
|}];;

(* Top-level expressions (not bindings) can be once *)
("foo" : _ @ once);;
[%%expect.type {|
- : string
|}]

(* top-level must be aliased; the following unique is weakened to aliased *)
let (foo @ unique) = "foo"
[%%expect.type {|
val foo : string
|}]


(* the following is bad - trying to tighten aliased to unique *)
let foo () = (x : @ unique)
[%%expect.error {|
Line 1, characters 14-15:
1 | let foo () = (x : @ unique)
                  ^
Error: This value is "aliased" but is expected to be "unique".
|}];;

(* Top-level expressions (not bindings) can be unique *)
("foo" : _ @ unique);;
[%%expect.type {|
- : string
|}]

(* CR zqian: [global] should imply [aliased]/[many], once we introduce borrowing whose
scope is controlled by locality *)
type 'a glob = { glob: 'a @@ aliased many } [@@unboxed]
[%%expect.type {|
type 'a glob = { glob : 'a @@ many aliased; } [@@unboxed]
|}]
let dup (glob : 'a) : 'a glob * 'a glob = (({glob}, {glob}) : @ unique)
[%%expect.type {|
val dup : 'a -> 'a glob * 'a glob
|}]

(* For strict type/mode match we need module *)
module M : sig
  val drop : 'a @ unique -> unit @ unique
  end = struct
  let drop (x @ unique) = (() : @ unique)
end
[%%expect.type {|
module M : sig val drop : 'a @ unique -> unit @ unique end
|}]

(* In the following we won't use module *)
(* printed modes are imprecise *)
let unique_id : 'a @ unique -> 'a @ unique = fun x -> x
[%%expect.type {|
val unique_id : 'a @ unique -> 'a @ unique
|}]

let aliased_id : 'a -> 'a = fun x -> x
[%%expect.type {|
val aliased_id : 'a -> 'a
|}]

let tail_unique _x =
  let (y @ unique) = "foo" in unique_id y
[%%expect.type {|
val tail_unique : 'a -> string
|}]

let tail_unique : 'a list @ unique -> 'a list @ unique = function
  | [] -> []
  | _ :: xx -> xx
[%%expect.type {|
val tail_unique : 'a list @ unique -> 'a list @ unique
|}]

let higher_order (f : 'a @ unique -> 'b @ unique) (x : 'a @ unique) = (f x : @ unique)
[%%expect.type {|
val higher_order : ('a @ unique -> 'b @ unique) -> 'a @ unique -> 'b
|}]

let higher_order2 (f : 'a -> 'b @ unique) (x : 'a) = (f x : @ unique)
[%%expect.type {|
val higher_order2 : ('a -> 'b @ unique) -> 'a -> 'b
|}]

let higher_order3 (f : 'a -> 'b) (x : 'a @ unique) = (f x : @ unique)
[%%expect.error {|
Line 1, characters 54-57:
1 | let higher_order3 (f : 'a -> 'b) (x : 'a @ unique) = (f x : @ unique)
                                                          ^^^
Error: This value is "aliased" but is expected to be "unique".
|}]

let higher_order4 (f : 'a @ unique -> 'b) (x : 'a) = f (aliased_id x)
[%%expect.error {|
Line 1, characters 55-69:
1 | let higher_order4 (f : 'a @ unique -> 'b) (x : 'a) = f (aliased_id x)
                                                           ^^^^^^^^^^^^^^
Error: This value is "aliased" but is expected to be "unique".
|}]

let higher_order5 (x @ unique) = let f (x @ unique) = (x : @ unique) in higher_order f x
[%%expect.type {|
val higher_order5 : 'a @ unique -> 'a
|}]

let higher_order6 (x @ unique) = let f (x @ unique) = (x : @ unique) in higher_order2 f x
[%%expect.error {|
Line 1, characters 86-87:
1 | let higher_order6 (x @ unique) = let f (x @ unique) = (x : @ unique) in higher_order2 f x
                                                                                          ^
Error: The value "f" has type "'a @ unique -> 'a"
       but an expression was expected of type "'b -> 'c @ unique"
|}]

let inf1 (x : float @ unique) = (let y = x in y : @ unique)
[%%expect.type {|
val inf1 : float @ unique -> float
|}]

let inf2 (b : bool) (x : float @ unique) = (let y = if b then x else 1.0 in y : @ unique)
[%%expect.type {|
val inf2 : bool -> float @ unique -> float
|}]

let inf3 : bool -> float -> float @ unique -> float = fun b y x ->
  let _ = aliased_id y in let (z @ unique) = if b then x else y in z
[%%expect.error {|
Line 2, characters 62-63:
2 |   let _ = aliased_id y in let (z @ unique) = if b then x else y in z
                                                                  ^
Error: This value is "aliased" but is expected to be "unique".
|}]

let inf4 (b : bool) (y : float) (x : float @ unique) =
  let _ = aliased_id y in let (z @ unique) = if b then x else y in z
[%%expect.error {|
Line 2, characters 62-63:
2 |   let _ = aliased_id y in let (z @ unique) = if b then x else y in z
                                                                  ^
Error: This value is used here as unique, but it has already been used at:
Line 2, characters 21-22:
2 |   let _ = aliased_id y in let (z @ unique) = if b then x else y in z
                         ^

|}]


let inf5 (b : bool) (y : float) (x : float @ unique) =
  let z = if b then x else y in (z : @ unique)
[%%expect.type {|
val inf5 : bool -> float @ unique -> float @ unique -> float
|}]

let inf6 (x @ unique) = let f x = x in higher_order f x
[%%expect.type {|
val inf6 : 'a @ unique -> 'a
|}]

let unique_default_args ?(x @ unique = 1.0) () = x
[%%expect.type {|
val unique_default_args : ?x:float @ unique -> (unit -> float)
|}]

(* Unique Local *)

let ul (x @ unique local) = x
[%%expect.type {|
val ul : 'a @ local unique -> 'a @ local
|}]

let ul_ret x = exclave_ (x : @ unique)
[%%expect.type {|
val ul_ret : 'a @ unique -> 'a @ local
|}]

let rec foo =
  fun (o @ local) ->
  match (o : @ unique) with
  | Some () -> foo None
  | None -> ()
[%%expect.type {|
val foo : unit option @ local unique -> unit
|}]

let rec bar =
  fun (o @ unique) ->
  match o with
  | Some () -> ()
  | None -> bar (stack_ (Some ())) [@nontail]
[%%expect.type {|
val bar : unit option @ local unique -> unit
|}]

let foo : string @ local unique -> unit = fun (s @ local) -> ()
[%%expect.type {|
val foo : string @ local unique -> unit
|}]

let bar : string @ local unique -> unit = fun (s @ unique) -> ()
[%%expect.type {|
val bar : string @ local unique -> unit
|}]

(* Currying *)

let curry =
  let foo ~a ~b ~c ~d = (a, b, c, (d : @ unique)) in
  foo ~a:3 ~c:4
[%%expect.type {|
val curry : b:'_weak1 -> d:'_weak2 @ unique -> int * '_weak1 * int * '_weak2
|}]

(* the following two failed because top-level must be many *)
(* TODO: maybe a particular error for that? *)
let curry =
  let foo ~a ~b ~c ~d = (a, b, (c : @ unique), (d : @ unique)) in
  foo ~a:3 ~c:4
[%%expect.error {|
Line 3, characters 2-15:
3 |   foo ~a:3 ~c:4
      ^^^^^^^^^^^^^
Error: This value is "once" but is expected to be "many".
|}]

let curry =
  let foo ~a ~b ~c ~d = ((a : @ unique), b, c, d) in
  foo ~a:3 ~c:4
[%%expect.error {|
Line 3, characters 2-15:
3 |   foo ~a:3 ~c:4
      ^^^^^^^^^^^^^
Error: This value is "once" but is expected to be "many".
|}]

let curry =
  let foo ~a ~b ~c ~d = (a, (b : @ unique), c, (d : @ unique)) in
  foo ~a:3 ~c:4
[%%expect.type {|
val curry :
  b:'_weak3 @ unique -> d:'_weak4 @ unique -> int * '_weak3 * int * '_weak4
|}]

let curry =
  let foo ~a ~b ~c ~d = (a, b, (c : @ unique), (d : @ unique)) in
  let bar = foo ~a:3 ~b:2 ~c:4 in
  (bar ~d:3, bar ~d:5)
[%%expect.error {|
Line 4, characters 13-16:
4 |   (bar ~d:3, bar ~d:5)
                 ^^^
Error: This value is used here,
       but it is defined as once and is also being used at:
Line 4, characters 3-6:
4 |   (bar ~d:3, bar ~d:5)
       ^^^

|}]

let curry =
  let foo ~a ~b ~c ~d = (a, b, (c : @ unique), (d : @ unique)) in
  let bar = foo ~a:3 ~c:4 in
  let baz = bar ~b:4 in (baz ~d:3, baz ~d:5)
[%%expect.error {|
Line 4, characters 35-38:
4 |   let baz = bar ~b:4 in (baz ~d:3, baz ~d:5)
                                       ^^^
Error: This value is used here,
       but it is defined as once and is also being used at:
Line 4, characters 25-28:
4 |   let baz = bar ~b:4 in (baz ~d:3, baz ~d:5)
                             ^^^

|}]

let curry =
  let (x @ unique) = "foo" in
  let foo () = (x : @ unique) in
  (foo (), foo ())
[%%expect.error {|
Line 4, characters 11-14:
4 |   (foo (), foo ())
               ^^^
Error: This value is used here,
       but it is defined as once and is also being used at:
Line 4, characters 3-6:
4 |   (foo (), foo ())
       ^^^

|}]

type box = { x : int }
[%%expect.type {|
type box = { x : int; }
|}]

let curry (b1 : box @ unique) (b2 : box @ unique) = ()
[%%expect.type {|
val curry : box @ unique -> (box @ unique -> unit)
|}]

let curry : box @ unique -> box @ unique -> unit = fun b1 b2 -> ()
[%%expect.type {|
val curry : box @ unique -> box @ unique -> unit
|}]

let use_unique (x @ unique) = ()
[%%expect.type {|
val use_unique : 'a @ unique -> unit
|}]

let curry : box @ unique -> (box @ unique -> unit) = fun b1 b2 -> use_unique b1; ()
[%%expect.error {|
Line 1, characters 57-59:
1 | let curry : box @ unique -> (box @ unique -> unit) = fun b1 b2 -> use_unique b1; ()
                                                             ^^
Error: The pattern is "aliased"
         because it is used inside the function at line 1, characters 53-83
         which is expected to be "many".
       However, the pattern highlighted is expected to be "unique".
|}]

let curry : box @ unique -> (box @ unique -> unit) = fun b1 -> function | b2 -> use_unique b1; ()
[%%expect.error {|
Line 1, characters 57-59:
1 | let curry : box @ unique -> (box @ unique -> unit) = fun b1 -> function | b2 -> use_unique b1; ()
                                                             ^^
Error: The pattern is "aliased"
         because it is used inside the function at line 1, characters 53-97
         which is expected to be "many".
       However, the pattern highlighted is expected to be "unique".
|}]

(* For nested functions, inner functions are not constrained *)
let no_curry : box @ unique -> (box @ unique -> unit) = fun b1 -> fun b2 -> ()
[%%expect.type {|
val no_curry : box @ unique -> (box @ unique -> unit)
|}]

(* If both type and mode are wrong, complain about type *)
let f () =
  let id2 (x : string) = aliased_id x in
  let (r @ unique) = 42 in
  id2 r
[%%expect.error {|
Line 4, characters 6-7:
4 |   id2 r
          ^
Error: The value "r" has type "int" but an expression was expected of type "string"
|}]

let return_local : 'a @ local -> 'a @ local = fun x -> x
let return_global : 'a @ local -> int = fun x -> 0
[%%expect.type {|
val return_local : 'a @ local -> 'a @ local
val return_global : 'a @ local -> int
|}]


(* recursive function *)
(* the following error, because make_tree must return unique
    (which is needed for x to be unique), and therefore
    cannot return (x, x) *)
type tree = Leaf | Node of tree * tree
let rec make_tree = fun n ->
  if n <= 0 then Leaf
  else let (x @ unique) = make_tree (n - 1)
       in Node (x, x)
[%%expect.error {|
Line 5, characters 19-20:
5 |        in Node (x, x)
                       ^
Error: This value is used here, but it is also being used as unique at:
Line 5, characters 16-17:
5 |        in Node (x, x)
                    ^

|}]
[%%expect.type {|
type tree = Leaf | Node of tree * tree
|}]

(* Uniqueness is unbroken by the implicit positional argument. *)
let f ~(call_pos : [%call_pos]) () =
  let (x @ unique) = call_pos in
  (x, x)
;;
[%%expect.type {|
val f : call_pos:[%call_pos] -> unit -> lexing_position * lexing_position
|}]

let f ~(call_pos : [%call_pos]) () =
  ((call_pos, call_pos) : @ unique)
;;
[%%expect.error {|
Line 2, characters 14-22:
2 |   ((call_pos, call_pos) : @ unique)
                  ^^^^^^^^
Error: This value is used here, but it is also being used as unique at:
Line 2, characters 4-12:
2 |   ((call_pos, call_pos) : @ unique)
        ^^^^^^^^

|}]

let array_pats (arr : int option array) =
  match arr with
  | [| o |] -> let _ = unique_id arr in aliased_id o
  | _ -> None
[%%expect.error {|
Line 3, characters 33-36:
3 |   | [| o |] -> let _ = unique_id arr in aliased_id o
                                     ^^^
Error: This value is used here as unique,
       but it has already been used in an array pattern at:
Line 3, characters 4-11:
3 |   | [| o |] -> let _ = unique_id arr in aliased_id o
        ^^^^^^^

|}]

let iarray_pats (arr : int option iarray) =
  match arr with
  | [: o :] -> let _ = unique_id arr in unique_id o
  | _ -> None
[%%expect.error {|
Line 3, characters 50-51:
3 |   | [: o :] -> let _ = unique_id arr in unique_id o
                                                      ^
Error: This value is used here,
       but it is part of a value that has already been used as unique at:
Line 3, characters 33-36:
3 |   | [: o :] -> let _ = unique_id arr in unique_id o
                                     ^^^

|}]

(* Shadowing of unique variables *)
let shadow x =
  x, (let x = (1, 2) in x)
[%%expect.type {|
val shadow : 'a -> 'a * (int * int)
|}]

let array_pat_barrier (arr : int option array) =
  match arr with
  | [| _ |] -> unique_id arr
  | _ -> [| None |]
[%%expect.error {|
Line 3, characters 25-28:
3 |   | [| _ |] -> unique_id arr
                             ^^^
Error: This value is used here as unique,
       but it has already been used in an array pattern at:
Line 3, characters 4-11:
3 |   | [| _ |] -> unique_id arr
        ^^^^^^^

|}]

let iarray_pat_barrier (arr : int option iarray) =
  match arr with
  | [: _ :] -> unique_id arr
  | _ -> [: None :]
[%%expect.error {|
Line 3, characters 25-28:
3 |   | [: _ :] -> unique_id arr
                             ^^^
Error: This value is used here as unique,
       but it has already been used in an array pattern at:
Line 3, characters 4-11:
3 |   | [: _ :] -> unique_id arr
        ^^^^^^^

|}]

let constant_pat_barrier (opt : int option) =
  match opt with
  | Some 1 -> unique_id opt
  | _ -> None
[%%expect.error {|
Line 3, characters 24-27:
3 |   | Some 1 -> unique_id opt
                            ^^^
Error: This value is used here as unique,
       but part of it has already been used in a constant pattern at:
Line 3, characters 9-10:
3 |   | Some 1 -> unique_id opt
             ^

|}]

let lazy_pat_barrier (l : int Lazy.t) =
  match l with
  | lazy 1 -> unique_id l
  | _ -> lazy 2
[%%expect.error {|
Line 3, characters 24-25:
3 |   | lazy 1 -> unique_id l
                            ^
Error: This value is used here as unique,
       but it has already been used in a lazy pattern at:
Line 3, characters 4-10:
3 |   | lazy 1 -> unique_id l
        ^^^^^^

|}]
