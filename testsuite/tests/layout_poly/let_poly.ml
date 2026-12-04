(* TEST
 flags = "-extension layout_poly_alpha -extension layouts_beta";
 { expect; }
 { expect.opt; }
*)

external to_int64 : int64_u -> int64 = "%box_int64"
external to_float : float# -> float = "%box_float"
external to_int8 : int8# -> int8 = "%tag_int8"
external to_nativeint : nativeint_u -> nativeint = "%box_nativeint"
[%%expect{|
external to_int64 : int64_u -> int64 = "%box_int64"
external to_float : float# -> float = "%box_float"
external to_int8 : int8# -> int8 = "%tag_int8"
external to_nativeint : nativeint_u -> nativeint = "%box_nativeint"
|}]

(* Simple let poly_ with a polymorphic function *)
let poly_ id x = x
[%%expect{|
val poly_ id : 'a -> 'a = <lpoly>
|}]

let (a, b, c, d) =
  let poly_ tuple x y = (x, y) in
  let (a, b) = tuple "a" #1L in
  let (c, d) = tuple #42.0 "d" in
  (a, to_int64 b, to_float c, d)
[%%expect{|
val a : string = "a"
val b : int64 = 1L
val c : float = 42.
val d : string = "d"
|}]

let (a, b, c, d, e, f) =
  let poly_ tuple x y = Sys.opaque_identity (x + 1, y) in
  let (a, b) = tuple 1 #1L in
  let (c, d) = tuple 2 #42.0 in
  let (e, f) = tuple 3 "hi" in
  (a, to_int64 b, c, to_float d, e, f)
[%%expect{|
val a : int = 2
val b : int64 = 1L
val c : int = 3
val d : float = 42.
val e : int = 4
val f : string = "hi"
|}]

let (a, b, c, d) =
  let poly_ tuple_u x y = #(x, y) in
  let #(a, b) = tuple_u "a" #1L in
  let #(c, d) = tuple_u #42.0 "d" in
  (a, to_int64 b, to_float c, d)
[%%expect{|
val a : string = "a"
val b : int64 = 1L
val c : float = 42.
val d : string = "d"
|}]

let poly_ id =
  let f x = x in
  f
[%%expect{|
Lines 2-3, characters 2-3:
2 | ..let f x = x in
3 |   f
Error: This expression is not allowed in a "let poly_" definition;
       it must be a function.
|}]

(* Let poly_ with multiple bindings - all must be poly_ *)
let poly_ const x y = x
and poly_ apply f x = f x
[%%expect{|
val poly_ const : 'a -> 'b -> 'a = <lpoly>
val poly_ apply : ('a -> 'b) -> 'a -> 'b = <lpoly>
|}]

(* CR-soon zqian: Tuple patterns are not yet supported by transl.
Therefore, in the following typing test, we intentionally write the wrong
signature such that the inferred signature can be printed and inspected, and we
never go to lambda. We should add the corresponding positive test once it can
go through transl. *)

(* Tuple pattern - both bindings have separate univars *)
module _ : sig
  val f : int
  val g : int
end = struct
  let poly_ (f, g) = ((fun a b -> a), (fun c d -> d))
end
[%%expect{|
Line 5, characters 21-53:
5 |   let poly_ (f, g) = ((fun a b -> a), (fun c d -> d))
                         ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This expression is not allowed in a "let poly_" definition;
       it must be a function.
|}]

(* Regular let cannot be given a layout_ type *)
module _ : sig
  val regular_id : layout_ x. ('a : x). 'a -> 'a
end = struct
  let regular_id x = x
end
[%%expect{|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   let regular_id x = x
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig val regular_id : 'a -> 'a end
       is not included in
         sig val poly_ regular_id : 'a -> 'a end
       Values do not match:
         val regular_id : 'a -> 'a
       is not included in
         val poly_ regular_id : 'a -> 'a
       The type "'a -> 'a" is not compatible with the type "'b -> 'b"
       The type "'b" is layout polymorphic,
       but "'a" is not layout polymorphic.
|}]

(* a [let poly_] binding of a tuple. The middle-end won't support this in the
   foreseeable future *)
let poly_ foo, bar = (fun x -> x, fun x _ -> x)
[%%expect{|
Line 1, characters 21-47:
1 | let poly_ foo, bar = (fun x -> x, fun x _ -> x)
                         ^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This expression should not be a function, the expected type is "'a * 'b"
|}]

(* CR-someday zqian: Mixing poly_ and non-poly_ in let ... and ... is a type
   error for now, but we may want to allow this in the future. *)
let poly_ f x = x
and g x = x
[%%expect{|
Line 2, characters 0-11:
2 | and g x = x
    ^^^^^^^^^^^
Error: All bindings in a "let" must be either all "poly_" or all non-"poly_"
|}]

let poly_ (f | f) = fun x -> x
[%%expect{|
Line 1, characters 10-17:
1 | let poly_ (f | f) = fun x -> x
              ^^^^^^^
Error: This pattern is not allowed in a "let poly_" definition;
       it must be a variable.
|}]

let poly_ _ = fun x -> x
[%%expect{|
Line 1, characters 10-11:
1 | let poly_ _ = fun x -> x
              ^
Error: This pattern is not allowed in a "let poly_" definition;
       it must be a variable.
|}]

let () =
  let poly_ (f | f) = fun x -> x in
  ()
[%%expect{|
Line 2, characters 12-19:
2 |   let poly_ (f | f) = fun x -> x in
                ^^^^^^^
Error: This pattern is not allowed in a "let poly_" definition;
       it must be a variable.
|}]

(* [let mutable] bindings cannot be [poly_] *)
let () =
  let mutable poly_ f = fun x -> x in
  ignore (f 42)
[%%expect{|
Line 2, characters 20-21:
2 |   let mutable poly_ f = fun x -> x in
                        ^
Error: Mutable let bindings are not allowed to have layout-polymorphic types
|}]

(* Error when poly_ binding generalizes no layout variables *)
let poly_ f = 42
[%%expect{|
Line 1, characters 14-16:
1 | let poly_ f = 42
                  ^^
Error: This expression is not allowed in a "let poly_" definition;
       it must be a function.
|}]

(* layout-polymorphic id can be instatiated to value id *)
module _ : sig
  val id : 'a -> 'a
end = struct
  let poly_ id x = x
end
[%%expect{|
|}]

(* The RHS has to be a syntactic value *)
let poly_ pair = let y = 42 in fun x -> #(x, y)
[%%expect{|
Line 1, characters 17-47:
1 | let poly_ pair = let y = 42 in fun x -> #(x, y)
                     ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This expression is not allowed in a "let poly_" definition;
       it must be a function.
|}]

(* constructor: passing when all args are syntactic values *)
let poly_ f = Some (fun x -> x)
[%%expect{|
Line 1, characters 14-31:
1 | let poly_ f = Some (fun x -> x)
                  ^^^^^^^^^^^^^^^^^
Error: This expression is not allowed in a "let poly_" definition;
       it must be a function.
|}]

(* constructor: failing when an arg is not a syntactic value *)
let poly_ f = Some (let x = ref 0 in x)
[%%expect{|
Line 1, characters 14-39:
1 | let poly_ f = Some (let x = ref 0 in x)
                  ^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This expression is not allowed in a "let poly_" definition;
       it must be a function.
|}]

(* variant: passing - no payload *)
let poly_ f _ = `A
[%%expect{|
val poly_ f : 'a -> [> `A ] = <lpoly>
|}]

(* variant: passing - payload is a syntactic value *)
let poly_ f = `A (fun x -> x)
[%%expect{|
Line 1, characters 14-29:
1 | let poly_ f = `A (fun x -> x)
                  ^^^^^^^^^^^^^^^
Error: This expression is not allowed in a "let poly_" definition;
       it must be a function.
|}]

(* variant: failing - payload is not a syntactic value *)
let poly_ f = `A (let x = ref 0 in x)
[%%expect{|
Line 1, characters 14-37:
1 | let poly_ f = `A (let x = ref 0 in x)
                  ^^^^^^^^^^^^^^^^^^^^^^^
Error: This expression is not allowed in a "let poly_" definition;
       it must be a function.
|}]

(* tuple: passing when all components are syntactic values *)
let (x, f, a, y, g, b) =
  let poly_ p = (42, fun x -> x) in
  let (x, f) = p in
  let (y, g) = p in
  let #(a, b) = #(f #1.0, g #3L) in
  (x, f, to_float a, y, g, to_int64 b)
[%%expect{|
Line 2, characters 16-32:
2 |   let poly_ p = (42, fun x -> x) in
                    ^^^^^^^^^^^^^^^^
Error: This expression is not allowed in a "let poly_" definition;
       it must be a function.
|}]

(* tuple: failing when a component is not a syntactic value *)
let poly_ f = (let x = ref 0 in x, fun x -> x)
[%%expect{|
Line 1, characters 14-46:
1 | let poly_ f = (let x = ref 0 in x, fun x -> x)
                  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This expression is not allowed in a "let poly_" definition;
       it must be a function.
|}]

(* unboxed tuple: passing when all components are syntactic values *)
let poly_ f = #(42, fun x -> x)
[%%expect{|
Line 1, characters 14-31:
1 | let poly_ f = #(42, fun x -> x)
                  ^^^^^^^^^^^^^^^^^
Error: This expression is not allowed in a "let poly_" definition;
       it must be a function.
|}]

(* unboxed tuple: failing when a component is not a syntactic value *)
let poly_ f = #((let x = ref 0 in x), fun x -> x)
[%%expect{|
Line 1, characters 14-49:
1 | let poly_ f = #((let x = ref 0 in x), fun x -> x)
                  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This expression is not allowed in a "let poly_" definition;
       it must be a function.
|}]

(* record: passing when all fields are syntactic values *)
type r = { a : int; b : int -> int }
let poly_ f _ = { a = 42; b = fun x -> x }
[%%expect{|
type r = { a : int; b : int -> int; }
val poly_ f : 'a -> r = <lpoly>
|}]

(* record: failing when a field is not a syntactic value *)
let poly_ f = { a = (let x = ref 0 in !x); b = fun x -> x }
[%%expect{|
Line 1, characters 14-59:
1 | let poly_ f = { a = (let x = ref 0 in !x); b = fun x -> x }
                  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This expression is not allowed in a "let poly_" definition;
       it must be a function.
|}]

(* unboxed product record: passing when all fields are syntactic values *)
type ur = #{ a : int; b : int }
let poly_ f _ = #{ a = 42; b = 0 }
[%%expect{|
type ur = #{ a : int; b : int; }
val poly_ f : 'a -> ur = <lpoly>
|}]

(* unboxed product record: failing when a field is not a syntactic value *)
let poly_ f = #{ a = (let x = ref 0 in !x); b = 0 }
[%%expect{|
Line 1, characters 14-51:
1 | let poly_ f = #{ a = (let x = ref 0 in !x); b = 0 }
                  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This expression is not allowed in a "let poly_" definition;
       it must be a function.
|}]

(* RHS might constrain a layout and makes it not polymorphic *)
type ('a : value) t = T of 'a

let poly_ f x y = #(x, T y)
[%%expect{|
type 'a t = T of 'a
val poly_ f : 'b. 'a -> 'b -> #('a * 'b t) = <lpoly>
|}]

(* [any] doesn't really constrain the layout *)
let poly_ f x = (x : (_ : any))
[%%expect{|
val poly_ f : 'a -> 'a = <lpoly>
|}]

(* [value] does constrain the layout *)
let poly_ f x = (x : (_ : value))
[%%expect{|
Line 1, characters 10-11:
1 | let poly_ f x = (x : (_ : value))
              ^
Error: This binding has no layout variables, so "poly_" has no effect.
       Consider using a regular "let" instead.
|}]

(* [assert false] is layout poly *)
let poly_ f () = assert false
[%%expect{|
val poly_ f : unit -> 'a = <lpoly>
|}]

(* Unannotated locally abstract types bound by a [let poly_] get layout
   variables. *)
let poly_ id (type a) (x : a) = x
[%%expect{|
val poly_ id : 'a -> 'a = <lpoly>
|}]

(* However, this doesn't apply to locally abstract types not bound directly by
   the [let poly_]... *)
let poly_ f (y : 'b) =
  let g (type a) (x : a) = x in
  ignore (g #1.5);
  y
[%%expect{|
Line 3, characters 12-16:
3 |   ignore (g #1.5);
                ^^^^
Error: This constant has type "float#" but an expression was expected of type
         "('a : value)"
       The layout of float# is float64
         because it is the unboxed version of the primitive type float.
       But the layout of float# must be a value layout
         because of the definition of g at line 2, characters 8-28.
|}]

(* ...but it does still apply when all parameters are written on the right of
   [=]. *)
let poly_ id = fun (type a) (x : a) -> x
[%%expect{|
val poly_ id : 'a -> 'a = <lpoly>
|}]

let poly_ f (y : 'b) = fun (type a) (x : a) -> y
[%%expect{|
val poly_ f : 'a. 'b -> 'a -> 'b = <lpoly>
|}]

(* Edge case: a default argument's [fun] has more parameters, which we don't
   count as bound by the [let poly_]. *)
let poly_ f ?(g = fun (type a) (x : a) -> x) (y : 'b) = y
[%%expect{|
val poly_ f : 'a. ?g:('a -> 'a) -> 'b -> 'b = <lpoly>
|}]

(* [let poly_] with an optional argument *)
let _ =
  let poly_ f ?x y z =
    match x with
    | Some x -> #(x, y)
    | None -> #(0, z)
  in
  let #(a, b) = f #42.0 #360.0 in
  let #(c, d) = f ~x:2 #13s #17s in
  ((a, to_float b), (c, to_int8 d))
[%%expect{|
- : (int * float) * (int * int8) = ((0, 360.), (2, 13s))
|}]

(* [let poly_] with an default argument *)
let _ =
  let poly_ f ?(x = 0) y = #(x, y) in
  let #(a, b) = f #42.0 in
  let #(c, d) = f ~x:2 #13s in
  ((a, to_float b), (c, to_int8 d))
[%%expect{|
- : (int * float) * (int * int8) = ((0, 42.), (2, 13s))
|}]

(* An optional argument whose kind is a layout variable. *)
let _ =
  let poly_ f ?x y =
    match x with Some x -> x | None -> y
  in
  let a = f #1.5 |> to_float in
  let b = f ~x:#2.5 #1.1 |> to_float in
  let c = f ~x:#2s #1s |> to_int8 in
  (a, b, c)
[%%expect{|
- : float * float * int8 = (1.5, 2.5, 2s)
|}]

(* A default argument whose type mentions a layout variable. *)
let _ =
  let poly_ app ?(k = fun z -> z) y = k y in
  (to_float (app #1.5), to_float (app ~k:(fun _ -> #2.5) #1.5), app "s")
[%%expect{|
- : float * float * string = (1.5, 2.5, "s")
|}]

(* A default argument whose type is a layout variable. *)
let _ =
  let poly_ f ~d ?(e = d) () = e in
  let a = f ~d:#1.5 () |> to_float in
  let b = f ~d:#1L ~e:#2L () |> to_int64 in
  let c = f ~d:"d" ?e:None () in
  (a, b, c)
[%%expect{|
- : float * int64 * string = (1.5, 2L, "d")
|}]

(* A default that captures an outer variable. *)
let _ =
  let c = #2.5 in
  let poly_ m ?(e = c) y = #(e, y) in
  let #(e1, s) = m "x" in
  let #(e2, y) = m #7.5 in
  (to_float e1, s, to_float e2, to_float y)
[%%expect{|
- : float * string * float * float = (2.5, "x", 2.5, 7.5)
|}]

(* The optional argument is erased because of the expected type. *)
let _ =
  let poly_ app ?(k = fun z -> z) y = k y in
  let apply (f : float# -> float#) x = f x in
  to_float (apply app #1.5)
[%%expect{|
- : float = 1.5
|}]

(* Like polymorphic annotations, locally abstract polymorphic annotations
   don't get layout variables. *)
let poly_ f : type a. a -> a = fun x -> x
[%%expect{|
Line 1, characters 10-11:
1 | let poly_ f : type a. a -> a = fun x -> x
              ^
Error: This binding has no layout variables, so "poly_" has no effect.
       Consider using a regular "let" instead.
|}]

let poly_ id (type a) : a -> a = fun x -> x
[%%expect{|
val poly_ id : 'a -> 'a = <lpoly>
|}]

let poly_ id : _ -> _ = fun (type a) (x : a) -> x
[%%expect{|
val poly_ id : 'a -> 'a = <lpoly>
|}]

let _ =
  let poly_ id = stack_ (fun (type a) (x : a) -> x) in
  id ()
[%%expect{|
- : unit = ()
|}]

let _ =
  let poly_ id (type a) (x : a) = x in
  let poly_ swap (type a b) (#(x, y) : #(a * b)) = #(y, x) in
  let #(a, b) = swap #(#1L, #2.5) in
  (to_float (id #1.5), to_int64 (id #2L), id "s", to_float a, to_int64 b)
[%%expect{|
- : float * int64 * string * float * int64 = (1.5, 2L, "s", 2.5, 1L)
|}]

(* Binding a layout-polymorphic locally abstract type as a local type
   preserves its layout polymorphism. *)
let _ =
  let poly_ f (type a) (x : a) =
    let module M = struct type t = a let id (y : t) = y end in
    M.id x
  in
  (to_float (f #1.5), f "s")
[%%expect{|
- : float * string = (1.5, "s")
|}]

(* We observe that foo is polymorphic on two types sharing the same polymorphic
   layout *)
let poly_ foo x y =
  let id z = z in
  let _ = id x in
  let _ = id y in
  ()
[%%expect{|
val foo : layout_ l. ('a : l) ('b : l). 'a -> 'b -> unit = <lpoly>
|}]

(* We observe that foo is polymorphic on two types NOT sharing the same polymorphic
   layout. *)
let poly_ foo x y =
  let poly_ id z = z in
  let _ = id x in
  let _ = id y in
  ()
[%%expect{|
val poly_ foo : 'a -> 'b -> unit = <lpoly>
|}]

(* [rec] prevents layout polymorphism, even for fake recursion (no
   self-reference). *)
let rec poly_ f _ x = x
[%%expect{|
Line 1, characters 14-15:
1 | let rec poly_ f _ x = x
                  ^
Warning 218: poly_ has no effect in recursive bindings, which do not support layout polymorphism. Consider using a regular let rec instead.

val f : 'a -> 'b -> 'b = <fun>
|}]

(* CR-someday zqian: [rec poly_] should work with explicit user annotations. *)
let rec poly_ f : layout_ l. ('a : l). 'a -> 'a = fun x -> x
[%%expect{|
Line 1, characters 18-47:
1 | let rec poly_ f : layout_ l. ('a : l). 'a -> 'a = fun x -> x
                      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Layout polymorphism is not supported in term-level type annotations
|}]

(* CR-soon zqian: should be layout poly, once we support instantiation. *)
let rec poly_ f : layout_ l. ('a : l). 'a -> 'a = fun x -> f x
[%%expect{|
Line 1, characters 18-47:
1 | let rec poly_ f : layout_ l. ('a : l). 'a -> 'a = fun x -> f x
                      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Layout polymorphism is not supported in term-level type annotations
|}]

(* CR-soon zqian: should be layout poly, once we support instantiation. *)
let rec poly_ g : layout_ l. ('a : l). 'a -> 'a = fun x -> h x
and poly_ h : layout_ l. ('a : l). 'a -> 'a = fun x -> g x
[%%expect{|
Line 1, characters 18-47:
1 | let rec poly_ g : layout_ l. ('a : l). 'a -> 'a = fun x -> h x
                      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Layout polymorphism is not supported in term-level type annotations
|}]

(* either all poly, or none poly. *)
let rec poly_ f x = g x
and g x = f x
[%%expect{|
Line 2, characters 0-13:
2 | and g x = f x
    ^^^^^^^^^^^^^
Error: All bindings in a "let" must be either all "poly_" or all non-"poly_"
|}]

let rec x = let poly_ f = fun y -> y in f
[%%expect{|
val x : 'a -> 'a = <fun>
|}]

let one =
  let rec x = let poly_ f = fun y -> y in f
  and z = fun () -> x 1 in
  z ()
[%%expect{|
val one : int = 1
|}]

let rec x = let poly_ f = fun y -> let _ = x in y in f
[%%expect{|
Line 1, characters 12-54:
1 | let rec x = let poly_ f = fun y -> let _ = x in y in f
                ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This kind of expression is not allowed as right-hand side of "let rec"
|}]

(* The following fails, because [f] contains a captured environment containing x which is
   regional, and that makes the captured environment to be local, which makes [f] unable
   to escape the region. *)
let _bar (x @ local) =
  let poly_ f _ = x in
  f
[%%expect{|
Line 3, characters 2-3:
3 |   f
      ^
Error: This value is "local"
         because it is allocated at line 2, characters 14-19 containing data
         which is "local" to the parent region
         because it closes over the value "x" at line 2, characters 18-19
         which is "local" to the parent region.
       However, the highlighted expression is expected to be "local" to the parent region or "global"
         because it is a function return value.
         Hint: Use exclave_ to return a local value.
|}]

(* multiple poly can be have different captured environment mode *)
let f (x @ local) =
  let poly_ f _ = x
  and poly_ g _ = () in
  g
[%%expect{|
Line 2, characters 12-13:
2 |   let poly_ f _ = x
                ^
Warning 26 [unused-var]: unused variable "f".

val f : 'a @ local -> ('b -> unit) = <fun>
|}]

(* let poly_ instantiation *)
let (a, b) =
  let poly_ id x = x in
  (id 42, id #43.0 |> to_float)
[%%expect{|
val a : int = 42
val b : float = 43.
|}]

(* let poly_ instantiation with multiple variables *)
let (a, b, c, d) =
  let poly_ tuple x y = (x, y) in
  let (a, b) = tuple #42s #43.0 in
  let (c, d) = tuple #44L #45n in
  (to_int8 a, to_float b, to_int64 c, to_nativeint d)
[%%expect{|
val a : int8 = 42s
val b : float = 43.
val c : int64 = 44L
val d : nativeint = 45n
|}]

let (a, b, c, d) =
  let poly_ tuple_u x y = #(x, y) in
  let #(a, b) = tuple_u #42s #43.0 in
  let #(c, d) = tuple_u #44L #45n in
  (to_int8 a, to_float b, to_int64 c, to_nativeint d)
[%%expect{|
val a : int8 = 42s
val b : float = 43.
val c : int64 = 44L
val d : nativeint = 45n
|}]

(* closure conversion - uniform block *)
let (a, b) =
  let x = true in
  let y = ref "first" in
  let poly_ f z = if x then #(!y, z) else #("false", z) in
  let #(a1, a2) = f 1 in
  y := "second";
  let #(b1, b2) = f #2L in
  (a1, b1)
[%%expect{|
val a : string = "first"
val b : string = "second"
|}]

(* closure conversion - mixed block *)
let a, b, c, d =
  let x = true in
  let y = #1s in
  let poly_ f z = if x then #(y, z) else #(#2s, z) in
  let #(a, b) = f 1 in
  let #(c, d) = f #2L in
  to_int8 a, b, to_int8 c, to_int64 d

[%%expect{|
val a : int8 = 1s
val b : int = 1
val c : int8 = 1s
val d : int64 = 2L
|}]

(* closure-conversion - capture lpoly function *)
let a, b, y =
  let a = #2n in
  let poly_ f x = #(a, x) in
  let poly_ g x =
    let #(b, y) = f x in
    #(a, b, y)
  in
  let #(a, b, y) = g #1.0 in
  to_nativeint a, to_nativeint b, to_float y
[%%expect {|
val a : nativeint = 2n
val b : nativeint = 2n
val y : float = 1.
|}]

(* Nested lpoly functions *)
let x, y =
  let poly_ f x =
    let poly_ g y = #(x, y) in
    g x
  in
  let #(x, y) = f #1.0 in
  to_float x, to_float y
[%%expect {|
val x : float = 1.
val y : float = 1.
|}]

(* Module containing lpoly function *)
let x =
  let module M = struct
    let poly_ id x = x
  end in
  M.id #1s |> to_int8
[%%expect {|
val x : int8 = 1s
|}]

(* Tupled functions *)
let x =
  (* We eagerly bail out of the tupled function optimization when
     encountering non-[scannable] sorts, so we don't hit the fatal error seen
     in let_poly_native.ml. However, we still don't get the tupled function
     optimization. *)
  let poly_ f = fun (g, x) -> g x in
  f ((fun y -> y + 1), 41)

[%%expect{|
val x : int = 42
|}];;

(** Layout-polymorphic bindings in the top-level **)

(* Static binding in expression *)

let poly_ id x = x in
(id 42, id #3.14 |> to_float)
[%%expect {|
- : int * float = (42, 3.14)
|}];;

(* Static module binding in expression *)

let module Id = struct
  let poly_ id x = x
end in
(Id.id 42, Id.id #3.14 |> to_float)
[%%expect {|
- : int * float = (42, 3.14)
|}];;

(* Value binding *)

(* For now, we always force value bindings in the top-level to be at [legacy].
   However, we could change this for staticity. *)
let poly_ id x = x;;
(id 42, id #3.14 |> to_float)
[%%expect {|
val poly_ id : 'a -> 'a = <lpoly>
Line 2, characters 1-3:
2 | (id 42, id #3.14 |> to_float)
     ^^
Error: The value "id" is "dynamic"
       but is expected to be "static"
         because it is layout-polymorphic and being instantiated here.
|}];;

(* lpoly primitives with sort variables *)

external[@layout_poly] id : ('a : any). 'a -> 'a = "%identity"
let poly_id =
  let[@inline never] poly_ f x = id x in
  let a = f 2 in
  let b = f #3.0 |> to_float in
  (a, b)

[%%expect{|
external id : ('a : any). 'a -> 'a = "%identity" [@@layout_poly]
val poly_id : int * float = (2, 3.)
|}]

external[@layout_poly] set_idx : ('a : value_or_null) ('b : any). 'a -> ('a, 'b) idx_mut -> 'b -> unit = "%set_idx"
external[@layout_poly] get_idx : ('a : value_or_null) ('b : any). 'a -> ('a, 'b) idx_mut -> 'b = "%get_idx"
type ('a : any) t = { mutable x : 'a ; y : int }

[%%expect{|
external set_idx : 'a ('b : any). 'a -> ('a, 'b) idx_mut -> 'b -> unit
  = "%set_idx" [@@layout_poly]
external get_idx : 'a ('b : any). 'a -> ('a, 'b) idx_mut -> 'b = "%get_idx"
  [@@layout_poly]
type ('a : any) t = { mutable x : 'a; y : int; }
|}]

let poly_get_set_idx =
  let[@inline never] poly_ get_x r = get_idx r (.x) in
  let[@inline never] poly_ set_x r v = set_idx r (.x) v in
  let r1 = { x = 42 ; y = 3 } in
  let r2 = { x = #42.5 ; y = 3 } in
  let a = get_x r1 in
  let b = get_x r2 |> to_float in
  assert (a = 42 && b = 42.5);
  set_x r1 43;
  set_x r2 #43.5;
  let a = get_x r1 in
  let b = get_x r2 |> to_float in
  assert (a = 43 && b = 43.5);
  ()

[%%expect{|
val poly_get_set_idx : unit = ()
|}]

external[@layout_poly] set_ptr : ('a : value_or_null) ('b : any). #('a * ('a, 'b) idx_mut) -> 'b -> unit = "%unsafe_set_ptr"
external[@layout_poly] get_ptr : ('a : value_or_null) ('b : any). #('a * ('a, 'b) idx_mut) -> 'b = "%unsafe_get_ptr"

[%%expect{|
external set_ptr : 'a ('b : any). #('a * ('a, 'b) idx_mut) -> 'b -> unit
  = "%unsafe_set_ptr" [@@layout_poly]
external get_ptr : 'a ('b : any). #('a * ('a, 'b) idx_mut) -> 'b
  = "%unsafe_get_ptr" [@@layout_poly]
|}]

let poly_get_set_ptr =
  let[@inline never] poly_ get_x r = get_ptr #(r, (.x)) in
  let[@inline never] poly_ set_x r v = set_ptr #(r, (.x)) v in
  let r1 = { x = 42 ; y = 3 } in
  let r2 = { x = #42.5 ; y = 3 } in
  let a = get_x r1 in
  let b = get_x r2 |> to_float in
  assert (a = 42 && b = 42.5);
  set_x r1 43;
  set_x r2 #43.5;
  let a = get_x r1 in
  let b = get_x r2 |> to_float in
  assert (a = 43 && b = 43.5);
  ()

[%%expect{|
val poly_get_set_ptr : unit = ()
|}]

(* test peek/poke primitives *)

type ('a : any) ptr = nativeint_u

external read : ('a : any mod external_). 'a ptr -> 'a = "%peek"
  [@@layout_poly]

external write : ('a : any mod external_). 'a ptr -> 'a -> unit = "%poke"
  [@@layout_poly]

let poly_ f (_ : 'a ptr) (x : 'a) = x

[%%expect{|
type ('a : any) ptr = nativeint_u
external read : ('a : any mod external_). 'a ptr -> 'a = "%peek"
  [@@layout_poly]
external write : ('a : any mod external_). 'a ptr -> 'a -> unit = "%poke"
  [@@layout_poly]
val poly_ f : 'a ptr -> 'a -> 'a = <lpoly>
|}]

let poly_ f (p : 'a ptr) (_ : 'a) : 'a = read p

[%%expect{|
Line 1, characters 41-47:
1 | let poly_ f (p : 'a ptr) (_ : 'a) : 'a = read p
                                             ^^^^^^
Error: The peek primitive does not currently support layout polymorphic arguments
|}]

let poly_ f (p : 'a ptr) (x : 'a) = write p x

[%%expect{|
Line 1, characters 36-45:
1 | let poly_ f (p : 'a ptr) (x : 'a) = write p x
                                        ^^^^^^^^^
Error: The poke primitive does not currently support layout polymorphic arguments
|}]

(* Modules containing lpoly items *)

let with_int, with_unboxed_float =
  (* this one might end up being all values *)
  let poly_ make_m1 x =
    let module M = struct
      let k = x
    end in
    M.k
  in
  make_m1 42, to_float (make_m1 #42.5)
[%%expect {|
val with_int : int = 42
val with_unboxed_float : float = 42.5
|}]

let with_int, with_unboxed_float =
  (* this one always contains nonvalues *)
  let poly_ make_m2 x =
    let module M = struct
      let j = #42.5
      let k = x
    end in
    M.k
  in
  make_m2 42, to_float (make_m2 #42.5)
[%%expect {|
val with_int : int = 42
val with_unboxed_float : float = 42.5
|}]

(* Test scannable prefix length check for lpoly local modules. *)
type ('a : any) pair = #('a * 'a)
type ('a : any) fields_256 = 'a pair pair pair pair pair pair pair pair
[%%expect {|
type ('a : any) pair = #('a * 'a)
type ('a : any) fields_256 = 'a pair pair pair pair pair pair pair pair
|}]

(* This module has too many value fields before the flat suffix. *)
let with_unboxed_float =
  let poly_ make_large_module x =
    let module M = struct
      let padding : int fields_256 =
        let p = #(0, 0) in
        let p = #(p, p) in
        let p = #(p, p) in
        let p = #(p, p) in
        let p = #(p, p) in
        let p = #(p, p) in
        let p = #(p, p) in
        let p = #(p, p) in
        p
      let k = x
    end in
    M.k
  in
  to_float (make_large_module #42.5)
[%%expect {|
Lines 3-15, characters 19-7:
 3 | ...................struct
 4 |       let padding : int fields_256 =
 5 |         let p = #(0, 0) in
 6 |         let p = #(p, p) in
 7 |         let p = #(p, p) in
...
12 |         let p = #(p, p) in
13 |         p
14 |       let k = x
15 |     end...
Error: Mixed blocks may contain at most 254 value fields prior to the flat suffix, but this one contains 256.
|}]

(* This module is all values, so it is a uniform block. *)
let with_float =
  let poly_ make_large_module x =
    let module M = struct
      let padding : int fields_256 =
        let p = #(0, 0) in
        let p = #(p, p) in
        let p = #(p, p) in
        let p = #(p, p) in
        let p = #(p, p) in
        let p = #(p, p) in
        let p = #(p, p) in
        let p = #(p, p) in
        p
      let k = x
    end in
    M.k
  in
  make_large_module 42.5
[%%expect {|
val with_float : float = 42.5
|}]

(** GADTs **)

type (_ : any, _ : any) eq = Refl : ('a : any). ('a, 'a) eq

(* As layout information escapes GADTs, the body of this function unifies the
   layouts of [a] and [b] without unifying the types. *)
let poly_ cast (type a b) (e : (a, b) eq) (x : a) : b = match e with Refl -> x
[%%expect{|
type (_ : any, _ : any) eq = Refl : ('a : any). ('a, 'a) eq
val cast : layout_ l. ('a : l) ('b : l). ('a, 'b) eq -> 'a -> 'b = <lpoly>
|}]

type (_ : any) w = Any : ('a : any). 'a w | Float_u : float# w
type (_ : any) v = Int : int v | Float_v : float# v
[%%expect{|
type (_ : any) w = Any : ('a : any). 'a w | Float_u : float# w
type (_ : any) v = Int : int v | Float_v : float# v
|}]

(* In a non-[poly_] declaration, [a] would be restricted to [value], making
   [Float_u] impossible and this match exhaustive... *)
let poly_ f (type a) (w : a w) = match w with Any -> ()
[%%expect{|
Line 1, characters 33-55:
1 | let poly_ f (type a) (w : a w) = match w with Any -> ()
                                     ^^^^^^^^^^^^^^^^^^^^^^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "Float_u"

val poly_ f : 'a w -> unit = <lpoly>
|}]

(* ...but it can still be narrowed to [value] with an annotation. *)
let poly_ f (y : 'b) (type a : value) (w : a w) =
  match w with Any -> y | _ -> .
[%%expect{|
val poly_ f : 'a. 'b -> 'a w -> 'b = <lpoly>
|}]

(* CR layouts: This warning is wrong, as [a] is later inferred to have layout
   value. *)
let poly_ f (type a) (w : a w) (x : a) (y : 'b) =
  (match w with Any -> ());
  ignore x;
  y
[%%expect{|
Line 2, characters 2-26:
2 |   (match w with Any -> ());
      ^^^^^^^^^^^^^^^^^^^^^^^^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "Float_u"

val poly_ f : 'a. 'a w -> 'a -> 'b -> 'b = <lpoly>
|}]

let poly_ f (type a) (w : a w) (y : 'b) = match w with Float_u -> y
[%%expect{|
Line 1, characters 42-67:
1 | let poly_ f (type a) (w : a w) (y : 'b) = match w with Float_u -> y
                                              ^^^^^^^^^^^^^^^^^^^^^^^^^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "Any"

val poly_ f : ('a : float64). 'a w -> 'b -> 'b = <lpoly>
|}]

(* A recursive [let poly_] is not layout polymorphic. *)
let rec poly_ f (type a) (w : a w) = match w with Any -> () | _ -> .
[%%expect{|
Line 1, characters 14-15:
1 | let rec poly_ f (type a) (w : a w) = match w with Any -> () | _ -> .
                  ^
Warning 218: poly_ has no effect in recursive bindings, which do not support layout polymorphism. Consider using a regular let rec instead.

val f : 'a w -> unit = <fun>
|}]
