(* TEST
 include stdlib_upstream_compatible;
 {
   oxpect;
 }{
   flags = "-extension layouts_beta";
   oxpect;
 }
*)
[@@@oxpect.stop_after "typing"]

type t_value : value
type t_imm   : immediate
type t_imm64 : immediate64
type t_float64 : float64;;
type t_any   : any;;
[%%expect.type {|
type t_value
type t_imm : immediate
type t_imm64 : immediate64
type t_float64 : float64
type t_any : any
|}]

type t_void  : void;;
[%%expect.type {|
type t_void : void
|}];;

type t_any_mod_separable : any mod separable;;
[%%expect.type {|
type t_any_mod_separable : any separable
|}]

type t_value_or_null : value_or_null;;
[%%expect.type {|
type t_value_or_null : value_or_null
|}]

(******************************************************************)
(* Test 1: Allow non-representable function args/returns in types *)

module type S1 = sig
  val f : int -> t_any
end;;
[%%expect.type {|
module type S1 = sig val f : int -> t_any end
|}];;

module type S1 = sig
  val f : t_any -> int
end;;
[%%expect.type {|
module type S1 = sig val f : t_any -> int end
|}];;

module type S1 = sig
  type t : any

  type ('a : any) s = 'a -> int constraint 'a = t

  type q = t s
end;;
[%%expect.type {|
module type S1 =
  sig type t : any type 'a s = 'a -> int constraint 'a = t type q = t s end
|}]

module type S1 = sig
  type t : any

  type 'a s = 'a -> int constraint 'a = t

  type q = t s
end;;
[%%expect.error {|
Line 4, characters 35-41:
4 |   type 'a s = 'a -> int constraint 'a = t
                                       ^^^^^^
Error: The type constraints are not consistent.
       Type "('a : '_representable_layout_1 separable non_null)"
       is not compatible with type "t"
       The layout of t is any
         because of the definition of t at line 2, characters 2-14.
       But the layout of t must be representable
         because it instantiates an unannotated type parameter of s.
|}]

module type S1 = sig
  type t : any

  type ('a : any) s = int -> 'a constraint 'a = t

  type q = t s
end;;
[%%expect.type {|
module type S1 =
  sig type t : any type 'a s = int -> 'a constraint 'a = t type q = t s end
|}]

module M1 = struct
  type t : any

  type ('a : any) s = { a: 'a -> 'a }

  type q = t s

  let f1 () : 'a s = { a = fun x -> Stdlib_upstream_compatible.Float_u.abs x }
  let f2 () : 'a s = { a = fun x -> x ^ "!" }
  let f3 () : 'a s = { a = fun x -> x + 1 }
end;;
[%%expect.type {|
module M1 :
  sig
    type t : any
    type ('a : any) s = { a : 'a -> 'a; }
    type q = t s
    val f1 : unit -> Stdlib_upstream_compatible.Float_u.t s
    val f2 : unit -> string s
    val f3 : unit -> int s
  end
|}]

module M1 = struct
  type t : any

  type ('a : any) s = A of ('a -> 'a)

  type q = t s

  let f1 () : 'a s = A (fun x -> Stdlib_upstream_compatible.Float_u.abs x)
  let f2 () : 'a s = A (fun x -> x ^ "!")
  let f3 () : 'a s = A (fun x -> x + 1)
end;;
[%%expect.type {|
module M1 :
  sig
    type t : any
    type ('a : any) s = A of ('a -> 'a)
    type q = t s
    val f1 : unit -> Stdlib_upstream_compatible.Float_u.t s
    val f2 : unit -> string s
    val f3 : unit -> int s
  end
|}]

module M1 = struct
  type t : any

  type ('a : any) s = A of { a: 'a -> 'a }

  type q = t s

  let f1 () : 'a s = A { a = fun x -> Stdlib_upstream_compatible.Float_u.abs x }
  let f2 () : 'a s = A { a = fun x -> x ^ "!" }
  let f3 () : 'a s = A { a = fun x -> x + 1 }
end;;
[%%expect.type {|
module M1 :
  sig
    type t : any
    type ('a : any) s = A of { a : 'a -> 'a; }
    type q = t s
    val f1 : unit -> Stdlib_upstream_compatible.Float_u.t s
    val f2 : unit -> string s
    val f3 : unit -> int s
  end
|}]

module M1 = struct
  type t : any

  type ('a : any) s = A : ('a : any) 'b. { a: 'a -> 'b -> 'a } -> 'a s

  type q = t s

  let f0 () = A {a = (fun x y -> x)}
  let f1 () = A {a = (fun x y -> x + 1)}
  let f2 () = A {a = (fun x y -> x ^ "!")}
  let f3 () = A {a = (fun x y -> Stdlib_upstream_compatible.Float_u.abs x)}
  let f4 () = A {a = (fun x y -> x + y)}
  let f5 () = A {a = (fun x y -> x ^ y)}
end;;
[%%expect.type {|
module M1 :
  sig
    type t : any
    type ('a : any) s = A : ('a : any) 'b. { a : 'a -> 'b -> 'a; } -> 'a s
    type q = t s
    val f0 : unit -> 'a s
    val f1 : unit -> int s
    val f2 : unit -> string s
    val f3 : unit -> Stdlib_upstream_compatible.Float_u.t s
    val f4 : unit -> int s
    val f5 : unit -> string s
  end
|}]

module M1 = struct
  type t : any

  type ('a : any) s = A : ('a : any) 'b. ('a -> 'b -> 'a) -> 'a s

  type q = t s

  let f0 () = A (fun x y -> x)
  let f1 () = A (fun x y -> x + 1)
  let f2 () = A (fun x y -> x ^ "!")
  let f3 () = A (fun x y -> Stdlib_upstream_compatible.Float_u.abs x)
  let f4 () = A (fun x y -> x + y)
  let f5 () = A (fun x y -> x ^ y)
end
[%%expect.type {|
module M1 :
  sig
    type t : any
    type ('a : any) s = A : ('a : any) 'b. ('a -> 'b -> 'a) -> 'a s
    type q = t s
    val f0 : unit -> 'a s
    val f1 : unit -> int s
    val f2 : unit -> string s
    val f3 : unit -> Stdlib_upstream_compatible.Float_u.t s
    val f4 : unit -> int s
    val f5 : unit -> string s
  end
|}]

module type S1 = sig
  type t : any

  type ('a : any) s = A : { a: 'a -> 'b -> 'a } -> 'a s

  type q = t s
end;;
[%%expect.type {|
module type S1 =
  sig
    type t : any
    type ('a : any) s = A : { a : 'a -> 'b -> 'a; } -> 'a s
    type q = t s
  end
|}]

module M1 = struct
  type ('a : any) s = A : { a: 'a -> 'b -> 'a } -> 'a s

  let f1 () = A {a = (fun x y -> Stdlib_upstream_compatible.Float_u.abs x)}
end;;
[%%expect.error {|
Line 4, characters 72-73:
4 |   let f1 () = A {a = (fun x y -> Stdlib_upstream_compatible.Float_u.abs x)}
                                                                            ^
Error: The value "x" has type "('a : value)"
       but an expression was expected of type
         "Stdlib_upstream_compatible.Float_u.t" = "float#"
       The layout of Stdlib_upstream_compatible.Float_u.t is float64.
       But the layout of Stdlib_upstream_compatible.Float_u.t must be
         a value layout
         because of the definition of s at line 2, characters 2-55.
|}]

module type S1 = sig
  type t : any

  type ('a : any) s = A : ('a -> 'b -> 'a) -> 'a s

  type q = t s
end;;
[%%expect.type {|
module type S1 =
  sig
    type t : any
    type ('a : any) s = A : ('a -> 'b -> 'a) -> 'a s
    type q = t s
  end
|}]

module M1 = struct
  type ('a : any) s = A : ('a -> 'b -> 'a) -> 'a s

  let f1 () = A (fun x y -> Stdlib_upstream_compatible.Float_u.abs x)
end;;
[%%expect.error {|
Line 4, characters 67-68:
4 |   let f1 () = A (fun x y -> Stdlib_upstream_compatible.Float_u.abs x)
                                                                       ^
Error: The value "x" has type "('a : value)"
       but an expression was expected of type
         "Stdlib_upstream_compatible.Float_u.t" = "float#"
       The layout of Stdlib_upstream_compatible.Float_u.t is float64.
       But the layout of Stdlib_upstream_compatible.Float_u.t must be
         a value layout
         because of the definition of s at line 2, characters 2-50.
|}]

module M1 = struct
  type ('a : any) s = A : ('a : any) 'b. { a: 'a -> 'b -> 'a } -> 'a s

  let f6 () = A {a = (fun x y -> Stdlib_upstream_compatible.Float_u.add x y)}
end;;
[%%expect.error {|
Line 4, characters 74-75:
4 |   let f6 () = A {a = (fun x y -> Stdlib_upstream_compatible.Float_u.add x y)}
                                                                              ^
Error: The value "y" has type "('a : value)"
       but an expression was expected of type
         "Stdlib_upstream_compatible.Float_u.t" = "float#"
       The layout of Stdlib_upstream_compatible.Float_u.t is float64.
       But the layout of Stdlib_upstream_compatible.Float_u.t must be
         a value layout
         because of the definition of s at line 2, characters 2-70.
|}]

module M1 = struct
  type ('a : any) s = A : ('a : any) 'b. ('a -> 'b -> 'a) -> 'a s

  let f6 () = A (fun x y -> Stdlib_upstream_compatible.Float_u.add x y)
end;;
[%%expect.error {|
Line 4, characters 69-70:
4 |   let f6 () = A (fun x y -> Stdlib_upstream_compatible.Float_u.add x y)
                                                                         ^
Error: The value "y" has type "('a : value)"
       but an expression was expected of type
         "Stdlib_upstream_compatible.Float_u.t" = "float#"
       The layout of Stdlib_upstream_compatible.Float_u.t is float64.
       But the layout of Stdlib_upstream_compatible.Float_u.t must be
         a value layout
         because of the definition of s at line 2, characters 2-65.
|}]

module type S1 = sig
  type t : any

  type 'a s = 'a -> int constraint 'a = t
end;;
[%%expect.error {|
Line 4, characters 35-41:
4 |   type 'a s = 'a -> int constraint 'a = t
                                       ^^^^^^
Error: The type constraints are not consistent.
       Type "('a : '_representable_layout_2 separable non_null)"
       is not compatible with type "t"
       The layout of t is any
         because of the definition of t at line 2, characters 2-14.
       But the layout of t must be representable
         because it instantiates an unannotated type parameter of s.
|}]

module type S1 = sig
  type t : any

  type 'a s = int -> 'a constraint 'a = t
end;;
[%%expect.error {|
Line 4, characters 35-41:
4 |   type 'a s = int -> 'a constraint 'a = t
                                       ^^^^^^
Error: The type constraints are not consistent.
       Type "('a : '_representable_layout_3 separable non_null)"
       is not compatible with type "t"
       The layout of t is any
         because of the definition of t at line 2, characters 2-14.
       But the layout of t must be representable
         because it instantiates an unannotated type parameter of s.
|}]

let f1 () : t_any = assert false;;
[%%expect.error {|
Line 1, characters 20-32:
1 | let f1 () : t_any = assert false;;
                        ^^^^^^^^^^^^
Error: This expression has type "t_any" but an expression was expected of type
         "('a : '_representable_layout_4)"
       The layout of t_any is any
         because of the definition of t_any at line 7, characters 0-18.
       But the layout of t_any must be representable
         because we must know concretely how to return a function result.
|}];;

let f1 (x : t_any) = ();;
[%%expect.error {|
Line 1, characters 7-18:
1 | let f1 (x : t_any) = ();;
           ^^^^^^^^^^^
Error: This pattern matches values of type "t_any"
       but a pattern was expected which matches values of type
         "('a : '_representable_layout_5)"
       The layout of t_any is any
         because of the definition of t_any at line 7, characters 0-18.
       But the layout of t_any must be representable
         because we must know concretely how to pass a function argument.
|}];;

(*****************************************************)
(* Test 2: Permit representable function arg/returns *)

(* CR layouts v5: the void bits of this test should be copied here from
   basics_alpha *)
module type S = sig
  val f1 : t_value -> t_value
  val f2 : t_imm -> t_imm64
end;;
[%%expect.type {|
module type S = sig val f1 : t_value -> t_value val f2 : t_imm -> t_imm64 end
|}];;

module type S2 = sig
  val g : float# -> int
end;;
[%%expect.type {|
module type S2 = sig val g : float# -> int end
|}];;

module type S2 = sig
  val g : int -> float#
end
[%%expect.type {|
module type S2 = sig val g : int -> float# end
|}];;

module type S2 = sig
  type t' : float64
  type s' = r' -> int
  and r' = t'
end;;
[%%expect.type {|
module type S2 = sig type t' : float64 type s' = r' -> int and r' = t' end
|}]

module type S2 = sig
  val f : int -> t_float64
end;;
[%%expect.type {|
module type S2 = sig val f : int -> t_float64 end
|}];;

module type S = sig
  type t' : float64
  type 'a s' = 'a -> int constraint 'a = t'
end;;
[%%expect.type {|
module type S =
  sig type t' : float64 type 'a s' = 'a -> int constraint 'a = t' end
|}]

module F2 (X : sig val x : t_float64 end) = struct
  let f () = X.x
end;;
[%%expect.type {|
module F2 :
  functor (X : sig val x : t_float64 end) ->
    sig val f : unit -> t_float64 end
|}];;

module F2 (X : sig val f : t_float64 -> unit end) = struct
  let g z = X.f z
end;;
[%%expect.type {|
module F2 :
  functor (X : sig val f : t_float64 -> unit end) ->
    sig val g : t_float64 -> unit end
|}];;

(**************************************)
(* Test 3: basic annotated parameters *)
type ('a : immediate) imm_id = 'a
[%%expect.type {|
type ('a : immediate) imm_id = 'a
|}];;

type my_int = int imm_id
let plus_3 (x : my_int) = x + 3
let plus_3' (x : int imm_id) = x + 3;;
[%%expect.type {|
type my_int = int imm_id
val plus_3 : my_int -> int
val plus_3' : int imm_id -> int
|}];;

let string_id (x : string imm_id) = x;;
[%%expect.error {|
Line 1, characters 19-25:
1 | let string_id (x : string imm_id) = x;;
                       ^^^^^^
Error: This type "string" should be an instance of type "('a : immediate)"
       The layout of string is value non_float
         because it is the primitive type string.
       But the layout of string must be a sublayout of value non_pointer
         because of the definition of imm_id at line 1, characters 0-33.
       Note: The layout of immediate is value non_pointer.
       Note: The kinds mutable_data, immutable_data, and sync_data have
       the layout value non_float.
|}];;

let id_for_imms (x : 'a imm_id) = x

let three = id_for_imms 3
let true_ = id_for_imms true;;
[%%expect.type {|
val id_for_imms : ('a : immediate). 'a imm_id -> 'a imm_id
val three : int imm_id
val true_ : bool imm_id
|}]

let not_helloworld = id_for_imms "hello world";;
[%%expect.error {|
Line 1, characters 33-46:
1 | let not_helloworld = id_for_imms "hello world";;
                                     ^^^^^^^^^^^^^
Error: This constant has type "string" but an expression was expected of type
         "'a imm_id" = "('a : immediate)"
       The layout of string is value non_float
         because it is the primitive type string.
       But the layout of string must be a sublayout of value non_pointer
         because of the definition of id_for_imms at line 1, characters 16-35.
       Note: The layout of immediate is value non_pointer.
       Note: The kinds mutable_data, immutable_data, and sync_data have
       the layout value non_float.
|}]

(************************************)
(* Test 4: parameters and recursion *)
type ('a : immediate) t4
and s4 = string t4;;
[%%expect.error {|
Line 2, characters 9-15:
2 | and s4 = string t4;;
             ^^^^^^
Error: This type "string" should be an instance of type "('a : immediate)"
       The layout of string is value non_float
         because it is the primitive type string.
       But the layout of string must be a sublayout of value non_pointer
         because of the annotation on 'a in the declaration of the type t4.
       Note: The layout of immediate is value non_pointer.
       Note: The kinds mutable_data, immutable_data, and sync_data have
       the layout value non_float.
|}];;

type s4 = string t4
and ('a : immediate) t4;;
[%%expect.error {|
Line 1, characters 10-16:
1 | type s4 = string t4
              ^^^^^^
Error: This type "string" should be an instance of type "('a : immediate)"
       The layout of string is value non_float
         because it is the primitive type string.
       But the layout of string must be a sublayout of value non_pointer
         because of the annotation on 'a in the declaration of the type t4.
       Note: The layout of immediate is value non_pointer.
       Note: The kinds mutable_data, immutable_data, and sync_data have
       the layout value non_float.
|}]

type s4 = int t4
and ('a : immediate) t4;;
[%%expect.type {|
type s4 = int t4
and ('a : immediate) t4
|}]

type s4 = s5 t4
and ('a : immediate) t4
and s5 = int;;
[%%expect.type {|
type s4 = s5 t4
and ('a : immediate) t4
and s5 = int
|}]

type s4 = s5 t4
and ('a : immediate) t4
and s5 = string;;
[%%expect.error {|
Line 3, characters 0-15:
3 | and s5 = string;;
    ^^^^^^^^^^^^^^^
Error:
       The layout of s5 is value non_float
         because it is the primitive type string.
       But the layout of s5 must be a sublayout of value non_pointer
         because of the annotation on 'a in the declaration of the type t4.
       Note: The layout of immediate is value non_pointer.
       Note: The kinds mutable_data, immutable_data, and sync_data have
       the layout value non_float.
|}]

type ('a : any) t4 = 'a
and s4 = string t4;;
[%%expect.type {|
type ('a : any) t4 = 'a
and s4 = string t4
|}];;

type s4 = string t4
and ('a : any) t4;;
[%%expect.type {|
type s4 = string t4
and ('a : any) t4
|}];;

type ('a : void) void4 = Void4  of 'a [@immediate_all_void_constructor];;
[%%expect.type {|
type ('a : void) void4 = Void4 of 'a [@immediate_all_void_constructor]
|}];;

type ('a : any) any4 = Any4 of 'a
[%%expect.type {|
type ('a : any) any4 = Any4 of 'a
|}];;

(************************************************************)
(* Test 5: You can touch a void, but not return it directly *)

(* CR layouts v5: these tests moved to [basics_alpha.ml].  Bring them here.
   Also the tests will change because we'll allow returning void. *)

(****************************************)
(* Test 6: explicitly polymorphic types *)
type ('a : immediate) t6_imm = T6imm of 'a
type ('a : value) t6_val = T6val of 'a;;
[%%expect.type {|
type ('a : immediate) t6_imm = T6imm of 'a
type 'a t6_val = T6val of 'a
|}];;

let ignore_val6 : 'a . 'a -> unit =
  fun a -> let _ = T6val a in ();;
[%%expect.type {|
val ignore_val6 : 'a -> unit
|}];;

let ignore_imm6 : 'a . 'a -> unit =
  fun a -> let _ = T6imm a in ();;
[%%expect.error {|
Line 2, characters 2-32:
2 |   fun a -> let _ = T6imm a in ();;
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This definition has type "'b -> unit" which is less general than
         "'a. 'a -> unit"
       The layout of 'a is value
         because it is or unifies with an unannotated universal variable.
       But the layout of 'a must be a sublayout of value non_pointer
         because of the definition of t6_imm at line 1, characters 0-42.
       Note: The layout of immediate is value non_pointer.
|}];;

let o6 = object
  method ignore_imm6 : 'a . 'a -> unit =
    fun a -> let _ = T6imm a in ()
end;;
[%%expect.error {|
Line 3, characters 4-34:
3 |     fun a -> let _ = T6imm a in ()
        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This method has type "'b -> unit" which is less general than
         "'a. 'a -> unit"
       The layout of 'a is value
         because it is or unifies with an unannotated universal variable.
       But the layout of 'a must be a sublayout of value non_pointer
         because of the definition of t6_imm at line 1, characters 0-42.
       Note: The layout of immediate is value non_pointer.
|}];;

(* CR layouts v1.5: add more tests here once you can annotate these types with
   jkinds. *)

(****************************************)
(* Test 7: the jkind check in unify_var *)

type ('a : immediate) t7 = Foo7 of 'a

type t7' = (int * int) t7;;
[%%expect.error {|
Line 3, characters 12-21:
3 | type t7' = (int * int) t7;;
                ^^^^^^^^^
Error: This type "int * int" should be an instance of type "('a : immediate)"
       The layout of int * int is value non_float
         because it's a tuple type.
       But the layout of int * int must be a sublayout of value non_pointer
         because of the definition of t7 at line 1, characters 0-37.
       Note: The layout of immediate is value non_pointer.
       Note: The kinds mutable_data, immutable_data, and sync_data have
       the layout value non_float.
|}]
[%%expect.type {|
type ('a : immediate) t7 = Foo7 of 'a
|}]

(**********************************************************)
(* Test 8: Polymorphic variants take value args (for now) *)

(* CR layouts v5: Bring over void versions of these tests. *)

module M8_1f = struct
  type foo1 = [ `Foo1 of int | `Baz1 of t_float64 | `Bar1 of string ];;
end
[%%expect.error {|
Line 2, characters 40-49:
2 |   type foo1 = [ `Foo1 of int | `Baz1 of t_float64 | `Bar1 of string ];;
                                            ^^^^^^^^^
Error: Polymorphic variant constructor argument types must have layout value.
       The layout of "t_float64" is float64
         because of the definition of t_float64 at line 6, characters 0-24.
       But the layout of "t_float64" must be a value layout
         because it's the type of the field of a polymorphic variant.
|}];;

module M8_2f = struct
  let foo x =
    match x with
    | `Baz 42 -> Stdlib_upstream_compatible.Float_u.of_float 3.14
    | `Bar v -> v
    | `Bas i -> Stdlib_upstream_compatible.Float_u.of_float 3.14
end;;
[%%expect.error {|
Line 5, characters 16-17:
5 |     | `Bar v -> v
                    ^
Error: The value "v" has type "('a : value_or_null)"
       but an expression was expected of type
         "Stdlib_upstream_compatible.Float_u.t" = "float#"
       The layout of Stdlib_upstream_compatible.Float_u.t is float64.
       But the layout of Stdlib_upstream_compatible.Float_u.t must be
         a value layout
         because it's the type of the field of a polymorphic variant.
|}];;

module M8_3f = struct
  type 'a t = [ `Foo of 'a | `Baz of int ]

  type bad = t_float64 t
end;;
[%%expect.error {|
Line 4, characters 13-22:
4 |   type bad = t_float64 t
                 ^^^^^^^^^
Error: This type "t_float64" should be an instance of type "('a : value)"
       The layout of t_float64 is float64
         because of the definition of t_float64 at line 6, characters 0-24.
       But the layout of t_float64 must be a value layout
         because of the definition of t at line 2, characters 2-42.
|}];;

module M8_4f = struct
  type 'a t = [ `Foo of 'a | `Baz of int ] constraint 'a = t_float64
end;;
[%%expect.error {|
Line 2, characters 54-68:
2 |   type 'a t = [ `Foo of 'a | `Baz of int ] constraint 'a = t_float64
                                                          ^^^^^^^^^^^^^^
Error: The type constraints are not consistent.
       Type "('a : value)" is not compatible with type "t_float64"
       The layout of t_float64 is float64
         because of the definition of t_float64 at line 6, characters 0-24.
       But the layout of t_float64 must be a value layout
         because it instantiates an unannotated type parameter of t,
         chosen to have layout value.
|}];;

module type S8_5f = sig
  val x : [`A of t_float64]
end;;
[%%expect.error {|
Line 2, characters 17-26:
2 |   val x : [`A of t_float64]
                     ^^^^^^^^^
Error: Polymorphic variant constructor argument types must have layout value.
       The layout of "t_float64" is float64
         because of the definition of t_float64 at line 6, characters 0-24.
       But the layout of "t_float64" must be a value layout
         because it's the type of the field of a polymorphic variant.
|}]

(***************************************)
(* Test 9: Tuples work with non-values *)

(* CR layouts v5: bring over void tests. *)
module M9_1f = struct
  type foo1 = int * t_float64 * [ `Foo1 of int | `Bar1 of string ];;
end
[%%expect.type {|
module M9_1f :
  sig type foo1 = int * t_float64 * [ `Bar1 of string | `Foo1 of int ] end
|}];;

module M9_2f = struct
  type result = V of (string * t_float64) | I of int
end;;
[%%expect.type {|
module M9_2f : sig type result = V of (string * t_float64) | I of int end
|}];;

module M9_4f = struct
  let f_id (x : float#) = x

  let foo x =
    match x with
    | (a, _) -> f_id a
end;;
[%%expect.type {|
module M9_4f :
  sig val f_id : float# -> float# val foo : float# * 'a -> float# end
|}];;

module M9_5f = struct
  type 'a t = (int * 'a)

  type bad = t_float64 t
end;;
[%%expect.error {|
Line 4, characters 13-22:
4 |   type bad = t_float64 t
                 ^^^^^^^^^
Error: This type "t_float64" should be an instance of type "('a : value)"
       The layout of t_float64 is float64
         because of the definition of t_float64 at line 6, characters 0-24.
       But the layout of t_float64 must be a value layout
         because of the definition of t at line 2, characters 2-24.
|}];;

module M9_6f = struct
  type 'a t = int * 'a constraint 'a = t_float64
end;;
[%%expect.type {|
module M9_6f : sig type 'a t = int * 'a constraint 'a = t_float64 end
|}];;

module type S9_7f = sig
  val x : int * t_float64
end;;
[%%expect.type {|
module type S9_7f = sig val x : int * t_float64 end
|}];;

(*************************************************)
(* Test 10: jkinds are checked by "more general" *)

(* This hits the first linktype in moregen (no expansion required to see it's a
   var) *)
module M10_1 : sig
  val x : string
end = struct
  type ('a : immediate) t = 'a

  let f : 'a t -> 'a = fun x -> x

  let x = f (assert false)
end;;
[%%expect.error {|
Lines 3-9, characters 6-3:
3 | ......struct
4 |   type ('a : immediate) t = 'a
5 |
6 |   let f : 'a t -> 'a = fun x -> x
7 |
8 |   let x = f (assert false)
9 | end..
Error: Signature mismatch:
       Modules do not match:
         sig
           type ('a : immediate) t = 'a
           val f : ('a : immediate). 'a t -> 'a
           val x : ('a : immediate). 'a
         end
       is not included in
         sig val x : string end
       Values do not match:
         val x : ('a : immediate). 'a
       is not included in
         val x : string
       The type "('a : immediate)" is not compatible with the type "string"
       The layout of string is value non_float
         because it is the primitive type string.
       But the layout of string must be a sublayout of value non_pointer
         because of the definition of x at line 8, characters 10-26.
       Note: The layout of immediate is value non_pointer.
       Note: The kinds mutable_data, immutable_data, and sync_data have
       the layout value non_float.
|}];;

(* This hits the second linktype in moregen (requires expansion to see it's a
   var) *)
module M10_2 : sig
  val x : string
end = struct
  type ('a : immediate) t = 'a

  let f (x : 'a t) : 'a t = x

  let x = f (assert false)
end;;
[%%expect.error {|
Lines 3-9, characters 6-3:
3 | ......struct
4 |   type ('a : immediate) t = 'a
5 |
6 |   let f (x : 'a t) : 'a t = x
7 |
8 |   let x = f (assert false)
9 | end..
Error: Signature mismatch:
       Modules do not match:
         sig
           type ('a : immediate) t = 'a
           val f : ('a : immediate). 'a t -> 'a t
           val x : ('a : immediate). 'a t
         end
       is not included in
         sig val x : string end
       Values do not match:
         val x : ('a : immediate). 'a t
       is not included in
         val x : string
       The type "'a t" = "('a : immediate)" is not compatible with the type
         "string"
       The layout of string is value non_float
         because it is the primitive type string.
       But the layout of string must be a sublayout of value non_pointer
         because of the definition of x at line 8, characters 10-26.
       Note: The layout of immediate is value non_pointer.
       Note: The kinds mutable_data, immutable_data, and sync_data have
       the layout value non_float.
|}]

(**********************************************************************)
(* Test 11: objects are values.  methods may take/return other sorts. *)

(* CR layouts v5: bring the void versions back here. *)
module M11_1 = struct
  type ('a : void) t = { x : int; v : 'a }

  let f t =
    t.v # baz11
end;;
[%%expect.error {|
Line 5, characters 4-7:
5 |     t.v # baz11
        ^^^
Error: Object types must have layout value.
       The layout of the type of this expression is void
         because of the definition of t at line 2, characters 2-42.
       But the layout of the type of this expression must be a value layout
         because it's the type of an object.
|}]

module M11_1f = struct
  type ('a : float64) t = 'a

  let f (x : 'a t) =
    x # baz11
end;;
[%%expect.error {|
Line 5, characters 4-5:
5 |     x # baz11
        ^
Error: Object types must have layout value.
       The layout of the type of this expression is float64
         because of the definition of t at line 2, characters 2-28.
       But the layout of the type of this expression must be a value layout
         because it's the type of an object.
|}]

module M11_2f = struct
  type ('a : float64) t = 'a
  let f_id (x : 'a t) = x
  let foo x = f_id (x # getfloat)
end;;
[%%expect.error {|
Line 4, characters 19-33:
4 |   let foo x = f_id (x # getfloat)
                       ^^^^^^^^^^^^^^
Error: The method call "x#getfloat" has type "('a : value)"
       but an expression was expected of type "'b t" = "('b : float64)"
       The layout of 'a t is float64
         because of the definition of t at line 2, characters 2-28.
       But the layout of 'a t must be a value layout
         because it's the type of an object field.
|}];;

module M11_3f = struct
  type ('a : float64) t = 'a

  let foo o (x : 'a t) = o # usefloat x
end;;
[%%expect.type {|
module M11_3f :
  sig
    type ('a : float64) t = 'a
    val foo : ('a : float64) 'b. < usefloat : 'a t -> 'b; .. > -> 'a t -> 'b
  end
|}];;

module M11_4f = struct
  val x : < l : t_float64 >
end;;
[%%expect.error {|
Line 2, characters 12-25:
2 |   val x : < l : t_float64 >
                ^^^^^^^^^^^^^
Error: Object field types must have layout value.
       The layout of "t_float64" is float64
         because of the definition of t_float64 at line 6, characters 0-24.
       But the layout of "t_float64" must be a value layout
         because it's the type of an object field.
|}];;

module M11_5f = struct
  type 'a t = < l : 'a s >
  and ('a : float64) s = 'a
end;;
[%%expect.error {|
Line 3, characters 2-27:
3 |   and ('a : float64) s = 'a
      ^^^^^^^^^^^^^^^^^^^^^^^^^
Error:
       The layout of 'a s is float64
         because of the annotation on 'a in the declaration of the type s.
       But the layout of 'a s must be a value layout
         because it's the type of an object field.
|}];;

module M11_6f = struct
  type 'a t = < l : 'a > constraint 'a = t_float64
end;;
[%%expect.error {|
Line 2, characters 36-50:
2 |   type 'a t = < l : 'a > constraint 'a = t_float64
                                        ^^^^^^^^^^^^^^
Error: The type constraints are not consistent.
       Type "('a : value)" is not compatible with type "t_float64"
       The layout of t_float64 is float64
         because of the definition of t_float64 at line 6, characters 0-24.
       But the layout of t_float64 must be a value layout
         because it's the type of an object field.
|}];;

(*******************************************************************)
(* Test 12: class parameters and bound vars must have jkind value *)

(* CR layouts v5: Bring the void versions back here. *)

(* Hits `Pcl_let` *)
module M12_1f = struct
  let f : ('a : float64) . unit -> 'a = fun () -> assert false
  class foo12 u =
    let d = f u in
    object
      val bar = ()
    end;;
end
[%%expect.error {|
Line 4, characters 8-9:
4 |     let d = f u in
            ^
Error: The types of variables bound by a 'let' in a class function
       must have layout value. Instead, d's type has layout float64.
|}];;

(* Hits the Cfk_concrete case of Pcf_val *)
module M12_2f = struct
  let f : ('a : float64) . unit -> 'a = fun () -> assert false
  class foo u =
    object
      val bar = f u
    end
end;;
[%%expect.error {|
Line 5, characters 10-13:
5 |       val bar = f u
              ^^^
Error: Variables bound in a class must have layout value.
       The layout of bar is float64
         because of the definition of f at line 2, characters 6-7.
       But the layout of bar must be a value layout
         because it's the type of a class field.
|}];;

(* Hits the Cfk_virtual case of Pcf_val *)
module M12_3f = struct
  class virtual foo =
    object
      val virtual bar : t_float64
    end
end;;
[%%expect.error {|
Line 4, characters 18-21:
4 |       val virtual bar : t_float64
                      ^^^
Error: Variables bound in a class must have layout value.
       The layout of bar is float64
         because of the definition of t_float64 at line 6, characters 0-24.
       But the layout of bar must be a value layout
         because it's the type of a class field.
|}];;

module M12_4f = struct
  type ('a : float64) t

  class virtual ['a] foo =
    object
      val virtual baz : 'a t
    end
end
[%%expect.error {|
Line 6, characters 24-26:
6 |       val virtual baz : 'a t
                            ^^
Error: This type "('a : value)" should be an instance of type "('b : float64)"
       The layout of 'a is value
         because it's a type argument to a class constructor.
       But the layout of 'a must overlap with float64
         because of the definition of t at line 2, characters 2-23.
|}];;

module M12_5f = struct
  type ('a : float64) t = 'a

  class ['a] foo =
    object
      method void_id (a : 'a t) : 'a t = a
    end
end;;
[%%expect.error {|
Line 6, characters 26-28:
6 |       method void_id (a : 'a t) : 'a t = a
                              ^^
Error: This type "('a : value)" should be an instance of type "('b : float64)"
       The layout of 'a is value
         because it's a type argument to a class constructor.
       But the layout of 'a must overlap with float64
         because of the definition of t at line 2, characters 2-28.
|}];;

module type S12_6f = sig
  type ('a : float64) t = 'a

  class ['a] foo :
    'a t ->
    object
      method baz : int
    end
end;;
[%%expect.error {|
Line 5, characters 4-6:
5 |     'a t ->
        ^^
Error: This type "('a : value)" should be an instance of type "('b : float64)"
       The layout of 'a is value
         because it's a type argument to a class constructor.
       But the layout of 'a must overlap with float64
         because of the definition of t at line 2, characters 2-28.
|}];;

module type S12_7f = sig
  class foo :
    object
      val baz : t_float64
    end
end;;
[%%expect.error {|
Line 4, characters 6-25:
4 |       val baz : t_float64
          ^^^^^^^^^^^^^^^^^^^
Error: Variables bound in a class must have layout value.
       The layout of baz is float64
         because of the definition of t_float64 at line 6, characters 0-24.
       But the layout of baz must be a value layout
         because it's the type of an instance variable.
|}];;

(*************************************************************************)
(* Test 13: built-in type constructors and support for non-value layouts *)

(* CR layouts v5: Bring the void versions over from basics_alpha *)

(* lazy *)
type t13f = t_float64 Lazy.t;;
[%%expect.error {|
Line 1, characters 12-21:
1 | type t13f = t_float64 Lazy.t;;
                ^^^^^^^^^
Error: This type "t_float64" should be an instance of type "('a : value)"
       The layout of t_float64 is float64
         because of the definition of t_float64 at line 6, characters 0-24.
       But the layout of t_float64 must be a value layout
         because the type argument of Lazy.t has this layout.
|}];;

let x13f (v : t_float64) = lazy v;;
[%%expect.error {|
Line 1, characters 32-33:
1 | let x13f (v : t_float64) = lazy v;;
                                    ^
Error: The value "v" has type "t_float64" but an expression was expected of type
         "('a : value)"
       The layout of t_float64 is float64
         because of the definition of t_float64 at line 6, characters 0-24.
       But the layout of t_float64 must be a value layout
         because it's the type of a lazy expression.
|}];;

let f_id (x : t_float64) = x
let x13f v =
  match v with
  | lazy v -> f_id v
[%%expect.error {|
Line 4, characters 19-20:
4 |   | lazy v -> f_id v
                       ^
Error: The value "v" has type "('a : value)"
       but an expression was expected of type "t_float64"
       The layout of t_float64 is float64
         because of the definition of t_float64 at line 6, characters 0-24.
       But the layout of t_float64 must be a value layout
         because it's the type of a lazy expression.
|}]
[%%expect.type {|
val f_id : t_float64 -> t_float64
|}];;

(* option *)
type t13f = t_float64 option;;
[%%expect.type {|
type t13f = t_float64 option
|}];;

let x13f (v : t_float64) = Some v;;
[%%expect.type {|
val x13f : t_float64 -> t_float64 option
|}];;

let x13f v =
  match v with
  | Some v -> f_id v
  | None -> assert false
[%%expect.type {|
val x13f : t_float64 option -> t_float64
|}];;

(* list *)
type t13f = t_float64 list;;
[%%expect.type {|
type t13f = t_float64 list
|}];;

let x13 (v : t_float64) = [v];;
[%%expect.type {|
val x13 : t_float64 -> t_float64 list
|}];;

let x13 v =
  match v with
  | [v] -> f_id v
  | _ -> assert false
[%%expect.type {|
val x13 : t_float64 list -> t_float64
|}];;

(* array *)
type t13f = t_float64 array;;
[%%expect.type {|
type t13f = t_float64 array
|}];;

let x13f (v : t_float64) = [| v |];;
[%%expect.type {|
val x13f : t_float64 -> t_float64 array
|}];;

let x13f v =
  match v with
  | [| v |] -> f_id v
  | _ -> assert false
[%%expect.type {|
val x13f : t_float64 array -> t_float64
|}];;

(****************************************************************************)
(* Test 14: Examples motivating the trick with the manifest in [enter_type] *)

type t14 = foo14 list
and foo14 = string;;
[%%expect.type {|
type t14 = foo14 list
and foo14 = string
|}];;

(* CR layouts v5: Bring back void version from basics_alpha. *)

(* Needed for testing because [list] now takes an [any] parameter *)
type ('a : value_or_null) value_list = 'a list

type t14 = foo14 value_list
and foo14 = t_float64;;
[%%expect.error {|
Line 4, characters 0-21:
4 | and foo14 = t_float64;;
    ^^^^^^^^^^^^^^^^^^^^^
Error:
       The layout of foo14 is float64
         because of the definition of t_float64 at line 6, characters 0-24.
       But the layout of foo14 must be a value layout
         because of the definition of value_list at line 1, characters 0-46.
|}]
[%%expect.type {|
type ('a : value_or_null) value_list = 'a list
|}];;

(****************************************************)
(* Test 15: Type aliases need not have jkind value *)

(* CR layouts v5: Bring back void version from basics_alpha. *)

type ('a : float64) t15
type ('a, 'b) foo15 = ('a as 'b) t15 -> 'b t15;;
[%%expect.type {|
type ('a : float64) t15
type ('a : float64, 'b) foo15 = 'a t15 -> 'a t15 constraint 'b = 'a
|}]


(********************************************************)
(* Test 16: seperability: [msig_of_external_type] logic *)

(* CR layouts v5: This test moved to [basics_alpha.ml] as it needs a non-value
   sort in a variant.  Bring back here when we have one. *)

type 'a t_void_16 : void;;
[%%expect.type {|
type 'a t_void_16 : void
|}];;

(**************************************************************************)
(* Test 17: incremental jkind checking of @@unboxed types - see comment on
   [constrain_type_jkind]. *)

type 'a t17 = 'a list
type s17 = { lbl : s17 t17 } [@@unboxed];;
[%%expect.type {|
type 'a t17 = 'a list
type s17 = { lbl : s17 t17; } [@@unboxed]
|}];;

(*****************************************)
(* Test 18: expansion in [check_univars] *)
(* This test isn't really jkinds-specific, but it checks that the jkind checks
   we've added in [Typecore.check_univars] don't choke when expansion is needed
   to see a variable *)
type 'a t18 = 'a

let id18 (x : 'a t18) = x

let f18 : 'a . 'a -> 'a = fun x -> id18 x;;
[%%expect.type {|
type 'a t18 = 'a
val id18 : 'a t18 -> 'a t18
val f18 : 'a -> 'a
|}];;

(********************************)
(* Test 19: non-value coercions *)

(* CR layouts v5: bring void version here from layouts_alpha *)

let f19f () =
  let x : t_float64 = assert false in
  let _y = (x :> t_float64) in
  ();;
[%%expect.type {|
val f19f : unit -> unit
|}];;

(********************************************)
(* Test 20: Non-value bodies for let module *)

(* CR layouts v5: bring void version here from layouts_alpha *)

let f20f () =
  let x : t_float64 = assert false in
  let _y =
    let module M = struct end in
    x
  in
  ();;
[%%expect.type {|
val f20f : unit -> unit
|}];;

(**********************************)
(* Test 21: Non-value unpack body *)
module type M21 = sig end

(* CR layouts v5: bring void version here from layouts_alpha *)

let f21f () =
  let x : t_float64 = assert false in
  let _y =
    let (module M) = (module struct end : M21) in
    x
  in
  ();;
[%%expect.type {|
module type M21 = sig end
val f21f : unit -> unit
|}];;

(***************************************************************)
(* Test 22: approx_type catch-all can't be restricted to value *)

(* CR layouts v5: bring void version here from layouts_alpha *)

type ('a : float64) t22f = 'a

let f () =
  let rec g x : _ t22f = g x in
  g (assert false);;
[%%expect.type {|
type ('a : float64) t22f = 'a
val f : ('a : float64). unit -> 'a t22f t22f
|}];;


(********************************************************************)
(* Test 23: checking the error message from impossible GADT matches *)

(* CR layouts v5: bring void version here from layouts_alpha *)

type (_ : any, _ : any) eq = Refl : ('a : any). ('a, 'a) eq

module Mf : sig
  type t_float64 : float64
  type t_imm : immediate
end = struct
  type t_float64 : float64
  type t_imm : immediate
end
(* these are abstract, so the only trouble with unifying them in a GADT
   match is around their layouts *)

let f (x : (Mf.t_float64, Mf.t_imm) eq) =
  match x with
  | Refl -> ()
[%%expect.error {|
Line 15, characters 4-8:
15 |   | Refl -> ()
         ^^^^
Error: This pattern matches values of type "(Mf.t_float64, Mf.t_float64) eq"
       but a pattern was expected which matches values of type
         "(Mf.t_float64, Mf.t_imm) eq"
       The layout of Mf.t_float64 is float64
         because of the definition of t_float64 at line 4, characters 2-26.
       But the layout of Mf.t_float64 must be a value layout
         because of the definition of t_imm at line 5, characters 2-24.
|}]
[%%expect.type {|
type (_ : any, _ : any) eq = Refl : ('a : any). ('a, 'a) eq
module Mf : sig type t_float64 : float64 type t_imm : immediate end
|}]

(*****************************************************)
(* Test 24: Polymorphic parameter with exotic layout *)

(* CR layouts v5: bring void version here from layouts_alpha *)
type 'a t2_float : float64

let f (x : 'a. 'a t2_float) = x
[%%expect.type {|
type 'a t2_float : float64
val f : ('a. 'a t2_float) -> 'b t2_float
|}]

(**************************************************)
(* Test 25: Optional parameter with exotic layout *)

(* CR layouts v5: bring void version here from layouts_alpha *)

let f : ?x:t_float64 -> unit -> unit = fun ?x () -> ignore x
[%%expect.type {|
val f : ?x:t_float64 -> unit -> unit
|}]

let f (g : ?x:t_float64 -> unit) = g
[%%expect.type {|
val f : (?x:t_float64 -> unit) -> ?x:t_float64 -> unit
|}]

let f ?x:(y : t_float64 option) () = ignore y
[%%expect.type {|
val f : ?x:t_float64 -> unit -> unit
|}]

let f (x : t_float64) =
  let _g ?(x2 = x) () = () in
  ()
[%%expect.type {|
val f : t_float64 -> unit
|}]

(* Payloads of kind [any] are also allowed in optional argument types; what
   requires a representable layout is passing a value with [~] (which must
   build a [Some]) or supplying a default (which must take one apart). Those
   are checked at each call site or definition rather than restricting the
   type. *)

let f_any : ?x:t_any -> unit -> unit = fun ?x () -> ignore x
[%%expect.type {|
val f_any : ?x:t_any -> unit -> unit
|}]

let higher_order (g : ?x:t_any -> unit) = g
[%%expect.type {|
val higher_order : (?x:t_any -> unit) -> ?x:t_any -> unit
|}]

(* This one used to reach a fatal error in [type_option_some] via the
   unchecked [val] declaration. *)

module type S_any = sig
  val f : ?x:t_any -> unit -> unit
end
[%%expect.type {|
module type S_any = sig val f : ?x:t_any -> unit -> unit end
|}]

let infer ?x () = (x : t_any option)
[%%expect.type {|
val infer : ?x:t_any -> unit -> t_any option
|}]

let f_univ : ('a : any). ?x:'a -> unit -> unit = fun ?x () -> ignore x
[%%expect.type {|
val f_univ : ('a : any). ?x:'a -> unit -> unit
|}]

(* Calls that never construct or deconstruct the [Some] are fine... *)

let call_omitted () = f_any ()
[%%expect.type {|
val call_omitted : unit -> unit
|}]

let call_passthrough (o : t_any option) = f_any ?x:o ()
[%%expect.type {|
val call_passthrough : t_any option -> unit
|}]

let apply_thunk (h : unit -> unit) = h ()
let call_eliminated () = apply_thunk f_any
[%%expect.type {|
val apply_thunk : (unit -> unit) -> unit
val call_eliminated : unit -> unit
|}]

(* ...but passing a value must build a [Some], so it needs the payload to be
   representable, just like passing any other function argument. *)

let call_value () = f_any ~x:(assert false) ()
[%%expect.error {|
Line 1, characters 29-43:
1 | let call_value () = f_any ~x:(assert false) ()
                                 ^^^^^^^^^^^^^^
Error: Function arguments and returns must be representable.
       The layout of t_any is any
         because of the definition of t_any at line 7, characters 0-18.
       But the layout of t_any must be representable
         because we must know concretely how to pass a function argument.
|}]

let call_some () = f_any ?x:(Some (assert false)) ()
[%%expect.error {|
Line 1, characters 34-48:
1 | let call_some () = f_any ?x:(Some (assert false)) ()
                                      ^^^^^^^^^^^^^^
Error: Constructor arguments must be representable.
       The layout of t_any is any
         because of the definition of t_any at line 7, characters 0-18.
       But the layout of t_any must be representable
         because it's the type of a constructor argument being assigned a value.
|}]

(* Likewise, a default must take the [Some] apart. *)

let default_ascribed : ?x:t_any -> unit -> unit = fun ?(x = assert false) () -> ()
[%%expect.error {|
Line 1, characters 56-57:
1 | let default_ascribed : ?x:t_any -> unit -> unit = fun ?(x = assert false) () -> ()
                                                            ^
Error: Optional arguments with defaults must be representable.
       The layout of t_any is any
         because of the definition of t_any at line 7, characters 0-18.
       But the layout of t_any must be representable
         because it's the type of an optional argument default.
|}]

let default_annotated ?(x : t_any = assert false) () = ()
[%%expect.error {|
Line 1, characters 36-48:
1 | let default_annotated ?(x : t_any = assert false) () = ()
                                        ^^^^^^^^^^^^
Error: This expression has type "t_any" but an expression was expected of type
         "('a : '_representable_layout_6)"
       The layout of t_any is any
         because of the definition of t_any at line 7, characters 0-18.
       But the layout of t_any must be representable
         because it's the type of an optional argument default.
|}]

(*********************************************************)
(* Test 26: Inferring an application to an exotic layout *)

(* CR layouts v5: bring void version here from layouts_alpha *)

let g f (x : t_float64) : t_float64 = f x
[%%expect.type {|
val g : (t_float64 -> t_float64) -> t_float64 -> t_float64
|}]

(******************************************)
(* Test 27: Exotic layouts in approx_type *)

(* CR layouts v5: bring void version here from layouts_alpha *)

let rec f : _ -> _ = fun (x : t_float64) -> x
[%%expect.type {|
val f : t_float64 -> t_float64
|}]

(************************************)
(* Test 28: Exotic layouts in letop *)

(* CR layouts v5: bring void version here from layouts_alpha *)

(* 28.1: non-value letop arg *)
let ( let* ) (x : t_float64) f = ()

let q () =
  let* x = assert false in
  ()
[%%expect.type {|
val ( let* ) : t_float64 -> 'a -> unit
val q : unit -> unit
|}]

(* 28.2: non-value letop binder arg without and *)
let ( let* ) x (f : t_float64 -> _) = ()

let q () =
  let* x = assert false in
  ()
[%%expect.type {|
val ( let* ) : 'a ('b : any). 'a -> (t_float64 -> 'b) -> unit
val q : unit -> unit
|}]

(* 28.3: non-value letop binder result *)
let ( let* ) x (f : _ -> t_float64) = ()

let q () =
  let* x = assert false in
  assert false
[%%expect.type {|
val ( let* ) : 'a ('b : any). 'a -> ('b -> t_float64) -> unit
val q : unit -> unit
|}]

(* 28.4: non-value letop result *)
let ( let* ) x f : t_float64 = assert false

let q () =
  let* x = 5 in
  ()
[%%expect.type {|
val ( let* ) : 'a -> 'b -> t_float64
val q : unit -> t_float64
|}]

(* 28.5: non-value andop second arg *)
let ( let* ) x f = ()
let ( and* ) x1 (x2 : t_float64) = ()
let q () =
    let* x = 5
    and* y = assert false
    in
    ()
[%%expect.type {|
val ( let* ) : 'a -> 'b -> unit
val ( and* ) : 'a -> t_float64 -> unit
val q : unit -> unit
|}]

(* 28.6: non-value andop first arg *)
let ( let* ) x f = ()
let ( and* ) (x1 : t_float64) x2 = ()
let q () =
    let* x = assert false
    and* y = 5
    in
    ()
[%%expect.type {|
val ( let* ) : 'a -> 'b -> unit
val ( and* ) : t_float64 -> 'a -> unit
val q : unit -> unit
|}]

(* 28.7: non-value andop result *)
let ( let* ) (x : (_ : float64))  f = ()
let ( and* ) x1 x2 : t_float64 = assert false
let q () =
    let* x = 5
    and* y = 5
    in
    ()
[%%expect.type {|
val ( let* ) : ('a : float64) 'b. 'a -> 'b -> unit
val ( and* ) : 'a -> 'b -> t_float64
val q : unit -> unit
|}]

(* 28.8: non-value letop binder arg with and *)
let ( let* ) x f = ()
let ( and* ) x1 x2 = assert false
let q () =
    let* x : t_float64 = assert false
    and* y = 5
    in
    ()
[%%expect.type {|
val ( let* ) : 'a -> 'b -> unit
val ( and* ) : 'a -> 'b -> 'c
val q : unit -> unit
|}]

(*******************************************)
(* Test 29: [external]s default to [value] *)

(* CR layouts v5: bring void version here from layouts_alpha *)

external eq : 'a -> 'a -> bool = "%equal"
let mk_float64 () : t_float64 = assert false
let x () = eq (mk_float64 ()) (mk_float64 ())
[%%expect.error {|
Line 3, characters 14-29:
3 | let x () = eq (mk_float64 ()) (mk_float64 ())
                  ^^^^^^^^^^^^^^^
Error: This expression has type "t_float64"
       but an expression was expected of type "('a : value)"
       The layout of t_float64 is float64
         because of the definition of t_float64 at line 6, characters 0-24.
       But the layout of t_float64 must be a value layout
         because of the definition of eq at line 1, characters 0-41.
|}]
[%%expect.type {|
external eq : 'a -> 'a -> bool = "%equal"
val mk_float64 : unit -> t_float64
|}]

(**************************************)
(* Test 30: [val]s default to [value] *)

(* CR layouts v5: bring void version here from layouts_alpha *)

module M : sig
  val f : 'a -> 'a
end = struct
  let f x = x
end

let g (x : t_float64) = M.f x
[%%expect.error {|
Line 7, characters 28-29:
7 | let g (x : t_float64) = M.f x
                                ^
Error: The value "x" has type "t_float64" but an expression was expected of type
         "('a : value)"
       The layout of t_float64 is float64
         because of the definition of t_float64 at line 6, characters 0-24.
       But the layout of t_float64 must be a value layout
         because of the definition of f at line 2, characters 2-18.
|}]
[%%expect.type {|
module M : sig val f : 'a -> 'a end
|}]

(**************************************************)
(* Test 31: checking that #poly_var patterns work *)

(* CR layouts v5: bring void version here from layouts_alpha *)

type ('a : float64) poly_var = [`A of int * 'a | `B]

let f #poly_var = "hello"
[%%expect.type {|
type ('a : float64) poly_var = [ `A of int * 'a | `B ]
val f : [< 'a poly_var ] -> string
|}]

(*********************************************************)
(* Test 32: Polymorphic variant constructors take values *)

(* CR layouts v5: bring void version here from layouts_alpha *)

let f _ = `Mk (assert false : t_float64)
[%%expect.error {|
Line 1, characters 14-40:
1 | let f _ = `Mk (assert false : t_float64)
                  ^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This expression has type "t_float64"
       but an expression was expected of type "('a : value_or_null)"
       The layout of t_float64 is float64
         because of the definition of t_float64 at line 6, characters 0-24.
       But the layout of t_float64 must be a value layout
         because it's the type of the field of a polymorphic variant.
|}]

(****************************************************)
(* Test 33: Externals must have representable types *)

external foo33 : t_any = "foo33";;
[%%expect.error {|
Line 1, characters 17-22:
1 | external foo33 : t_any = "foo33";;
                     ^^^^^
Error: Types in an external must have a representable layout.
       The layout of t_any is any
         because of the definition of t_any at line 7, characters 0-18.
       But the layout of t_any must be representable
         because it's the type of the result of an external declaration.
|}]

external foo44 : ('a : any). 'a -> unit = "foo44";;
[%%expect.error {|
Line 1, characters 29-31:
1 | external foo44 : ('a : any). 'a -> unit = "foo44";;
                                 ^^
Error: Types in an external must have a representable layout.
       The layout of 'a is any
         because of the annotation on the universal variable 'a.
       But the layout of 'a must be representable
         because it's the type of an argument in an external declaration.
|}]

external foo55 : ('a : any). unit -> 'a = "foo55";;
[%%expect.error {|
Line 1, characters 37-39:
1 | external foo55 : ('a : any). unit -> 'a = "foo55";;
                                         ^^
Error: Types in an external must have a representable layout.
       The layout of 'a is any
         because of the annotation on the universal variable 'a.
       But the layout of 'a must be representable
         because it's the type of the result of an external declaration.
|}]

(****************************************************)
(* Test 34: Layout clash in polymorphic record type *)

type ('a : immediate) t2_imm

type s = { f : ('a : value) . 'a -> 'a u }
and 'a u = 'a t2_imm
[%%expect.error {|
Line 3, characters 15-40:
3 | type s = { f : ('a : value) . 'a -> 'a u }
                   ^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Layout mismatch in final type declaration consistency check.
       This is most often caused by the fact that type inference is not
       clever enough to propagate layouts through variables in different
       declarations. It is also not clever enough to produce a good error
       message, so we'll say this instead:
         The layout of 'a is value
           because of the annotation on the universal variable 'a.
         But the layout of 'a must be a sublayout of value non_pointer
           because of the definition of t2_imm at line 1, characters 0-28.
         Note: The layout of immediate is value non_pointer.
       A good next step is to add a layout annotation on a parameter to
       the declaration where this error is reported.
|}]
[%%expect.type {|
type ('a : immediate) t2_imm
|}]

(****************************************************)
(* Test 35: check bad layout error in filter_arrow *)

type ('a : immediate) t35 = 'a
let f35 : 'a t35 = fun () -> ()
[%%expect.error {|
Line 2, characters 19-31:
2 | let f35 : 'a t35 = fun () -> ()
                       ^^^^^^^^^^^^
Error:
       The layout of 'a -> 'b is value non_float
         because it's a function type.
       But the layout of 'a -> 'b must be a sublayout of value non_pointer
         because of the definition of t35 at line 1, characters 0-30.
       Note: The layout of immediate is value non_pointer.
       Note: The kinds mutable_data, immutable_data, and sync_data have
       the layout value non_float.
|}]
[%%expect.type {|
type ('a : immediate) t35 = 'a
|}]

(**************************************************)
(* Test 36: Disallow non-representable statements *)

let () = (assert false : t_any); ()
[%%expect.warn {|
Line 1, characters 9-31:
1 | let () = (assert false : t_any); ()
             ^^^^^^^^^^^^^^^^^^^^^^
Warning 10 [non-unit-statement]: this expression should have type unit.
|}]
[%%expect.error {|
Line 1, characters 10-22:
1 | let () = (assert false : t_any); ()
              ^^^^^^^^^^^^
Error: This expression has type "t_any" but an expression was expected of type
         "('a : '_representable_layout_7)"
       because it is in the left-hand side of a sequence
       The layout of t_any is any
         because of the definition of t_any at line 7, characters 0-18.
       But the layout of t_any must be representable
         because it's the type of a statement.
|}]

let () = while false do (assert false : t_any); done
[%%expect.warn {|
Line 1, characters 24-46:
1 | let () = while false do (assert false : t_any); done
                            ^^^^^^^^^^^^^^^^^^^^^^
Warning 10 [non-unit-statement]: this expression should have type unit.
|}]
[%%expect.error {|
Line 1, characters 25-37:
1 | let () = while false do (assert false : t_any); done
                             ^^^^^^^^^^^^
Error: This expression has type "t_any" but an expression was expected of type
         "('a : '_representable_layout_8)"
       because it is in the body of a while-loop
       The layout of t_any is any
         because of the definition of t_any at line 7, characters 0-18.
       But the layout of t_any must be representable
         because it's the type of a statement.
|}]

let () = for i = 0 to 0 do (assert false : t_any); done
[%%expect.warn {|
Line 1, characters 27-49:
1 | let () = for i = 0 to 0 do (assert false : t_any); done
                               ^^^^^^^^^^^^^^^^^^^^^^
Warning 10 [non-unit-statement]: this expression should have type unit.
|}]
[%%expect.error {|
Line 1, characters 28-40:
1 | let () = for i = 0 to 0 do (assert false : t_any); done
                                ^^^^^^^^^^^^
Error: This expression has type "t_any" but an expression was expected of type
         "('a : '_representable_layout_9)"
       because it is in the body of a for-loop
       The layout of t_any is any
         because of the definition of t_any at line 7, characters 0-18.
       But the layout of t_any must be representable
         because it's the type of a statement.
|}]

(******************************************************)
(* Test 37: Ensure signature inclusion checks layouts *)

module M1 : sig
  val f : ('a : any). 'a -> 'a
end = struct
  let f x = x
end
[%%expect.error {|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   let f x = x
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig val f : 'a -> 'a end
       is not included in
         sig val f : ('a : any). 'a -> 'a end
       Values do not match:
         val f : 'a -> 'a
       is not included in
         val f : ('a : any). 'a -> 'a
       The type "'a -> 'a" is not compatible with the type "'b -> 'b"
       The layout of 'a is any
         because of the definition of f at line 2, characters 2-30.
       But the layout of 'a must be representable
         because of the definition of f at line 4, characters 8-13.
|}]

module M1 : sig
  val f : unit -> 'a -> 'a
end = struct
  let rec f : type (a : any). unit -> a -> a = fun _ -> f ()
end
[%%expect.type {|
module M1 : sig val f : unit -> 'a -> 'a end
|}]

module type S_any = sig
  val f : ('a : any). 'a -> 'a
end

module type S_value = sig
  val f : 'a -> 'a
end

module type S_float64 = sig
  val f : ('a : float64). 'a -> 'a
end
[%%expect.type {|
module type S_any = sig val f : ('a : any). 'a -> 'a end
module type S_value = sig val f : 'a -> 'a end
module type S_float64 = sig val f : ('a : float64). 'a -> 'a end
|}]

module F (X : S_any) : S_value = X
[%%expect.type {|
module F : functor (X : S_any) -> S_value
|}]

module F (X : S_value) : S_any = X
[%%expect.error {|
Line 1, characters 33-34:
1 | module F (X : S_value) : S_any = X
                                     ^
Error: Signature mismatch:
       Modules do not match:
         sig val f : 'a -> 'a end
       is not included in
         S_any
       Values do not match:
         val f : 'a -> 'a
       is not included in
         val f : ('a : any). 'a -> 'a
       The type "'a -> 'a" is not compatible with the type "'b -> 'b"
       The layout of 'a is any
         because of the definition of f at line 2, characters 2-30.
       But the layout of 'a must be a value layout
         because of the definition of f at line 6, characters 2-18.
|}]

module F (X : S_value) : S_float64 = X
[%%expect.error {|
Line 1, characters 37-38:
1 | module F (X : S_value) : S_float64 = X
                                         ^
Error: Signature mismatch:
       Modules do not match:
         sig val f : 'a -> 'a end
       is not included in
         S_float64
       Values do not match:
         val f : 'a -> 'a
       is not included in
         val f : ('a : float64). 'a -> 'a
       The type "'a -> 'a" is not compatible with the type "'b -> 'b"
       The layout of 'a is float64
         because of the definition of f at line 10, characters 2-34.
       But the layout of 'a must be a value layout
         because of the definition of f at line 6, characters 2-18.
|}]

module M2 : sig
  type ('a : any) t = 'a
end = struct
  type ('a : value) t = 'a
end
[%%expect.error {|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   type ('a : value) t = 'a
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig type 'a t = 'a end
       is not included in
         sig type ('a : any) t = 'a end
       Type declarations do not match:
         type 'a t = 'a
       is not included in
         type ('a : any) t = 'a
       The problem is in the kinds of a parameter:
       The layout of 'a is any
         because of the definition of t at line 2, characters 2-24.
       But the layout of 'a must be a value layout
         because of the definition of t at line 4, characters 2-26.
|}]

module M3 : sig
  type ('a : any) t = 'a -> 'a
end = struct
  type 'a t = 'a -> 'a
end
[%%expect.error {|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   type 'a t = 'a -> 'a
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig type 'a t = 'a -> 'a end
       is not included in
         sig type ('a : any) t = 'a -> 'a end
       Type declarations do not match:
         type 'a t = 'a -> 'a
       is not included in
         type ('a : any) t = 'a -> 'a
       The problem is in the kinds of a parameter:
       The layout of 'a is any
         because of the definition of t at line 2, characters 2-30.
       But the layout of 'a must be a value layout
         because of the definition of t at line 4, characters 2-22.
|}]

module M4 : sig
  type t = { f : ('a : any). 'a -> 'a }
end = struct
  type t = { f : 'a. 'a -> 'a }
end
[%%expect.error {|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   type t = { f : 'a. 'a -> 'a }
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig type t = { f : 'a. 'a -> 'a; } end
       is not included in
         sig type t = { f : ('a : any). 'a -> 'a; } end
       Type declarations do not match:
         type t = { f : 'a. 'a -> 'a; }
       is not included in
         type t = { f : ('a : any). 'a -> 'a; }
       Fields do not match:
         "f : 'a. 'a -> 'a;"
       is not the same as:
         "f : ('a : any). 'a -> 'a;"
       The type "'a. 'a -> 'a" is not equal to the type "('a : any). 'a -> 'a"
       Type "'a" is not equal to type "'a0"
|}]

module M5 : sig
  type t = { f : 'a. 'a -> 'a }
end = struct
  type t = { f : ('a : any). 'a -> 'a }
end
[%%expect.error {|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   type t = { f : ('a : any). 'a -> 'a }
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig type t = { f : ('a : any). 'a -> 'a; } end
       is not included in
         sig type t = { f : 'a. 'a -> 'a; } end
       Type declarations do not match:
         type t = { f : ('a : any). 'a -> 'a; }
       is not included in
         type t = { f : 'a. 'a -> 'a; }
       Fields do not match:
         "f : ('a : any). 'a -> 'a;"
       is not the same as:
         "f : 'a. 'a -> 'a;"
       The type "('a : any). 'a -> 'a" is not equal to the type "'a. 'a -> 'a"
       Type "'a" is not equal to type "'a0"
|}]

module M6 : sig
  val f : ('a. 'a -> unit) -> unit
end = struct
  let f (g : ('a : any). 'a -> unit) =
    ignore (g (Stdlib_upstream_compatible.Float_u.of_float 3.14)); ignore (g "hello"); ignore (g 5); ()
end
[%%expect.error {|
Lines 3-6, characters 6-3:
3 | ......struct
4 |   let f (g : ('a : any). 'a -> unit) =
5 |     ignore (g (Stdlib_upstream_compatible.Float_u.of_float 3.14)); ignore (g "hello"); ignore (g 5); ()
6 | end
Error: Signature mismatch:
       Modules do not match:
         sig val f : (('a : any). 'a -> unit) -> unit end
       is not included in
         sig val f : ('a. 'a -> unit) -> unit end
       Values do not match:
         val f : (('a : any). 'a -> unit) -> unit
       is not included in
         val f : ('a. 'a -> unit) -> unit
       The type "(('a : any). 'a -> unit) -> unit"
       is not compatible with the type "('a. 'a -> unit) -> unit"
       Type "'a" is not compatible with type "'a0"
|}]

module M7 : sig
  val f : (('a : any). 'a -> 'a) -> unit
end = struct
  let f (g : 'a. 'a -> 'a) =
    ignore (g "hello"); ()
end
[%%expect.error {|
Lines 3-6, characters 6-3:
3 | ......struct
4 |   let f (g : 'a. 'a -> 'a) =
5 |     ignore (g "hello"); ()
6 | end
Error: Signature mismatch:
       Modules do not match:
         sig val f : ('a. 'a -> 'a) -> unit end
       is not included in
         sig val f : (('a : any). 'a -> 'a) -> unit end
       Values do not match:
         val f : ('a. 'a -> 'a) -> unit
       is not included in
         val f : (('a : any). 'a -> 'a) -> unit
       The type "('a. 'a -> 'a) -> unit" is not compatible with the type
         "(('a : any). 'a -> 'a) -> unit"
       Type "'a" is not compatible with type "'a0"
|}]

module M8 : sig
  type ('a : any) t = K of ('a -> 'a)
end = struct
  type 'a t = K of ('a -> 'a)
end
[%%expect.error {|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   type 'a t = K of ('a -> 'a)
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig type 'a t = K of ('a -> 'a) end
       is not included in
         sig type ('a : any) t = K of ('a -> 'a) end
       Type declarations do not match:
         type 'a t = K of ('a -> 'a)
       is not included in
         type ('a : any) t = K of ('a -> 'a)
       The problem is in the kinds of a parameter:
       The layout of 'a is any
         because of the definition of t at line 2, characters 2-37.
       But the layout of 'a must be a value layout
         because of the definition of t at line 4, characters 2-29.
|}]

module M9 : sig
  type 'a t = K of ('a -> 'a)
end = struct
  type ('a : any) t = K of ('a -> 'a)
end
[%%expect.type {|
module M9 : sig type 'a t = K of ('a -> 'a) end
|}]

(*****************************************************)
(* Test 38: Ensure Univar unification checks layouts *)

let poly : ('a. 'a -> 'a) -> int * bool =
  fun (id : ('a : immediate). 'a -> 'a) -> id 3, id true
[%%expect.error {|
Line 2, characters 7-38:
2 |   fun (id : ('a : immediate). 'a -> 'a) -> id 3, id true
           ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This pattern matches values of type "('a : immediate). 'a -> 'a"
       but a pattern was expected which matches values of type "'a. 'a -> 'a"
       Type "'a" is not compatible with type "'a0"
|}]
(* CR layouts: This one should be fine to accept *)

type ('a : any) foo = 'a
type ('a : any) bar

let f (x : < foo : ('a : float64) . 'a foo bar >)
  : < foo : 'a . 'a foo bar > = x
[%%expect.error {|
Line 5, characters 32-33:
5 |   : < foo : 'a . 'a foo bar > = x
                                    ^
Error: The value "x" has type "< foo : ('a : float64). 'a foo bar >"
       but an expression was expected of type "< foo : 'a. 'a foo bar >"
       Type "'a foo" = "'a" is not compatible with type "'a0 foo" = "'a0"
       The method "foo" has type "('a : float64). 'a foo bar",
       but the expected method type was "'a0. 'a0 foo bar"
|}]
[%%expect.type {|
type ('a : any) foo = 'a
type ('a : any) bar
|}]

(*************************************************************)
(* Test 39: Inference of functions that don't bind arguments *)

let rec f () : 'a -> 'a = f ()
[%%expect.type {|
val f : ('a : any). unit -> 'a -> 'a
|}]

module M = struct
  let rec f () : 'a -> 'a = f ()
end
[%%expect.type {|
module M : sig val f : ('a : any). unit -> 'a -> 'a end
|}]

let rec f () : 'a -> 'a = f ()
let g : ('a : any). unit -> 'a -> 'a = f
[%%expect.type {|
val f : ('a : any). unit -> 'a -> 'a
val g : ('a : any). unit -> 'a -> 'a
|}]

module M : sig
  val f : ('a : any). unit -> 'a -> 'a
end = struct
  let rec f () : 'a -> 'a = f ()
end
[%%expect.type {|
module M : sig val f : ('a : any). unit -> 'a -> 'a end
|}]

let rec f : ('a : any). unit -> 'a -> 'a = fun () -> f ()
[%%expect.type {|
val f : ('a : any). unit -> 'a -> 'a
|}]

(****************************************************************)
(* Test 40: unannotated type parameter defaults to layout value *)

type 'a t40 = 'a
let f40 (x: t_float64): 'a t40 = x
[%%expect.error {|
Line 2, characters 33-34:
2 | let f40 (x: t_float64): 'a t40 = x
                                     ^
Error: The value "x" has type "t_float64" but an expression was expected of type
         "'a t40" = "('a : value)"
       The layout of t_float64 is float64
         because of the definition of t_float64 at line 6, characters 0-24.
       But the layout of t_float64 must be a value layout
         because of the definition of t40 at line 1, characters 0-16.
|}]
[%%expect.type {|
type 'a t40 = 'a
|}]

(**********************************************************************)
(* Test 41: constraints in manifests in mutually recursive typedecls. *)

(* This example must be rejected. *)
type t1 = string t2 as (_ : immediate)
and 'a t2 = 'a
[%%expect.error {|
Line 2, characters 0-14:
2 | and 'a t2 = 'a
    ^^^^^^^^^^^^^^
Error: Layout mismatch in checking consistency of mutually recursive groups.
       This is most often caused by the fact that type inference is not
       clever enough to propagate layouts through variables in different
       declarations. It is also not clever enough to produce a good error
       message, so we'll say this instead:
         The layout of 'a t2 is value
           because it instantiates an unannotated type parameter of t2,
           chosen to have layout value.
         But the layout of 'a t2 must be a sublayout of value non_pointer
           because of the annotation on the wildcard _ at line 1, characters 28-37.
         Note: The layout of immediate is value non_pointer.
       A good next step is to add a layout annotation on a parameter to
       the declaration where this error is reported.
|}]

type t1 = string t2 as (_ : immediate)
and ('a : immediate) t2 = 'a
[%%expect.error {|
Line 1, characters 10-16:
1 | type t1 = string t2 as (_ : immediate)
              ^^^^^^
Error: This type "string" should be an instance of type "('a : immediate)"
       The layout of string is value non_float
         because it is the primitive type string.
       But the layout of string must be a sublayout of value non_pointer
         because of the annotation on 'a in the declaration of the type t2.
       Note: The layout of immediate is value non_pointer.
       Note: The kinds mutable_data, immutable_data, and sync_data have
       the layout value non_float.
|}]

(* This example is unfortunately rejected as a consequence of the fix for the
   above in typedecl. If we ever change that so that the below starts working,
   make sure [t1]'s parameter is immediate! Previously this was allowed and t1's
   parameter was just value (a bug). *)
type 'a t1 = 'a t2 as (_ : immediate)
and 'a t2 = 'a
[%%expect.error {|
Line 2, characters 0-14:
2 | and 'a t2 = 'a
    ^^^^^^^^^^^^^^
Error: Layout mismatch in checking consistency of mutually recursive groups.
       This is most often caused by the fact that type inference is not
       clever enough to propagate layouts through variables in different
       declarations. It is also not clever enough to produce a good error
       message, so we'll say this instead:
         The layout of 'a t2 is value
           because it instantiates an unannotated type parameter of t2,
           chosen to have layout value.
         But the layout of 'a t2 must be a sublayout of value non_pointer
           because of the annotation on the wildcard _ at line 1, characters 27-36.
         Note: The layout of immediate is value non_pointer.
       A good next step is to add a layout annotation on a parameter to
       the declaration where this error is reported.
|}]

type 'a t1 = 'a t2 as (_ : immediate)
and ('a : immediate) t2 = 'a
[%%expect.type {|
type ('a : immediate) t1 = 'a t2
and ('a : immediate) t2 = 'a
|}]

(* This one also unfortunately rejected for the same reason. *)
type t1 = int t2 as (_ : immediate)
and 'a t2 = 'a
[%%expect.error {|
Line 2, characters 0-14:
2 | and 'a t2 = 'a
    ^^^^^^^^^^^^^^
Error: Layout mismatch in checking consistency of mutually recursive groups.
       This is most often caused by the fact that type inference is not
       clever enough to propagate layouts through variables in different
       declarations. It is also not clever enough to produce a good error
       message, so we'll say this instead:
         The layout of 'a t2 is value
           because it instantiates an unannotated type parameter of t2,
           chosen to have layout value.
         But the layout of 'a t2 must be a sublayout of value non_pointer
           because of the annotation on the wildcard _ at line 1, characters 25-34.
         Note: The layout of immediate is value non_pointer.
       A good next step is to add a layout annotation on a parameter to
       the declaration where this error is reported.
|}]

type t1 = int t2 as (_ : immediate)
and ('a : immediate) t2 = 'a
[%%expect.type {|
type t1 = int t2
and ('a : immediate) t2 = 'a
|}]

(**********************************************************************)
(* Test 42: Externals for built-in primitives have some safety checks *)

(* oops the argument/return got swapped *)
external f : float# -> float = "%unbox_float";;
[%%expect.error {|
Line 1, characters 13-28:
1 | external f : float# -> float = "%unbox_float";;
                 ^^^^^^^^^^^^^^^
Error: The primitive [%unbox_float] is used in an invalid declaration.
       The declaration contains argument/return types with the wrong layout.
|}]

(* using the wrong primitive *)
external f : ('a : bits64). 'a -> int64 = "%box_int32";;
[%%expect.error {|
Line 1, characters 13-39:
1 | external f : ('a : bits64). 'a -> int64 = "%box_int32";;
                 ^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The primitive [%box_int32] is used in an invalid declaration.
       The declaration contains argument/return types with the wrong layout.
|}]

(* can't use primitives for jkind conversions *)
external f : float# -> int32_u = "%identity";;
[%%expect.error {|
Line 1, characters 13-30:
1 | external f : float# -> int32_u = "%identity";;
                 ^^^^^^^^^^^^^^^^^
Error: The primitive [%identity] is used in an invalid declaration.
       The declaration contains argument/return types with the wrong layout.
|}]

external f : float# -> int32_u = "%opaque";;
[%%expect.error {|
Line 1, characters 13-30:
1 | external f : float# -> int32_u = "%opaque";;
                 ^^^^^^^^^^^^^^^^^
Error: The primitive [%opaque] is used in an invalid declaration.
       The declaration contains argument/return types with the wrong layout.
|}]

external f : float# -> int32_u = "%obj_magic";;
[%%expect.error {|
Line 1, characters 13-30:
1 | external f : float# -> int32_u = "%obj_magic";;
                 ^^^^^^^^^^^^^^^^^
Error: The primitive [%obj_magic] is used in an invalid declaration.
       The declaration contains argument/return types with the wrong layout.
|}]

(* not smart enough to stop this
   but the middle end should error in this case *)
external f : (float# -> int32_u) -> int32_u -> int32_u = "%apply";;
[%%expect.type {|
external f : (float# -> int32_u) -> int32_u -> int32_u = "%apply"
|}]

external f : float# -> int -> int = "%send";;
[%%expect.error {|
Line 1, characters 13-33:
1 | external f : float# -> int -> int = "%send";;
                 ^^^^^^^^^^^^^^^^^^^^
Error: The primitive [%send] is used in an invalid declaration.
       The declaration contains argument/return types with the wrong layout.
Hint: This was expected to be a value-only primitive. You might've
      misspelled the primitive name.
|}]

external f : int -> int -> float# = "%sendself";;
[%%expect.error {|
Line 1, characters 13-33:
1 | external f : int -> int -> float# = "%sendself";;
                 ^^^^^^^^^^^^^^^^^^^^
Error: The primitive [%sendself] is used in an invalid declaration.
       The declaration contains argument/return types with the wrong layout.
Hint: This was expected to be a value-only primitive. You might've
      misspelled the primitive name.
|}]

external f : int -> float# -> int -> int -> int = "%sendcache";;
[%%expect.error {|
Line 1, characters 13-47:
1 | external f : int -> float# -> int -> int -> int = "%sendcache";;
                 ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The primitive [%sendcache] is used in an invalid declaration.
       The declaration contains argument/return types with the wrong layout.
Hint: This was expected to be a value-only primitive. You might've
      misspelled the primitive name.
|}]

(*********************************************************)
(* Test 43: GADT refinement works on layouts as expected *)

type ('a : any) t_gadt_simple =
  | Float64 : ('a : float64) t_gadt_simple

let f_match_allowed (type a : any) (x : a t_gadt_simple) : int =
  match x with
  | Float64 -> 1;;
[%%expect.type {|
type ('a : any) t_gadt_simple = Float64 : ('a : float64). 'a t_gadt_simple
val f_match_allowed : ('a : any). 'a t_gadt_simple -> int
|}]

let not_magic  (type a : any) (x : a t_gadt_simple) : 'b =
  match x with
  | _ -> .
[%%expect.error {|
Line 3, characters 4-5:
3 |   | _ -> .
        ^
Error: This match case could not be refuted.
       Here is an example of a value that would reach it: "Float64"
|}]

type ('a : any) t =
  | UFloat : float# t
  | Float : float t
  | Int : int t

let make_pi (type a : any) (x : a t) : unit -> a =
  match x with
  | UFloat -> fun () -> #3.14
  | Float -> fun () -> 3.14
  | Int -> fun () -> 3;;
[%%expect.type {|
type ('a : any) t = UFloat : float# t | Float : float t | Int : int t
val make_pi : ('a : any). 'a t -> unit -> 'a
|}]

type ('a : any) repr =
  | Float64 : ('a : float64) repr
  | Value : ('a : value) repr

let lpoly_id (type a : any) (x : a repr) : a -> a =
  match x with
  | Float64 -> fun x -> x
  | Value -> fun x -> x
[%%expect.type {|
type ('a : any) repr = Float64 : ('a : float64). 'a repr | Value : 'a repr
val lpoly_id : ('a : any). 'a repr -> 'a -> 'a
|}]

type 'a s = 'a

module M = struct
  type t : immediate
end

module N = struct
  type ('a,'b) eq =
    | Refl : ('a, 'a) eq

  let f (x : (M.t, 'a s) eq) : int =
    match x with
    | Refl -> 42
end
[%%expect.type {|
type 'a s = 'a
module M : sig type t : immediate end
module N :
  sig
    type ('a, 'b) eq = Refl : ('a, 'a) eq
    val f : (M.t, M.t s) eq -> int
  end
|}]

module N2 = struct
  type ('a, 'b) eq =
    | Refl : ('a, 'a) eq

  let f (x : (M.t, ('a : immediate) s) eq) : int =
    match x with
    | Refl -> 42
end
[%%expect.type {|
module N2 :
  sig
    type ('a, 'b) eq = Refl : ('a, 'a) eq
    val f : (M.t, M.t s) eq -> int
  end
|}]

type ('a : immediate) s_imm = 'a

module N3 = struct
  type ('a, 'b) eq =
    | Refl : ('a, 'a) eq

  let f (x : (M.t, 'a s_imm) eq) : int =
    match x with
    | Refl -> 42
end
[%%expect.type {|
type ('a : immediate) s_imm = 'a
module N3 :
  sig
    type ('a, 'b) eq = Refl : ('a, 'a) eq
    val f : (M.t, M.t s_imm) eq -> int
  end
|}]

module M2 = struct
  type t : value
end

module N4 = struct
  type ('a, 'b) eq =
    | Refl : ('a, 'a) eq

  let f (x : (M2.t, 'a s_imm) eq) : int =
    match x with
    | Refl -> 42
end

(* CR layouts v2.9: This message is rubbish. *)
[%%expect.error {|
Line 11, characters 6-10:
11 |     | Refl -> 42
           ^^^^
Error: This pattern matches values of type "(M2.t, M2.t) eq"
       but a pattern was expected which matches values of type
         "(M2.t, $'a s_imm) eq"
       Type "M2.t" is not compatible with type "$'a s_imm" = "$'a"
       The type constructor "$'a" would escape its scope
|}]
[%%expect.type {|
module M2 : sig type t end
|}]

module N5 = struct
  type ('a : any, 'b : any) eq =
    | Refl : ('a : any). ('a, 'a) eq

  let f (x : (M2.t, ('a : bits64)) eq) : int =
    match x with
    | Refl -> 42
end

(* CR layouts v2.9: This message is rubbish. *)
[%%expect.error {|
Line 7, characters 6-10:
7 |     | Refl -> 42
          ^^^^
Error: This pattern matches values of type "(M2.t, M2.t) eq"
       but a pattern was expected which matches values of type "(M2.t, $'a) eq"
       The type constructor "$'a" would escape its scope
|}]

module M2 = struct
  type 'a t : immediate
end

module N6 = struct
  type ('a,'b) eq =
    | Refl : ('a, 'a) eq

  let f (x : (_ M2.t, 'a s) eq) : int =
    match x with
    | Refl -> 42
end
[%%expect.type {|
module M2 : sig type 'a t : immediate end
module N6 :
  sig
    type ('a, 'b) eq = Refl : ('a, 'a) eq
    val f : ('a M2.t, 'a M2.t s) eq -> int
  end
|}]

type ('a : any) is_value =
  | V : ('a : value) is_value

module A : sig
  type 'a t : any

  val is_value : 'a t is_value
end = struct
  type 'a t = int

  let is_value = V
end

let magic (type a) (x : a A.t is_value) : 'b =
  match x with
  | _ -> .

let not_so_good : 'b = magic A.is_value
[%%expect.error {|
Line 16, characters 4-5:
16 |   | _ -> .
         ^
Error: This match case could not be refuted.
       Here is an example of a value that would reach it: "V"

Line 18, characters 23-28:
18 | let not_so_good : 'b = magic A.is_value
                            ^^^^^
Error: Unbound value "magic"
|}]
[%%expect.type {|
type ('a : any) is_value = V : 'a is_value
module A : sig type 'a t : any val is_value : 'a t is_value end
|}]

type ('a : any) is_value =
  | V : ('a : value) is_value

type t : float64

let refute (x : t is_value) =
  match x with
  | _ -> .
[%%expect.type {|
type ('a : any) is_value = V : 'a is_value
type t : float64
val refute : t is_value -> 'a
|}]

type ('a : any) is_value =
  | V : ('a : value) is_value

type 'a t : float64

let refute (x : 'a t is_value) =
  match x with
  | _ -> .
[%%expect.type {|
type ('a : any) is_value = V : 'a is_value
type 'a t : float64
val refute : 'a t is_value -> 'b
|}]

(***********************************)
(* Test 44: Kind-checking in mcomp *)

type (!'a : any) inj

module type S = sig
  type 'a value : value
  type 'a bits64 : bits64
end

type ('a : any) s = 'a

(* These all have to use polymorphic variants to avoid getting handled
   by special cases in unification: we're trying to trigger the call to
   [mcomp_for] in [unify3_var]. *)
module F (X : S) = struct
  let f1 : ([ `K of 'a X.bits64 inj ], [ `K of 'a X.value inj ]) eq -> _ =
    function _ -> .
  let f2 : ([ `K of 'a X.bits64 inj ], [ `K of (int -> int) inj ]) eq -> _ =
    function _ -> .
  let f3 : ([ `K of 'a X.bits64 inj ], [ `K of ('b : value) inj ]) eq -> _ =
    function _ -> .
  let f4 : ([ `K of ('b : value) inj ], [ `K of 'a X.bits64 inj ]) eq -> _ =
    function _ -> .
  let f5 : ([ `K of 'a X.bits64 s inj ], [ `K of ('b : value) s inj ]) eq -> _ =
    function _ -> .
  let f6 : ([ `K of ('b : value) s inj ], [ `K of 'a X.bits64 s inj ]) eq -> _ =
    function _ -> .
end
[%%expect.type {|
type (!'a : any) inj
module type S = sig type 'a value type 'a bits64 : bits64 end
type ('a : any) s = 'a
module F :
  functor (X : S) ->
    sig
      val f1 : ([ `K of 'a X.bits64 inj ], [ `K of 'a X.value inj ]) eq -> 'b
      val f2 :
        ([ `K of 'a X.bits64 inj ], [ `K of (int -> int) inj ]) eq -> 'b
      val f3 : ([ `K of 'a X.bits64 inj ], [ `K of 'b inj ]) eq -> 'c
      val f4 : ([ `K of 'b inj ], [ `K of 'a X.bits64 inj ]) eq -> 'c
      val f5 : ([ `K of 'a X.bits64 s inj ], [ `K of 'b s inj ]) eq -> 'c
      val f6 : ([ `K of 'b s inj ], [ `K of 'a X.bits64 s inj ]) eq -> 'c
    end
|}]

(* This naturally doesn't work if the type isn't injective *)
type ('a : any) not_inj

module F (X : S) = struct
  let f1 : ([ `K of 'a X.bits64 not_inj ], [ `K of 'a X.value not_inj ]) eq -> _ =
    function _ -> .
end
[%%expect.error {|
Line 5, characters 13-14:
5 |     function _ -> .
                 ^
Error: This match case could not be refuted.
       Here is an example of a value that would reach it: "Refl"
|}]
[%%expect.type {|
type ('a : any) not_inj
|}]

(********************************************************)
(* Test 45: let rec pattern variables have layout value *)

let three =
  let rec x = #3.4 in
  Stdlib_upstream_compatible.Float_u.to_int x
[%%expect.error {|
Line 2, characters 14-18:
2 |   let rec x = #3.4 in
                  ^^^^
Error: This constant has type "float#" but an expression was expected of type
         "('a : value_or_null)"
       The layout of float# is float64
         because it is the unboxed version of the primitive type float.
       But the layout of float# must be a value layout
         because it's the type of the recursive variable x.
|}]

(**********************************************************)
(* Test 46: errors when functions don't have layout value *)

let f (x : ('a : bits64)) = x ()
[%%expect.error {|
Line 1, characters 28-32:
1 | let f (x : ('a : bits64)) = x ()
                                ^^^^
Error: This function application uses an expression with type "'a"
       as a function, but that type has kind "bits64", which cannot
       be the kind of a function.
       (Functions always have kind "value non_float mod aliased immutable".)
|}]

let f (x : ('a : value mod portable)) = x ()
[%%expect.error {|
Line 1, characters 40-44:
1 | let f (x : ('a : value mod portable)) = x ()
                                            ^^^^
Error: This function application uses an expression with type "'a"
       as a function, but that type has kind "value mod portable", which cannot
       be the kind of a function.
       (Functions always have kind "value non_float mod aliased immutable".)
|}]

let f (x : ('a : value)) = x ()
let f (x : ('a : value mod aliased)) = x ()
[%%expect.type {|
val f : (unit -> 'a) -> 'a
val f : (unit -> 'a) -> 'a
|}]

(***************************************)
(* Test 47: Error message on bad label *)

(* reduced from a test case in the wild *)

type ('v : immediate) t

module M : sig
  val f : 'v t -> int -> 'v
end = struct
  let f _ _ = assert false
end

let g t = M.f t ~key:0
[%%expect.error {|
Line 9, characters 10-22:
9 | let g t = M.f t ~key:0
              ^^^^^^^^^^^^
Error: This function application uses an expression with type "'a"
       as a function, but that type has kind "immediate", which cannot
       be the kind of a function.
       (Functions always have kind "value non_float mod aliased immutable".)
       Hint: Perhaps you have over-applied the function or used an incorrect label.
|}]
[%%expect.type {|
type ('v : immediate) t
module M : sig val f : ('v : immediate). 'v t -> int -> 'v end
|}]

let h t = M.f ~key:0 t
[%%expect.error {|
Line 1, characters 10-22:
1 | let h t = M.f ~key:0 t
              ^^^^^^^^^^^^
Error: This function application uses an expression with type "'a"
       as a function, but that type has kind "immediate", which cannot
       be the kind of a function.
       (Functions always have kind "value non_float mod aliased immutable".)
       Hint: Perhaps you have over-applied the function or used an incorrect label.
|}]

(********************************************************************)
(* Test 48: not changing the kinds of existentially bound variables *)

(* this uses products only to avoid the separability restriction *)
type t1 = T1 : ('a : value). #('a * 'a) -> t1 [@@unboxed]
type ('a : immediate & immediate) t2
[%%expect.type {|
type t1 = T1 : #('a * 'a) -> t1 [@@unboxed]
type ('a : immediate & immediate) t2
|}]

type t3 = t1 t2  (* it is important to reject this *)
[%%expect.error {|
Line 1, characters 10-12:
1 | type t3 = t1 t2  (* it is important to reject this *)
              ^^
Error: This type "t1" should be an instance of type
         "('a : immediate & immediate)"
       The layout of t1 is value & value
         because of the definition of t1 at line 1, characters 0-57.
       But the layout of t1 must be a sublayout of
           value non_pointer & value non_pointer
         because of the definition of t2 at line 2, characters 0-36.
       Note: The layout of immediate is value non_pointer.
|}]

(*********************************************************************)
(* Test 49: unannotated locally abstract types have the layout value *)

type (_ : any) is_float_u =
  | Any : ('a : any). 'a is_float_u
  | Float_u : float# is_float_u

let not_float_u (type a) (x : a is_float_u) =
  match x with
  | Any -> ()
  | _ -> .

[%%expect{|
type (_ : any) is_float_u =
    Any : ('a : any). 'a is_float_u
  | Float_u : float# is_float_u
val not_float_u : 'a is_float_u -> unit = <fun>
|}]

let float_u (type a) (x : a is_float_u) =
  match x with
  | Float_u -> ()

[%%expect{|
Line 3, characters 4-11:
3 |   | Float_u -> ()
        ^^^^^^^
Error: This pattern matches values of type "float# is_float_u"
       but a pattern was expected which matches values of type "a is_float_u"
       The layout of float# is float64
         because it is the unboxed version of the primitive type float.
       But the layout of float# must be a value layout
         because it is or unifies with an unannotated universal variable.
|}]
