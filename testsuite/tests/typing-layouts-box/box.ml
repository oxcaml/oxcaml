(* TEST
   include stdlib_upstream_compatible;
   oxpect;
*)
[@@@oxpect.stop_after "lambda"]

(* Test 1: box on unboxed types - the manifest is stored as Tbox but
   expands to the boxed type during unification *)

type t1 = float# box
type t2 = int# box
type t3 = #(float# * string) box
type 'a t4 = 'a ref# box
[%%expect.type {|
|}]

let g (x : float# box) : float# box = x;;
[%%expect.type {|
|}]

(* Test 2: box through type aliases *)

type u = float#
type t = u box;;
let f (x : t) : float = x;;
[%%expect.type {|
|}]

type ('a : any) b = 'a box
type t1' = float# b
let check : float -> t1' = fun x -> x
[%%expect.type {|
|}]

let g' (x : float# b) : float# b = x;;
[%%expect.type {|
|}]

(* Test 3: [float# box] unifies with [float] *)

let h (x : 'a box) (y : 'a) : #(float * float#) = #(x, (y : float#))
[%%expect.type {|
|}]

let i (x : float) : float# box = x;;
[%%expect.type {|
|}]

(* Test 4: records too *)

type r = { x : int }
let r_id (rub : r# box) : r = rub;;
[%%expect.type {|
|}]

(* but records are still nominally typed *)
type u = #{ x : int }
let bad (ub : u box) : r = ub;;
[%%expect.error {|
Line 1, characters 27-29:
1 | let bad (ub : u box) : r = ub;;
                               ^^
Error: The value "ub" has type "u box" but an expression was expected of type "r"
       Type "u" is not compatible with type "r#"
|}]
[%%expect.type {|
|}]

(* and float records don't get unboxed versions *)
type r_float = { x : float }
let r_id (rub : _ box) : r_float = rub;;
[%%expect.error {|
Line 1, characters 35-38:
1 | let r_id (rub : _ box) : r_float = rub;;
                                       ^^^
Error: The value "rub" has type "'a box" but an expression was expected of type
         "r_float"
|}]
[%%expect.type {|
|}]

(* Test 5: box types unify with themselves in function types *)

let eq_box (x : int box) (y : int box) = x = y;;
[%%expect.type {|
|}]

let eq_float_box (x : float# box) (y : float# box) = x = y;;
[%%expect.type {|
|}]

(* Test 6: box in module signatures *)

module type S = sig
  type t = float# box
  val x : t
end;;
[%%expect.type {|
|}]

module M : S = struct
  type t = float# box
  let x = 1.0
end;;
[%%expect.type {|
|}]

(* Test 7: Using the module's type *)

let use_m : float = M.x;;
[%%expect.type {|
|}]


(* Test 8: Polymorphic box with explicit jkind annotation *)

let check_boxed_by : type (a : float64). a -> a box -> unit =
  fun _ _ -> ();;
[%%expect.type {|
|}]

type uf = float#
let test_check (u : uf) (f : float) = check_boxed_by u f;;
[%%expect.type {|
|}]

(* Test 9: Multiple levels of type aliasing - the inner type of box
   must be fully expanded to find the unboxed type *)

type f = float#
type g = f
let test_multi_alias (x : g box) : float = x;;
[%%expect.type {|
|}]

type h = g
let test_three_levels (x : h box) : float = x;;
[%%expect.type {|
|}]

(* Test 10: box on types without unboxed versions *)

type abstract_type
type boxed_abstract = abstract_type box;;
[%%expect.type {|
|}]

(* Test 11: char# box = char *)

type t_char = char# box;;
[%%expect.type {|
|}]

let f_char (x : t_char) : char = x;;
[%%expect.type {|
|}]

let g_char (x : char) : char# box = x;;
[%%expect.type {|
|}]

(* Test 12: Implicit unboxed records - t# box = t
   Mixed records (not float-only) have implicit unboxed versions *)

type mixed_record = { i : int; s : string };;
[%%expect.type {|
|}]

let mixed_of_unboxed (p : mixed_record# box) : mixed_record = p;;
[%%expect.type {|
|}]

let unboxed_of_mixed (p : mixed_record) : mixed_record# box = p;;
[%%expect.type {|
|}]

type umixed = mixed_record#
type boxed_umixed = umixed box;;
[%%expect.type {|
|}]

let convert_alias (x : boxed_umixed) : mixed_record = x;;
[%%expect.type {|
|}]

(* Float-only records don't have unboxed versions *)
type float_point = { fx : float#; fy : float# };;
[%%expect.type {|
|}]

let float_point_no_unboxed (p : float_point# box) : float_point = p;;
[%%expect.type {|
|}]

(* Test 13: Boxing unboxed tuples *)

type ut = #(int * string);;
[%%expect.type {|
|}]

type boxed_ut = ut box;;
let check : int * string -> boxed_ut = fun x -> x;;
[%%expect.type {|
|}]

let eq_ut (x : #(int * string) box) (y : ut box) = x = y;;
[%%expect.type {|
|}]

(* Test 14: Additional jkinds - bits32, bits64, word. The unboxed versions
   of singleton mixed records have these layouts. *)

let check_bits32 : type (a : bits32). a -> a box -> unit =
  fun _ _ -> ();;
[%%expect.type {|
|}]

type r32 = { i32 : int32_u }
let test_bits32 (u : r32#) (b : r32) = check_bits32 u b;;
[%%expect.type {|
|}]

let check_bits64 : type (a : bits64). a -> a box -> unit =
  fun _ _ -> ();;
[%%expect.type {|
|}]

type r64 = { i64 : int64_u }
let test_bits64 (u : r64#) (b : r64) = check_bits64 u b;;
[%%expect.type {|
|}]

(* [int64] is not the boxed version of [int64_u] *)
let bad_bits64 (u : int64_u) (b : int64) = check_bits64 u b;;
[%%expect.error {|
Line 1, characters 58-59:
1 | let bad_bits64 (u : int64_u) (b : int64) = check_bits64 u b;;
                                                              ^
Error: The value "b" has type "int64" but an expression was expected of type
         "int64_u box"
|}]
[%%expect.type {|
|}]

let check_word : type (a : word). a -> a box -> unit =
  fun _ _ -> ();;
[%%expect.type {|
|}]

type rw = { n : nativeint_u }
let test_word (u : rw#) (b : rw) = check_word u b;;
[%%expect.type {|
|}]

(* Test 15: Parameterized box type alias *)

type ('a : float64) boxed = 'a box;;
[%%expect.type {|
|}]

let use_boxed (x : float# boxed) : float = x;;
[%%expect.type {|
|}]

type alias_float = float#
let use_boxed_alias (x : alias_float boxed) : float = x;;
[%%expect.type {|
|}]

(* Test 16: Nested box - float# box expands to float, but float is not an
   unboxed version, so float box does NOT expand further to float.
   This tests that box only expands for actual unboxed versions. *)

type nested = float# box box;;
[%%expect.type {|
|}]

(* nested = float# box box = float box, which does NOT equal float *)
let nested_to_float (x : nested) : float = x;;
[%%expect.error {|
Line 1, characters 43-44:
1 | let nested_to_float (x : nested) : float = x;;
                                               ^
Error: The value "x" has type "nested" = "float box"
       but an expression was expected of type "float"
       Type "float" is not compatible with type "float#"
|}]
[%%expect.type {|
|}]

(* But nested types still unify with each other *)
let nested_eq (x : nested) (y : float# box box) = x = y;;
[%%expect.type {|
|}]

(* Test 17: Type error cases *)

let mismatch1 (x : float# box) : int = x;;
[%%expect.error {|
Line 1, characters 39-40:
1 | let mismatch1 (x : float# box) : int = x;;
                                           ^
Error: The value "x" has type "float# box" = "float"
       but an expression was expected of type "int"
|}]
[%%expect.type {|
|}]

let mismatch2 (x : int# box) : int64 = x;;
[%%expect.error {|
Line 1, characters 39-40:
1 | let mismatch2 (x : int# box) : int64 = x;;
                                           ^
Error: The value "x" has type "int# box" = "int"
       but an expression was expected of type "int64"
|}]
[%%expect.type {|
|}]

type uf1 = float#
type uf2 = int#
let mismatch3 (x : uf1 box) : uf2 box = x;;
[%%expect.error {|
Line 1, characters 40-41:
1 | let mismatch3 (x : uf1 box) : uf2 box = x;;
                                            ^
Error: The value "x" has type "uf1 box" = "float"
       but an expression was expected of type "uf2 box" = "int"
|}]
[%%expect.type {|
|}]

(* Test 18: Type inference *)

let infer1 x = (x : float# box);;
[%%expect.type {|
|}]

let infer2 () =
  let f (x : float# box) = x in
  f 1.0;;
[%%expect.type {|
|}]

type ufl = float#
let infer3 (x : ufl box) = x +. 1.0;;
[%%expect.type {|
|}]

(* Test 19: Distinct vs same underlying box types *)

type t_float_box = float# box
type t_int_box = int# box;;
[%%expect.type {|
|}]

let distinct1 (x : t_float_box) (y : t_int_box) = x = y;;
[%%expect.error {|
Line 1, characters 54-55:
1 | let distinct1 (x : t_float_box) (y : t_int_box) = x = y;;
                                                          ^
Error: The value "y" has type "t_int_box" = "int"
       but an expression was expected of type "t_float_box" = "float"
|}]
[%%expect.type {|
|}]

type ua = float#
type ub = float#
type ta = ua box
type tb = ub box;;
[%%expect.type {|
|}]

let same_underlying (x : ta) (y : tb) = x = y;;
[%%expect.type {|
|}]

(* Test 20: With constraints in module types *)

module type S_box = sig
  type t
  val x : t
end;;
[%%expect.type {|
|}]

module type S_float_box = S_box with type t = float# box;;
[%%expect.type {|
|}]

module M_float_box : S_float_box = struct
  type t = float# box
  let x = 1.0
end;;
[%%expect.type {|
|}]

let use_m_float_box : float = M_float_box.x;;
[%%expect.type {|
|}]

(* Test 21: Functors with box *)

module type UNBOXED = sig
  type t : float64
  val zero : t
end;;
[%%expect.type {|
|}]

(* Can't yet convert U.t to U.t box generically *)
module type BOXED = sig
  type unboxed : float64
  type t = unboxed box
  (* CR box: once we have the box primitive, change to [val zero : t] *)
  val zero : unboxed
end;;
[%%expect.type {|
|}]

module MakeBoxed (U : UNBOXED) : BOXED with type unboxed = U.t = struct
  type unboxed = U.t
  type t = unboxed box
  let zero = U.zero
end;;
[%%expect.type {|
|}]


(* Test 22: First-class modules *)

module type T_FCM = sig
  type u : any
  type t = u box
  val value : t
end;;
[%%expect.type {|
|}]

let fcm : (module T_FCM with type u = float#) =
  (module struct
    type u = float#
    type t = float# box
    let value = 3.14
  end);;
[%%expect.type {|
|}]

let extract_fcm () =
  let module M = (val fcm) in
  M.value;;
[%%expect.type {|
|}]

let fcm_as_float : float = extract_fcm ();;
[%%expect.type {|
|}]

(* Test 23: box on value types (int, string)

   Values like int and string are NOT "unboxed versions" of anything,
   but they can still be extra-boxed. *)

type boxed_int = int box;;
[%%expect.type {|
|}]

(* int box is not equal to int *)
let int_box_is_int (x : int box) : int = x;;
[%%expect.error {|
Line 1, characters 41-42:
1 | let int_box_is_int (x : int box) : int = x;;
                                             ^
Error: The value "x" has type "int box" but an expression was expected of type
         "int"
       Type "int" is not compatible with type "int#"
|}]
[%%expect.type {|
|}]

let int_is_int_box (x : int) : int box = x;;
[%%expect.error {|
Line 1, characters 41-42:
1 | let int_is_int_box (x : int) : int box = x;;
                                             ^
Error: The value "x" has type "int" but an expression was expected of type
         "int box"
       Type "int#" is not compatible with type "int"
|}]
[%%expect.type {|
|}]

type boxed_string = string box;;
[%%expect.type {|
|}]

(* string box is NOT equal to string *)
let string_box_roundtrip (x : string) : string box = x;;
[%%expect.error {|
Line 1, characters 53-54:
1 | let string_box_roundtrip (x : string) : string box = x;;
                                                         ^
Error: The value "x" has type "string" but an expression was expected of type
         "string box"
|}]
[%%expect.type {|
|}]

(* But box types still unify with themselves *)
let int_box_eq (x : int box) (y : int box) = x = y;;
[%%expect.type {|
|}]

(* Test 24: Recursive types with box *)

type ('a : any) box_tree = Leaf | Node of 'a box * 'a box_tree * 'a box_tree

type float_tree = float# box_tree;;
[%%expect.type {|
|}]

let make_float_tree () : float_tree =
  Node (1.0, Node (2.0, Leaf, Leaf), Leaf);;
[%%expect.type {|
|}]

let sum_tree t =
  let rec go acc = function
    | Leaf -> acc
    | Node (x, l, r) -> go (go (acc +. x) l) r
  in go 0.0 t;;
[%%expect.type {|
|}]

let sum_float_tree (t : float_tree) = sum_tree t;;
[%%expect.type {|
|}]

(* Test 25: Polymorphic box unification with concrete boxed types *)

let f_box : 'a box -> 'a box = fun x -> x;;
[%%expect.type {|
|}]

let _ = f_box 5.;;
[%%expect.type {|
|}]

let _ = f_box 'x';;
[%%expect.type {|
|}]

(* int also has an unboxed version (int#) *)
let _ = f_box 42;;
[%%expect.type {|
|}]

(* Test that this does NOT work for types without unboxed versions *)
let _ = f_box "hello";;
[%%expect.error {|
Line 1, characters 14-21:
1 | let _ = f_box "hello";;
                  ^^^^^^^
Error: This constant has type "string" but an expression was expected of type
         "'a box"
|}]
[%%expect.type {|
|}]

(* ... including int32, whose unboxed version was removed *)
let _ = f_box 42l;;
[%%expect.error {|
Line 1, characters 14-17:
1 | let _ = f_box 42l;;
                  ^^^
Error: The constant "42l" has type "int32" but an expression was expected of type
         "'a box"
|}]
[%%expect.type {|
|}]

(* Test 26: Subtyping with polymorphic variants and box *)

type ab = [ `A | `B ]
type a  = [ `A ];;
[%%expect.type {|
|}]

let coerce_box (x : a box) : ab box = (x :> ab box);;
[%%expect.type {|
|}]

(* Also test the other direction fails *)
let coerce_box_fail (x : ab box) : a box = (x :> a box);;
[%%expect.error {|
Line 1, characters 43-55:
1 | let coerce_box_fail (x : ab box) : a box = (x :> a box);;
                                               ^^^^^^^^^^^^
Error: Type "ab box" = "[ `A | `B ] box" is not a subtype of "a box" = "[ `A ] box"
       Type "ab" = "[ `A | `B ]" is not a subtype of "a" = "[ `A ]"
       The second variant type does not allow tag(s) "`B"
|}]
[%%expect.type {|
|}]

(* [float# box] unifies with [float] across a subtype coercion *)
let coerce_unbox (x : [ `A of float# box ]) =
  (x :> [ `A of float | `B ]);;
[%%expect.type {|
|}]

(* Test 27: Recursive type declarations with box
   These test well-foundedness and infinite size checks *)

type a_rec = { a_rec : a_rec box } [@@unboxed];;
[%%expect.type {|
|}]

type t1_rec = { t2_rec : t2_rec box } [@@unboxed]
and t2_rec = t1_rec box;;
[%%expect.type {|
|}]

(* Recursive types with box that are NOT unboxed also work *)
type b_rec = { b_rec_field : b_rec box };;
[%%expect.type {|
|}]

(* Mutually recursive with box *)
type c1 = { c2_field : c2 box }
and c2 = { c1_field : c1 box };;
[%%expect.type {|
|}]


(* Test 28: [any] in [box] is representable *)

type t : any
type foo = t box
let f (foo : foo) = foo

[%%expect.type {|
|}]


(* Test 29: GADTs *)

let require_boxed (_ : _ box) = ()
type 'a st = T : string st
type 'a ft = T : float ft
type 'a bt = T : _ box bt
[%%expect.type {|
|}]

(* We can match on a GADT to learn that something is boxed *)
let ok_bt (type a) (a : a) (x : a bt) =
  match x with
  | T -> require_boxed a
[%%expect.type {|
|}]

let ok_ft (type a) (a : a) (x : a ft) =
  match x with
  | T -> require_boxed a
[%%expect.type {|
|}]

let bad_st (type a) (a : a) (x : a st) =
  match x with
  | T -> require_boxed a
[%%expect.error {|
Line 3, characters 23-24:
3 |   | T -> require_boxed a
                           ^
Error: The value "a" has type "a" = "string" but an expression was expected of type
         "'a box"
|}]
[%%expect.type {|
|}]

(* We can't discover something is boxed, then lower the GADT type (this would be
   unsound) *)

let bad (x : 'a st) (a : 'a) =
  require_boxed a;
  match x with
  | T ->
    ()
[%%expect.error {|
Line 4, characters 4-5:
4 |   | T ->
        ^
Error: This pattern matches values of type "string st"
       but a pattern was expected which matches values of type "$0 box st"
       Type "string" is not compatible with type "$0 box"
       The type constructor "$0" would escape its scope
|}]
[%%expect.type {|
|}]

(* Test 30: [(T box)#] = [T] -- the unboxed version of a [_ box] alias is
   the inner type. *)

type t = int box
type u = t#
let u_is_int (x : u) : int = x
let int_is_u (x : int) : u = x
[%%expect.type {|
|}]

(* The same property holds parametrically. *)

type ('a : any) my_box = 'a box
type 'a uu = 'a my_box#
let probe (x : 'a uu) : 'a = x
let probe_inv (x : 'a) : 'a uu = x
[%%expect.type {|
|}]

(* Test 31: [box] on object types *)

type obj = < m : int >
type t_obj_box = obj box;;
[%%expect.type {|
|}]

let obj_box_eq (x : obj box) (y : obj box) = x = y;;
[%%expect.type {|
|}]

(* Object subtyping is preserved through [box] *)
type obj_more = < m : int; n : int >
let widen (x : obj_more box) = (x :> obj box);;
[%%expect.type {|
|}]

(* Test 32: Box creates an unboxed version *)

type t = string box
type u = t#
let check : u -> string = fun x -> x
[%%expect.type {|
|}]

type 'a t = 'a box
type 'a u = 'a t#
let check : 'a -> 'a u = fun x -> x
[%%expect.type {|
|}]

type i = int t#
let check : i -> int = fun x -> x
[%%expect.type {|
|}]

module M : sig
  type ('a : any) b = 'a box
  type ('a : any) t = 'a
  type ('a : any) t2 = 'a
  type s = string
  type tup = int * int
end = struct
  type ('a : any) b = 'a box
  type ('a : any) t = 'a b#
  type ('a : any) t2 = 'a box#
  type s = string b#
  type tup = #(int * int) b
end
[%%expect.type {|
|}]

module M : sig
  type ('a : any) b = 'a box
  type ('a : any) t = 'a b#
  type ('a : any) t2 = 'a box#
  type s = string b#
  type tup = #(int * int) b
end = struct
  type ('a : any) b = 'a box
  type ('a : any) t = 'a
  type ('a : any) t2 = 'a
  type s = string
  type tup = int * int
end
[%%expect.type {|
|}]

(* Test 33: multiple layers of [box] *)

type int_b = int box
type int_b_b = int_b box
type int_b_b_u = int_b_b#
let check : int_b_b_u -> int_b = fun x -> x
(* CR box rtjoa: Unboxing is approximate. This should typecheck *)
type int_b_b_u_u = int_b_b_u#
[%%expect.error {|
Line 1, characters 19-29:
1 | type int_b_b_u_u = int_b_b_u#
                       ^^^^^^^^^^
Error: The type "int_b_b_u" has no unboxed version.
|}]
let check : int_b_b_u_u -> int = fun x -> x
[%%expect.error {|
Line 1, characters 12-23:
1 | let check : int_b_b_u_u -> int = fun x -> x
                ^^^^^^^^^^^
Error: Unbound type constructor "int_b_b_u_u"
Hint:              Did you mean "int_b_b_u"?
|}]
type int_b_b_u_u_u = int_b_b_u_u#
[%%expect.error {|
Line 1, characters 21-33:
1 | type int_b_b_u_u_u = int_b_b_u_u#
                         ^^^^^^^^^^^^
Error: Unbound type constructor "int_b_b_u_u"
Hint:              Did you mean "int_b_b_u" or "int_b_b_u_u_u"?
|}]
let check : int_b_b_u_u_u -> int# = fun x -> x
[%%expect.error {|
Line 1, characters 12-25:
1 | let check : int_b_b_u_u_u -> int# = fun x -> x
                ^^^^^^^^^^^^^
Error: Unbound type constructor "int_b_b_u_u_u"
|}]
[%%expect.type {|
|}]

module M : sig
  type t
  type t_box_unbox_box_unbox = t
end = struct
  type t
  type t_box = t box
  type t_box_unbox = t_box#
  type t_box_unbox_box = t_box_unbox box
  type t_box_unbox_box_unbox = t_box_unbox_box#
end
[%%expect.type {|
|}]

(* Test 34: shadowing the predef [box] disambiguates with [box/2] *)

module Shadowing = struct
  let id_box (x : 'a box) : 'a box = x
  type 'a box = Mine of 'a
  let still_id = id_box
end
[%%expect.type {|
|}]

(* Test 35: type compatibility *)

module Inst_value : sig
  type t
end = struct
  type t
end
[%%expect.type {|
|}]

module NonInst_value : sig
  type _ t
end = struct
  type _ t
end
[%%expect.type {|
|}]

module Inst_value_value : sig
  type t : value & value
end = struct
  type t : value & value
end
[%%expect.type {|
|}]

module NonInst_value_value : sig
  type _ t : value & value
end = struct
  type _ t : value & value
end
[%%expect.type {|
|}]

module Inst_value2 : sig
  type t
end = struct
  type t
end
[%%expect.type {|
|}]

module Inst_untagged_immediate : sig
  type t : untagged_immediate
end = struct
  type t : untagged_immediate
end
[%%expect.type {|
|}]

module Inst_bits64 : sig
  type t : bits64
end = struct
  type t = int64_u
end
[%%expect.type {|
|}]

module Comp = struct
  type _ t  = |
  type _ t' = |
end

(* Comparing box with other type constructors *)

(* A boxed aliasable type is compatible with a type with an unboxed version
   (thus [eq] can't be refuted) *)
let f (eq : (Inst_untagged_immediate.t box, int) Type.eq) : unit =
  match eq with _ -> .
[%%expect.error {|
Line 2, characters 16-17:
2 |   match eq with _ -> .
                    ^
Error: This match case could not be refuted.
       Here is an example of a value that would reach it: "Equal"
|}]
[%%expect.type {|
|}]

(* as well as *aliasable* type that could be hiding an unboxed version.
   (Techically, this exact test case is conservative, as a type cannot be the
   unboxed version of itself due to the cyclic type check) *)
let f (eq : (Inst_value.t box, Inst_value.t) Type.eq) : unit =
  match eq with _ -> .
[%%expect.error {|
Line 2, characters 16-17:
2 |   match eq with _ -> .
                    ^
Error: This match case could not be refuted.
       Here is an example of a value that would reach it: "Equal"
|}]
[%%expect.type {|
|}]

(* We can refute the below, as we can see that the unboxed version of [int]
   isn't [value] *)
let f (eq : (Inst_value.t box, int) Type.eq) : unit =
  match eq with _ -> .
[%%expect.type {|
|}]

(* Boxed types are also incompatible with un-aliasable type without unboxed
   versions *)
let f (eq : (Inst_value.t box, string) Type.eq) : unit =
  match eq with _ -> .
[%%expect.type {|
|}]

(* ['a box] and ['b box] are compatible if ['a] and ['b] are *)

let f (eq : (Inst_value.t box, Inst_value2.t box) Type.eq) : unit =
  match eq with _ -> .
[%%expect.error {|
Line 2, characters 16-17:
2 |   match eq with _ -> .
                    ^
Error: This match case could not be refuted.
       Here is an example of a value that would reach it: "Equal"
|}]
[%%expect.type {|
|}]

let f (eq : (int box, string box) Type.eq) : unit =
  match eq with _ -> .
[%%expect.type {|
|}]


let f (eq : (Inst_value.t box, Inst_bits64.t box) Type.eq) : unit =
  match eq with _ -> .
[%%expect.type {|
|}]

(* ['a box] is compatible with tuples *)

let f (eq : (Inst_value_value.t box, int * int) Type.eq) : unit =
  match eq with _ -> .
[%%expect.error {|
Line 2, characters 16-17:
2 |   match eq with _ -> .
                    ^
Error: This match case could not be refuted.
       Here is an example of a value that would reach it: "Equal"
|}]
[%%expect.type {|
|}]
let f (eq : (_ NonInst_value_value.t box, int * int) Type.eq) : unit =
  match eq with _ -> .
[%%expect.error {|
Line 2, characters 16-17:
2 |   match eq with _ -> .
                    ^
Error: This match case could not be refuted.
       Here is an example of a value that would reach it: "Equal"
|}]
[%%expect.type {|
|}]
let f (eq : (_ NonInst_value_value.t box Comp.t, (int * int) Comp.t') Type.eq) : unit =
  match eq with _ -> .
[%%expect.error {|
Line 2, characters 16-17:
2 |   match eq with _ -> .
                    ^
Error: This match case could not be refuted.
       Here is an example of a value that would reach it: "Equal"
|}]
[%%expect.type {|
|}]

(* We refute this one because #(int * int) is not [value] *)
let f (eq : (Inst_value.t box, int * int) Type.eq) : unit =
  match eq with _ -> .
[%%expect.type {|
|}]
let f (eq : (_ NonInst_value.t box, int * int) Type.eq) : unit =
  match eq with _ -> .
[%%expect.type {|
|}]
let f (eq : (_ NonInst_value.t box Comp.t, (int * int) Comp.t') Type.eq) : unit =
  match eq with _ -> .
[%%expect.type {|
|}]

(* Test 36: preliminary testing of boxing primitives *)

(* Incorrect versions of boxing primitives, to test typechecking. *)

(* float *)
open (struct
  external box : float# -> float = "%box_float"
  external unbox : float -> float# = "%unbox_float"
  let box = Obj.magic box
  let unbox = Obj.magic unbox
end : sig
  val box : ('a : any). 'a -> 'a box
  val unbox : ('a : any). 'a box -> 'a
end)
[%%expect.type {|
|}]

let box_float : float# -> float = box
[%%expect.error {|
Line 1, characters 34-37:
1 | let box_float : float# -> float = box
                                      ^^^
Error: Unbound value "box"
|}]
let unbox_float : float -> float# = unbox
[%%expect.error {|
Line 1, characters 36-41:
1 | let unbox_float : float -> float# = unbox
                                        ^^^^^
Error: Unbound value "unbox"
Hint:   Did you mean "f_box"?
|}]
let float_0_via_box = box #0.
[%%expect.error {|
Line 1, characters 22-25:
1 | let float_0_via_box = box #0.
                          ^^^
Error: Unbound value "box"
|}]
let float_0_unbox = unbox 0.
[%%expect.error {|
Line 1, characters 20-25:
1 | let float_0_unbox = unbox 0.
                        ^^^^^
Error: Unbound value "unbox"
Hint:   Did you mean "f_box"?
|}]
[%%expect.type {|
|}]

(* ref *)
open (struct
  let box contents = { contents }
  let unbox { contents } = contents
  let box = Obj.magic box
  let unbox = Obj.magic unbox
end : sig
  val box : ('a : any). 'a -> 'a box
  val unbox : ('a : any). 'a box -> 'a
end)
[%%expect.type {|
|}]

let box_ref : 'a ref# -> 'a ref = box
[%%expect.error {|
Line 1, characters 34-37:
1 | let box_ref : 'a ref# -> 'a ref = box
                                      ^^^
Error: Unbound value "box"
|}]
let unbox_ref : 'a ref -> 'a ref# = unbox
[%%expect.error {|
Line 1, characters 36-41:
1 | let unbox_ref : 'a ref -> 'a ref# = unbox
                                        ^^^^^
Error: Unbound value "unbox"
Hint:   Did you mean "f_box"?
|}]
let ref_0_via_box = box #{ contents = 0 }
[%%expect.error {|
Line 1, characters 20-23:
1 | let ref_0_via_box = box #{ contents = 0 }
                        ^^^
Error: Unbound value "box"
|}]
let ref_0_unbox = unbox { contents = 0 }
[%%expect.error {|
Line 1, characters 18-23:
1 | let ref_0_unbox = unbox { contents = 0 }
                      ^^^^^
Error: Unbound value "unbox"
Hint:   Did you mean "f_box"?
|}]
[%%expect.type {|
|}]

(* Test 37: Private type abbreviations *)

type t = private int box
(* The implied unboxed definition is [type t# = private int] *)
[%%expect.type {|
|}]

(* hence [t# =/= int] *)
let id (x : t#) = (x : int)
[%%expect.error {|
Line 1, characters 19-20:
1 | let id (x : t#) = (x : int)
                       ^
Error: The value "x" has type "t#" but an expression was expected of type "int"
|}]
[%%expect.type {|
|}]

(* but [t#] is coercible to [int] *)
let id (x : t#) = (x :> int)
[%%expect.type {|
|}]

(* Test 38: Unboxing through abbreviations *)

(* CR box rtjoa: Unboxing is approximate. This should typecheck *)
type dummy
type ('a, 'b) box' = 'b box
type a = (dummy, (dummy, int) box') box'
type b = a#
type c = b#
[%%expect.error {|
Line 1, characters 9-11:
1 | type c = b#
             ^^
Error: The type "b" has no unboxed version.
|}]
[%%expect.type {|
|}]

(* ... *)

type 'x id = 'x

type 'x s1 = 'x id box
type 'x s2 = 'x s1 box
[%%expect.type {|
|}]

type ('a, 'b) t = ('a * 'b) s1
type ('a, 'b) t' = ('a, 'b) t#

let id (x : (int, string) t') : int * string = x
[%%expect.type {|
|}]

type ('a, 'b) t'' = ('a, 'b) t'#
[%%expect.error {|
Line 1, characters 29-32:
1 | type ('a, 'b) t'' = ('a, 'b) t'#
                                 ^^^
Error: The type "t'" has no unboxed version.
|}]
[%%expect.type {|
|}]

type ('a, 'b) t = ('a * 'b) s2
type ('a, 'b) t' = ('a, 'b) t#
type ('a, 'b) t'' = ('a, 'b) t'#
[%%expect.error {|
Line 1, characters 29-32:
1 | type ('a, 'b) t'' = ('a, 'b) t'#
                                 ^^^
Error: The type "t'" has no unboxed version.
|}]

(* CR box rtjoa: this should typecheck, but unboxing is approximate *)
let id (x : (int, string) t'') : int * string = x
[%%expect.error {|
Line 1, characters 26-29:
1 | let id (x : (int, string) t'') : int * string = x
                              ^^^
Error: Unbound type constructor "t''"
Hint:              Did you mean "t'" or "t1'"?
|}]
[%%expect.type {|
|}]

(* CR box rtjoa: this should typecheck, but unboxing is approximate *)
type ('a, 'b) t'' = ('a, 'b) t'#
[%%expect.error {|
Line 1, characters 29-32:
1 | type ('a, 'b) t'' = ('a, 'b) t'#
                                 ^^^
Error: The type "t'" has no unboxed version.
|}]
[%%expect.type {|
|}]

type ('a, 'b) t'' = ('a, 'b) t''#
[%%expect.error {|
Line 1, characters 0-33:
1 | type ('a, 'b) t'' = ('a, 'b) t''#
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The type "t''" has no unboxed version.
|}]
[%%expect.type {|
|}]

(* Test 38: Unboxing through tuple type abbreviation *)

type ('a, 'b) t = 'a * 'b
type 'a t' = ('a, 'a) t#

let id (x : int t') : #(int * int) = x
[%%expect.type {|
|}]

(* Test 39: Cycles *)

type s = t box
and t = s#
[%%expect.error {|
Line 1, characters 0-14:
1 | type s = t box
    ^^^^^^^^^^^^^^
Error: The definition of "s" contains a cycle:
         "s" = "t box",
         "t box" = "t box",
         "t box" contains "t",
         "t" = "s#",
         "s#" = "t box#",
         "t box#" = "t",
         "t" = "s#"
|}]
[%%expect.type {|
|}]

(* CR box jbachurski: This should probably complain about the cycle instead
   once we expand abbreviations when determining unboxed versions. *)
type s1 = t2 box
and s2 = s1 box
and t1 = s2#
and t2 = t1#
[%%expect.error {|
Line 4, characters 0-12:
4 | and t2 = t1#
    ^^^^^^^^^^^^
Error: The type "t1" has no unboxed version.
|}]
[%%expect.type {|
|}]

(* Test 40: GADT equations commute *)

(* Typechecking for [box] does not depend on the order in which GADT equations
   are introduced: learning [a = au box] and [a = float] (hence [au = float#])
   typechecks regardless of which equation comes first. *)

type (_, _ : any) boxes = Boxes : ('a : any). ('a box, 'a) boxes
[%%expect.type {|
|}]

(* Matching [Boxes] before [Equal] *)
let f (type a) (type (au : float64))
      (Boxes : (a, au) boxes) (Equal : (a, float) Type.eq)
      (au : au) : au =
  let z : a# = au in z
[%%expect.type {|
|}]

(* Matching [Equal] before [Boxes] *)
let f (type a) (type (au : float64))
      (Equal : (a, float) Type.eq) (Boxes : (a, au) boxes)
      (au : au) : au =
  let z : a# = au in z
[%%expect.type {|
|}]

(* Same examples, using intermediate modules *)

(* Matching [Boxes] before [Equal] *)
let f (type a) (type (au : float64))
      (eq : (a, float) Type.eq) (boxes : (a, au) boxes) (au : au) : au =
  let Boxes = boxes in
  let Equal = eq in
  let module M = struct
    type b = a
    let z : b# = au
  end in
  M.z
[%%expect.type {|
|}]

(* Matching [Equal] before [Boxes] *)
let f (type a) (type (au : float64))
      (eq : (a, float) Type.eq) (boxes : (a, au) boxes) (au : au) : au =
  let Equal = eq in
  let Boxes = boxes in
  let module M = struct
    type b = a
    let z : b# = au
  end in
  M.z
[%%expect.type {|
|}]

(* Test 41: GADTs refine unboxed versions *)

(* We can learn that types have an unboxed version from GADT equations *)

module M : sig
  type t
  type r
  type r_box
end = struct
  type nonrec t = float
  type nonrec r = r
  type r_box = r box
end

(* The lookup for [M.t#] cannot succeed until we match on [Equal] *)
let f (Equal : (M.t, float) Type.eq) (x : float#) = (x : M.t#)
[%%expect.type {|
|}]

let f (Equal : (M.r, r) Type.eq) (x : r#) = (x : M.r#)
[%%expect.type {|
|}]

let f (Equal : (M.r_box, r box) Type.eq) (x : r) = (x : M.r_box#)
[%%expect.type {|
|}]

(* Introducing unboxed versions with a GADT equation *)

(* CR box jbachurski: I think it's doable to support these, but requires
   some modifications in [add_gadt_equation]. *)

let f (Equal : (M.t#, float#) Type.eq) (x : float#) = (x : M.t#)
[%%expect.error {|
Line 1, characters 16-20:
1 | let f (Equal : (M.t#, float#) Type.eq) (x : float#) = (x : M.t#)
                    ^^^^
Error: The type "M.t" has no unboxed version.
|}]
[%%expect.type {|
|}]

let f (Equal : (M.t#, float#) Type.eq) (x : float) = (x : M.t)
[%%expect.error {|
Line 1, characters 16-20:
1 | let f (Equal : (M.t#, float#) Type.eq) (x : float) = (x : M.t)
                    ^^^^
Error: The type "M.t" has no unboxed version.
|}]
[%%expect.type {|
|}]

let f (Equal : (M.t#, string) Type.eq) (x : string box) = (x : M.t)
[%%expect.error {|
Line 1, characters 16-20:
1 | let f (Equal : (M.t#, string) Type.eq) (x : string box) = (x : M.t)
                    ^^^^
Error: The type "M.t" has no unboxed version.
|}]
[%%expect.type {|
|}]

(* Test 42: Subsumption checks with [box] *)

(* [box] is total *)
module M : sig
  val f : 'a box -> 'c
end = struct
  let f (x : 'b) : 'c = Obj.magic x
end
[%%expect.error {|
Lines 1-5, characters 0-3:
1 | module M : sig
2 |   val f : 'a box -> 'c
3 | end = struct
4 |   let f (x : 'b) : 'c = Obj.magic x
5 | end
Error: Illegal shadowing of included module "M/2" by "M/3".
Lines 1-9, characters 0-3:
1 | module M : sig
2 |   type t
3 |   type r
4 |   type r_box
5 | end = struct
6 |   type nonrec t = float
7 |   type nonrec r = r
8 |   type r_box = r box
9 | end
  Module "M/2" came from this include.
Line 1, characters 4-5:
1 | let f (Equal : (M.r_box, r box) Type.eq) (x : r) = (x : M.r_box#)
        ^
  The value "f" has no valid type if "M/2" is shadowed.
|}]
[%%expect.type {|
|}]

(* [box] is not surjective *)
module M : sig
  val f : 'b -> 'c
end = struct
  let f (x : 'a box) : 'c = Obj.magic x
end
[%%expect.error {|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   let f (x : 'a box) : 'c = Obj.magic x
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig val f : ('a : any) 'c. 'a box -> 'c end
       is not included in
         sig val f : 'b -> 'c end
       Values do not match:
         val f : ('a : any) 'c. 'a box -> 'c
       is not included in
         val f : 'b -> 'c
       The type "'a box -> 'b" is not compatible with the type "'c -> 'd"
       Type "'a box" is not compatible with type "'c"
|}]
[%%expect.type {|
|}]

(* [box] is covariant *)
module M : sig
  type +'a t
end = struct
  type 'a t = 'a box
end
[%%expect.type {|
|}]

(* [box] can reduce [moregen]s via unboxing - [int * string < 'a box] *)
module M : sig
  val unbox : int * string -> #(int * string)
end = struct
  let unbox (x : 'a box) : 'a = Obj.magic Obj.magic x
end
[%%expect.type {|
|}]

(* same test, simpler unification order - [#(int * string) < a] happens first *)
module M : sig
  val unbox : #(int * string) -> int * string
end = struct
  let unbox (x : 'a) : 'a box = Obj.magic Obj.magic x
end
[%%expect.type {|
|}]

(* Modes under [box] in signature inclusion *)
module M : sig
  val f : (string -> unit) box
end = struct
  let f : (string @ local -> unit) box = Obj.magic ()
end
[%%expect.type {|
|}]

(* Test 43: Type equality checks with [box] *)

(* trivial *)
module M : sig
  type 'a t = 'a box
end = struct
  type 'a t = 'a box
end
[%%expect.type {|
|}]

(* reductions still happen *)
module M : sig
  type t = float
end = struct
  type t = float# box
end

[%%expect.type {|
|}]

(* Test 44: Signature avoidance can cause errors at functor application *)

module type S = sig
  type t
end
module F(X : S) = struct
  type x = X.t
  type y = X.t box
  type yu = y#
end

module M = F(struct
  type t
end)
[%%expect.error {|
Lines 1-3, characters 11-4:
1 | ...........F(struct
2 |   type t
3 | end)
Error: In the signature of this functor application: The type "y"
       has no unboxed version.
|}]
[%%expect.type {|
|}]

(* Test 45: [box]ed unboxed versions of records have variance based on the
   record's mutability. *)

type 'a t = { mutable a : 'a }
type +'a bad = 'a t# box;;
[%%expect.error {|
Line 1, characters 0-24:
1 | type +'a bad = 'a t# box;;
    ^^^^^^^^^^^^^^^^^^^^^^^^
Error: In this definition, expected parameter variances are not satisfied.
       The 1st type parameter was expected to be covariant,
       but it is invariant.
|}]
[%%expect.type {|
|}]

type base = < m : int >
type derived = < m : int; n : int >
let leak_must_be_rejected (x : derived t# box) = (x :> base t# box);;
[%%expect.error {|
Line 1, characters 49-67:
1 | let leak_must_be_rejected (x : derived t# box) = (x :> base t# box);;
                                                     ^^^^^^^^^^^^^^^^^^
Error: Type "derived t# box" = "derived t" is not a subtype of
         "base t# box" = "base t"
       The second object type has no method "n"
|}]
[%%expect.type {|
|}]

(* Immutable records are covariant when boxed. *)

type 'a imm = { a : 'a }
type +'a imm_box = 'a imm# box;;
[%%expect.type {|
|}]

let not_a_leak (x : derived imm# box) : base imm# box =
  ((x : derived imm) :> base imm);;

(* Unlike above, the coercion is checked at [imm# box] rather than [imm]. Here,
   subtyping does not reduce the [imm# box] to [imm] and instead descends
   through [box] and uses [imm#]'s variance. *)
let not_a_leak_unreduced (x : derived imm# box) = (x :> base imm# box)
[%%expect.type {|
|}]
