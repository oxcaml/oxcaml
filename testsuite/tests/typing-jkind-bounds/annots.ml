(* TEST
 include stdlib_upstream_compatible;
 {
   flags = "-no-ikinds -w -181";
   oxpect;
 }{
   flags = "-extension layouts_beta -no-ikinds -w -181";
   oxpect;
 }
*)
[@@@oxpect.stop_after "lambda"]

(* These tests enumerate modifiers, including redundant ones, so silence the
   redundant-modifier warning throughout. *)
[@@@warning "-211"]
[%%expect.type {|
|}]

type t_value : value
type t_imm : immediate
type t_imm64 : immediate64
type t_float64 : float64
type t_any : any;;

[%%expect.type {|
type t_value
type t_imm : immediate
type t_imm64 : immediate64
type t_float64 : float64
type t_any : any
|}]

type t_void : void;;

[%%expect.type {|
type t_void : void
|}]

type t_any_mod_separable : any mod separable;;

[%%expect.type {|
type t_any_mod_separable : any separable
|}]

type t_value_or_null : value_or_null;;

[%%expect.type {|
type t_value_or_null : value_or_null
|}]

type t_value_mod_global : value mod global
type t_value_mod_local : value mod local
type t_value_mod_many : value mod many
type t_value_mod_once : value mod once
type t_value_mod_unique : value mod unique
type t_value_mod_aliased : value mod aliased
type t_value_mod_internal : value mod internal
type t_value_mod_contended : value mod contended
type t_value_mod_uncontended : value mod uncontended
type t_value_mod_portable : value mod portable
type t_value_mod_nonportable : value mod nonportable
type t_value_mod_external : value mod external_
type t_value_mod_external64 : value mod external64

[%%expect.warn {|
Line 2, characters 35-40:
2 | type t_value_mod_local : value mod local
                                       ^^^^^
Warning 211 [redundant-modifier]: This modifier is redundant
  because "local" is the default bound on its axis, so it has no effect.

Line 4, characters 34-38:
4 | type t_value_mod_once : value mod once
                                      ^^^^
Warning 211 [redundant-modifier]: This modifier is redundant
  because "once" is the default bound on its axis, so it has no effect.

Line 5, characters 36-42:
5 | type t_value_mod_unique : value mod unique
                                        ^^^^^^
Warning 211 [redundant-modifier]: This modifier is redundant
  because "unique" is the default bound on its axis, so it has no effect.

Line 7, characters 38-46:
7 | type t_value_mod_internal : value mod internal
                                          ^^^^^^^^
Warning 211 [redundant-modifier]: This modifier is redundant
  because "internal" is the default bound on its axis, so it has no effect.

Line 9, characters 41-52:
9 | type t_value_mod_uncontended : value mod uncontended
                                             ^^^^^^^^^^^
Warning 211 [redundant-modifier]: This modifier is redundant
  because "uncontended" is the default bound on its axis, so it has no effect.

Line 11, characters 41-52:
11 | type t_value_mod_nonportable : value mod nonportable
                                              ^^^^^^^^^^^
Warning 211 [redundant-modifier]: This modifier is redundant
  because "nonportable" is the default bound on its axis, so it has no effect.
|}]
[%%expect.type {|
type t_value_mod_global : value mod global
type t_value_mod_local
type t_value_mod_many : value mod many
type t_value_mod_once
type t_value_mod_unique
type t_value_mod_aliased : value mod aliased
type t_value_mod_internal
type t_value_mod_contended : value mod contended
type t_value_mod_uncontended
type t_value_mod_portable : value mod portable
type t_value_mod_nonportable
type t_value_mod_external : value mod external_
type t_value_mod_external64 : value mod external64
|}]

type t1 : float32 mod internal unique many local
type t2 : bits64 mod once external64 aliased
type t3 : immediate mod local aliased

[%%expect.warn {|
Line 1, characters 22-30:
1 | type t1 : float32 mod internal unique many local
                          ^^^^^^^^
Warning 211 [redundant-modifier]: This modifier is redundant
  because "internal" is the default bound on its axis, so it has no effect.

Line 1, characters 43-48:
1 | type t1 : float32 mod internal unique many local
                                               ^^^^^
Warning 211 [redundant-modifier]: This modifier is redundant
  because "local" is the default bound on its axis, so it has no effect.

Line 1, characters 31-37:
1 | type t1 : float32 mod internal unique many local
                                   ^^^^^^
Warning 211 [redundant-modifier]: This modifier is redundant
  because "unique" is the default bound on its axis, so it has no effect.

Line 2, characters 21-25:
2 | type t2 : bits64 mod once external64 aliased
                         ^^^^
Warning 211 [redundant-modifier]: This modifier is redundant
  because "once" is the default bound on its axis, so it has no effect.

Line 3, characters 24-29:
3 | type t3 : immediate mod local aliased
                            ^^^^^
Warning 211 [redundant-modifier]: This modifier is redundant
  because "local" is the default bound on its axis, so it has no effect.
|}]
[%%expect.type {|
type t1 : float32 mod many
type t2 : bits64 mod aliased
type t3 : immediate
|}]

type t4 : value mod local local
[%%expect.error {|
Line 1, characters 26-31:
1 | type t4 : value mod local local
                              ^^^^^
Error: The locality axis has already been specified.
|}]
[%%expect.type {|
|}]

type t5 : float64 mod global global
[%%expect.error {|
Line 1, characters 29-35:
1 | type t5 : float64 mod global global
                                 ^^^^^^
Error: The locality axis has already been specified.
|}]
[%%expect.type {|
|}]

type t6 : bits32 mod local global
[%%expect.error {|
Line 1, characters 27-33:
1 | type t6 : bits32 mod local global
                               ^^^^^^
Error: The locality axis has already been specified.
|}]
[%%expect.type {|
|}]

type t7 : bits64 mod global local
[%%expect.error {|
Line 1, characters 28-33:
1 | type t7 : bits64 mod global local
                                ^^^^^
Error: The locality axis has already been specified.
|}]
[%%expect.type {|
|}]

type t8 : value mod local many aliased contended nonportable external64 local
[%%expect.error {|
Line 1, characters 72-77:
1 | type t8 : value mod local many aliased contended nonportable external64 local
                                                                            ^^^^^
Error: The locality axis has already been specified.
|}]
[%%expect.type {|
|}]

type t9 : value mod once many
[%%expect.error {|
Line 1, characters 25-29:
1 | type t9 : value mod once many
                             ^^^^
Error: The linearity axis has already been specified.
|}]
[%%expect.type {|
|}]

type t10 : value mod contended uncontended
[%%expect.error {|
Line 1, characters 31-42:
1 | type t10 : value mod contended uncontended
                                   ^^^^^^^^^^^
Error: The contention axis has already been specified.
|}]
[%%expect.type {|
|}]

type t11 : value mod portable nonportable
[%%expect.error {|
Line 1, characters 30-41:
1 | type t11 : value mod portable nonportable
                                  ^^^^^^^^^^^
Error: The portability axis has already been specified.
|}]
[%%expect.type {|
|}]

type t12 : value mod external64 external_
[%%expect.error {|
Line 1, characters 32-41:
1 | type t12 : value mod external64 external_
                                    ^^^^^^^^^
Error: The externality axis has already been specified.
|}]
[%%expect.type {|
|}]

(* CR layouts-scannable: This test temporarily passes while the overridden
   kind modifier error is disabled. *)
type t13 : value mod maybe_null non_null
[%%expect.type {|
type t13
|}]

type t14 : value mod unique aliased
[%%expect.error {|
Line 1, characters 28-35:
1 | type t14 : value mod unique aliased
                                ^^^^^^^
Error: The uniqueness axis has already been specified.
|}]
[%%expect.type {|
|}]

type t : value mod foo
[%%expect.error {|
Line 1, characters 19-22:
1 | type t : value mod foo
                       ^^^
Error: Unrecognized modifier foo.
|}]
[%%expect.type {|
|}]

type t : value mod global unique bar
[%%expect.error {|
Line 1, characters 33-36:
1 | type t : value mod global unique bar
                                     ^^^
Error: Unrecognized modifier bar.
|}]
[%%expect.type {|
|}]

type t : value mod foobar aliased many
[%%expect.error {|
Line 1, characters 19-25:
1 | type t : value mod foobar aliased many
                       ^^^^^^
Error: Unrecognized modifier foobar.
|}]
[%%expect.type {|
|}]

type t : value mod non_null external_ fizzbuzz global
[%%expect.error {|
Line 1, characters 38-46:
1 | type t : value mod non_null external_ fizzbuzz global
                                          ^^^^^^^^
Error: Unrecognized modifier fizzbuzz.
|}]
[%%expect.type {|
|}]

(***************************************)
(* Test 1: annotation on type variable *)

let x : int as ('a: value) = 5
let x : int as ('a : immediate) = 5
let x : int as ('a : any) = 5;;
let x : int as ('a: value mod global many contended portable external_) = 5

[%%expect.type {|
val x : int
val x : int
val x : int
val x : int
|}]

let x : int as ('a : float64) = 5;;
[%%expect.error {|
Line 1, characters 16-18:
1 | let x : int as ('a : float64) = 5;;
                    ^^
Error: This alias is bound to type "int" but is used as an instance of type
         "('a : float64)"
       The layout of int is value non_pointer
         because it is the primitive type int.
       But the layout of int must be a sublayout of float64
         because of the annotation on the type variable 'a.
       Note: The layout of immediate is value non_pointer.
|}]
[%%expect.type {|
|}]

let x : (int as ('a : immediate)) list as ('b : value) = [3;4;5]
;;
[%%expect.type {|
val x : int list
|}]

let x : int list as ('a : immediate) = [3;4;5]
;;
[%%expect.error {|
Line 1, characters 21-23:
1 | let x : int list as ('a : immediate) = [3;4;5]
                         ^^
Error: This alias is bound to type "int list"
       but is used as an instance of type "('a : immediate)"
       The layout of int list is value non_float
         because it's a boxed variant type.
       But the layout of int list must be a sublayout of value non_pointer
         because of the annotation on the type variable 'a.
       Note: The layout of immediate is value non_pointer.
       Note: The kinds mutable_data, immutable_data, and sync_data have
       the layout value non_float.
|}]
[%%expect.type {|
|}]
(* CR layouts: error message could be phrased better *)

let x : int list as ('a : value mod global) = [3;4;5]
[%%expect.error {|
Line 1, characters 21-23:
1 | let x : int list as ('a : value mod global) = [3;4;5]
                         ^^
Error: This alias is bound to type "int list"
       but is used as an instance of type "('a : value mod global)"
       The kind of int list is immutable_data
         because it's a boxed variant type.
       But the kind of int list must be a subkind of value mod global
         because of the annotation on the type variable 'a.
|}]
[%%expect.type {|
|}]

(****************************************)
(* Test 2: Annotation on type parameter *)

type ('a : value) t2
type (_ : value) t2'
type t3 = int t2
type t4 = bool t2

[%%expect.type {|
type 'a t2
type _ t2'
type t3 = int t2
type t4 = bool t2
|}]

type t = string t2
;;
[%%expect.type {|
type t = string t2
|}]

type ('a : immediate) t2_imm
type (_ : immediate) t2_imm'
type t1 = int t2_imm
type t2' = bool t2_imm'
type ('a : float64) t2_float64
type (_ : float64) t2_float64'
type t3 = float# t2_float64
type ('a : value mod global) t2_global
type (_ : value mod global) t2_global'
type ('a : word mod external_ many aliased) t2_complex
type (_ : word mod external_ many aliased) t2_complex'


[%%expect.type {|
type ('a : immediate) t2_imm
type (_ : immediate) t2_imm'
type t1 = int t2_imm
type t2' = bool t2_imm'
type ('a : float64) t2_float64
type (_ : float64) t2_float64'
type t3 = float# t2_float64
type ('a : value mod global) t2_global
type (_ : value mod global) t2_global'
type ('a : word mod many aliased) t2_complex
type (_ : word mod many aliased) t2_complex'
|}]

module M1 : sig
  type ('a : value) t
end = struct
  type (_ : value) t
end

module M2 : sig
  type (_ : value) t
end = struct
  type ('a : value) t
end

[%%expect.type {|
module M1 : sig type 'a t end
module M2 : sig type _ t end
|}]

module M1 : sig
  type ('a : immediate) t
end = struct
  type (_ : immediate) t
end

module M2 : sig
  type (_ : immediate) t
end = struct
  type ('a : immediate) t
end

[%%expect.type {|
module M1 : sig type ('a : immediate) t end
module M2 : sig type (_ : immediate) t end
|}]

module M1 : sig
  type ('a : value mod global) t
end = struct
  type (_ : value mod global) t
end

module M2 : sig
  type (_ : value mod global) t
end = struct
  type ('a : value mod global) t
end

[%%expect.type {|
module M1 : sig type ('a : value mod global) t end
module M2 : sig type (_ : value mod global) t end
|}]

module M1 : sig
  type ('a : word mod external_ many aliased) t
end = struct
  type (_ : word mod external_ many aliased) t
end

module M2 : sig
  type (_ : word mod external_ many aliased) t
end = struct
  type ('a : word mod external_ many aliased) t
end

[%%expect.type {|
module M1 : sig type ('a : word mod many aliased) t end
module M2 : sig type (_ : word mod many aliased) t end
|}]

type t = string t2_imm
;;
[%%expect.error {|
Line 1, characters 9-15:
1 | type t = string t2_imm
             ^^^^^^
Error: This type "string" should be an instance of type "('a : immediate)"
       The layout of string is value non_float
         because it is the primitive type string.
       But the layout of string must be a sublayout of value non_pointer
         because of the definition of t2_imm at line 1, characters 0-28.
       Note: The layout of immediate is value non_pointer.
       Note: The kinds mutable_data, immutable_data, and sync_data have
       the layout value non_float.
|}]
[%%expect.type {|
|}]

type t = string t2_global
;;
[%%expect.error {|
Line 1, characters 9-15:
1 | type t = string t2_global
             ^^^^^^
Error: This type "string" should be an instance of type "('a : value mod global)"
       The kind of string is immutable_data
         because it is the primitive type string.
       But the kind of string must be a subkind of value mod global
         because of the definition of t2_global at line 8, characters 0-38.
|}]
[%%expect.type {|
|}]

type u : word mod aliased many external_
type t = u t2_complex
;;
[%%expect.type {|
type u : word mod many aliased
type t = u t2_complex
|}]

let f : 'a t2_imm -> 'a t2_imm = fun x -> x
let f : 'a t2_global -> 'a t2_global = fun x -> x
let f : 'a t2_complex -> 'a t2_complex = fun x -> x
[%%expect.type {|
val f : ('a : immediate). 'a t2_imm -> 'a t2_imm
val f : ('a : value mod global). 'a t2_global -> 'a t2_global
val f : ('a : word mod many aliased). 'a t2_complex -> 'a t2_complex
|}]

let f : ('a : immediate) t2_imm -> ('a : value) t2_imm = fun x -> x
let f : ('a : value mod global) t2_global -> ('a : value) t2_global = fun x -> x
let f : ('a : word mod external_ many aliased) t2_complex -> ('a : word) t2_complex = fun x -> x
[%%expect.type {|
val f : ('a : immediate). 'a t2_imm -> 'a t2_imm
val f : ('a : value mod global). 'a t2_global -> 'a t2_global
val f : ('a : word mod many aliased). 'a t2_complex -> 'a t2_complex
|}]

let f : ('a : value) t2_imm -> ('a : value) t2_imm = fun x -> x
let f : ('a : value) t2_global -> ('a : value) t2_global = fun x -> x
let f : ('a : word) t2_complex -> ('a : word) t2_complex = fun x -> x
[%%expect.type {|
val f : ('a : immediate). 'a t2_imm -> 'a t2_imm
val f : ('a : value mod global). 'a t2_global -> 'a t2_global
val f : ('a : word mod many aliased). 'a t2_complex -> 'a t2_complex
|}]

let f : ('a : immediate). 'a t2_imm -> 'a t2_imm = fun x -> x
let f : ('a : value mod global). 'a t2_global -> 'a t2_global = fun x -> x
let f : ('a : word mod external_ many aliased). 'a t2_complex -> 'a t2_complex = fun x -> x
[%%expect.type {|
val f : ('a : immediate). 'a t2_imm -> 'a t2_imm
val f : ('a : value mod global). 'a t2_global -> 'a t2_global
val f : ('a : word mod many aliased). 'a t2_complex -> 'a t2_complex
|}]

let f : ('a : value). 'a t2_imm -> 'a t2_imm = fun x -> x
;;
[%%expect.error {|
Line 1, characters 8-44:
1 | let f : ('a : value). 'a t2_imm -> 'a t2_imm = fun x -> x
            ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The universal type variable 'a was declared to have kind value.
       But it was inferred to have kind immediate
         because of the definition of t2_imm at line 1, characters 0-28.
|}]
[%%expect.type {|
|}]

let f : ('a : value). 'a t2_global -> 'a t2_global = fun x -> x
;;
[%%expect.error {|
Line 1, characters 8-50:
1 | let f : ('a : value). 'a t2_global -> 'a t2_global = fun x -> x
            ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The universal type variable 'a was declared to have kind value.
       But it was inferred to have kind value mod global
         because of the definition of t2_global at line 8, characters 0-38.
|}]
[%%expect.type {|
|}]

let f :
  ('a : word mod external_ many aliased). 'a t2_complex -> 'a t2_complex
  = fun x -> x
;;
[%%expect.type {|
val f : ('a : word mod many aliased). 'a t2_complex -> 'a t2_complex
|}]

type 'a t = 'a t2_imm
type 'a t = 'a t2_global
type 'a t = 'a t2_complex
[%%expect.type {|
type ('a : immediate) t = 'a t2_imm
type ('a : value mod global) t = 'a t2_global
type ('a : word mod many aliased) t = 'a t2_complex
|}]

type ('a : value) t = 'a t2_imm
type ('a : value) t = 'a t2_global
type ('a : word) t = 'a t2_complex
[%%expect.type {|
type ('a : immediate) t = 'a t2_imm
type ('a : value mod global) t = 'a t2_global
type ('a : word mod many aliased) t = 'a t2_complex
|}]

type ('a : immediate) t = 'a t2_imm
type ('a : value mod global) t = 'a t2_global
type ('a : word mod external_ many aliased) t = 'a t2_complex
[%%expect.type {|
type ('a : immediate) t = 'a t2_imm
type ('a : value mod global) t = 'a t2_global
type ('a : word mod many aliased) t = 'a t2_complex
|}]

let f : (_ : value) t2_imm -> unit = fun _ -> ()
let g : (_ : immediate) t2_imm -> unit = fun _ -> ()

let f : (_ : value) t2_global -> unit = fun _ -> ()
let g : (_ : value mod global) t2_global -> unit = fun _ -> ()

let f : (_ : word) t2_complex -> unit = fun _ -> ()
let g : (_ : word mod external_ many aliased) t2_complex -> unit = fun _ -> ()

[%%expect.type {|
val f : ('a : immediate). 'a t2_imm -> unit
val g : ('a : immediate). 'a t2_imm -> unit
val f : ('a : value mod global). 'a t2_global -> unit
val g : ('a : value mod global). 'a t2_global -> unit
val f : ('a : word mod many aliased). 'a t2_complex -> unit
val g : ('a : word mod many aliased). 'a t2_complex -> unit
|}]

let f : (_ : immediate) -> unit = fun _ -> ()
let f : (_ : value mod global) -> unit = fun _ -> ()
let f : (_ : word mod external_ many aliased) -> unit = fun _ -> ()
let g : (_ : value) -> unit = fun _ -> ()

[%%expect.type {|
val f : ('a : immediate). 'a -> unit
val f : ('a : value mod global). 'a -> unit
val f : ('a : word mod many aliased). 'a -> unit
val g : 'a -> unit
|}]

let f : (_ : immediate) -> (_ : value) = fun _ -> assert false
let g : (_ : value) -> (_ : immediate) = fun _ -> assert false

let f : (_ : value mod global) -> (_ : value) = fun _ -> assert false
let g : (_ : value) -> (_ : value mod global) = fun _ -> assert false

let f : (_ : word mod external_ many aliased) -> (_ : value) = fun _ -> assert false
let g : (_ : value) -> (_ : word mod external_ many aliased) = fun _ -> assert false

[%%expect.type {|
val f : ('a : immediate) 'b. 'a -> 'b
val g : 'a ('b : immediate). 'a -> 'b
val f : ('a : value mod global) 'b. 'a -> 'b
val g : 'a ('b : value mod global). 'a -> 'b
val f : ('a : word mod many aliased) 'b. 'a -> 'b
val g : 'a ('b : word mod many aliased). 'a -> 'b
|}]

(********************************************)
(* Test 3: Annotation on types in functions *)

let f : ('a : any) -> 'a = fun x -> x
;;
[%%expect.type {|
val f : 'a -> 'a
|}]

let f : ('a : any). 'a -> 'a = fun x -> x
;;
[%%expect.error {|
Line 1, characters 31-41:
1 | let f : ('a : any). 'a -> 'a = fun x -> x
                                   ^^^^^^^^^^
Error: This definition has type "'b -> 'b" which is less general than
         "('a : any). 'a -> 'a"
       The layout of 'a is any
         because of the annotation on the universal variable 'a.
       But the layout of 'a must be representable
         because we must know concretely how to pass a function argument.
|}]
[%%expect.type {|
|}]
(* CR layouts v2.9: This error message is not great. Check later if layout history
   is able to improve it. *)

let f : ('a : float64). 'a -> 'a = fun x -> x
;;
[%%expect.type {|
val f : ('a : float64). 'a -> 'a
|}]

(********************************************)
(* Test 4: Annotation on record field types *)

type r = { field : ('a : immediate). 'a -> 'a }
let f { field } = field 5
;;
[%%expect.type {|
type r = { field : ('a : immediate). 'a -> 'a; }
val f : r -> int
|}]

type rf = { fieldf : ('a : float64). 'a -> 'a }
let f { fieldf } = fieldf (Stdlib_upstream_compatible.Float_u.of_float 3.14);;
[%%expect.error {|
Line 2, characters 27-53:
2 | let f { fieldf } = fieldf (Stdlib_upstream_compatible.Float_u.of_float 3.14);;
                               ^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Unbound module "Stdlib_upstream_compatible"
|}]
[%%expect.type {|
type rf = { fieldf : ('a : float64). 'a -> 'a; }
|}]

type rg = { fieldg : ('a : value mod global). 'a -> 'a }
let f { fieldg } = fieldg 5;;
[%%expect.type {|
type rg = { fieldg : ('a : value mod global). 'a -> 'a; }
val f : rg -> int
|}]

type rc = { fieldc : ('a : word mod external_ many aliased). 'a -> 'a }
let f { fieldc } =
  let x : _ as (_ : word mod external_ many aliased) = assert false in
  fieldc x;;
[%%expect.type {|
type rc = { fieldc : ('a : word mod many aliased). 'a -> 'a; }
val f : ('a : word mod many aliased). rc -> 'a
|}]

let f { field } = field "hello"
;;
[%%expect.error {|
Line 1, characters 24-31:
1 | let f { field } = field "hello"
                            ^^^^^^^
Error: This constant has type "string" but an expression was expected of type
         "('a : immediate)"
       The layout of string is value non_float
         because it is the primitive type string.
       But the layout of string must be a sublayout of value non_pointer
         because of the definition of r at line 1, characters 0-47.
       Note: The layout of immediate is value non_pointer.
       Note: The kinds mutable_data, immutable_data, and sync_data have
       the layout value non_float.
|}]
[%%expect.type {|
|}]

let f { fieldg } = fieldg "hello"
;;
[%%expect.error {|
Line 1, characters 26-33:
1 | let f { fieldg } = fieldg "hello"
                              ^^^^^^^
Error: This constant has type "string" but an expression was expected of type
         "('a : value mod global)"
       The kind of string is immutable_data
         because it is the primitive type string.
       But the kind of string must be a subkind of value mod global
         because of the definition of rg at line 1, characters 0-56.
|}]
[%%expect.type {|
|}]

let f { fieldc } = fieldc "hello"
;;
[%%expect.error {|
Line 1, characters 26-33:
1 | let f { fieldc } = fieldc "hello"
                              ^^^^^^^
Error: This constant has type "string" but an expression was expected of type
         "('a : word mod many aliased)"
       The layout of string is value non_float
         because it is the primitive type string.
       But the layout of string must be a sublayout of word
         because of the definition of rc at line 1, characters 0-71.
       Note: The kinds mutable_data, immutable_data, and sync_data have
       the layout value non_float.
|}]
[%%expect.type {|
|}]

let r = { field = fun x -> x }
let r = { field = Fun.id }
;;
[%%expect.type {|
val r : r
val r : r
|}]

let r = { field = fun (type (a : immediate)) (x : a) -> x }
let r = { field = fun (type (a : value mod global)) (x : a) -> x }
;;
[%%expect.type {|
val r : r
val r : r
|}]

let r = { field = fun (type (a : value)) (x : a) -> x }
;;
[%%expect.type {|
val r : r
|}]

type r_value = { field : 'a. 'a -> 'a }
let r = { field = fun (type a : immediate) (x : a) -> x }

[%%expect.error {|
Line 2, characters 18-55:
2 | let r = { field = fun (type a : immediate) (x : a) -> x }
                      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This field value has type "'b -> 'b" which is less general than
         "'a. 'a -> 'a"
       The layout of 'a is value
         because of the definition of r_value at line 1, characters 0-39.
       But the layout of 'a must be a sublayout of value non_pointer
         because of the annotation on the abstract type declaration for a.
       Note: The layout of immediate is value non_pointer.
|}]
[%%expect.type {|
type r_value = { field : 'a. 'a -> 'a; }
|}]
(* CR layouts v1.5: that's a pretty awful error message *)

let r = { field = fun (type a : value mod global) (x : a) -> x }
[%%expect.error {|
Line 1, characters 18-62:
1 | let r = { field = fun (type a : value mod global) (x : a) -> x }
                      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This field value has type "'b -> 'b" which is less general than
         "'a. 'a -> 'a"
       The kind of 'a is value
         because of the definition of r_value at line 1, characters 0-39.
       But the kind of 'a must be a subkind of value mod global
         because of the annotation on the abstract type declaration for a.
|}]
[%%expect.type {|
|}]
(* CR layouts v1.5: that's a pretty awful error message *)

type ('a : immediate) t_imm

type s = { f : ('a : value). 'a -> 'a u }
and 'a u = 'a t_imm

[%%expect.error {|
Line 3, characters 15-39:
3 | type s = { f : ('a : value). 'a -> 'a u }
                   ^^^^^^^^^^^^^^^^^^^^^^^^
Error: Layout mismatch in final type declaration consistency check.
       This is most often caused by the fact that type inference is not
       clever enough to propagate layouts through variables in different
       declarations. It is also not clever enough to produce a good error
       message, so we'll say this instead:
         The layout of 'a is value
           because of the annotation on the universal variable 'a.
         But the layout of 'a must be a sublayout of value non_pointer
           because of the definition of t_imm at line 1, characters 0-27.
         Note: The layout of immediate is value non_pointer.
       A good next step is to add a layout annotation on a parameter to
       the declaration where this error is reported.
|}]
[%%expect.type {|
type ('a : immediate) t_imm
|}]
(* CR layouts v1.5: the location on that message is wrong. But it's hard
   to improve, because it comes from re-checking typedtree, where we don't
   have locations any more. I conjecture the same location problem exists
   when constraints aren't satisfied. *)

type ('a : value mod global) t_global

type s = { f : ('a : value). 'a -> 'a u }
and 'a u = 'a t_global
[%%expect.error {|
Line 3, characters 15-39:
3 | type s = { f : ('a : value). 'a -> 'a u }
                   ^^^^^^^^^^^^^^^^^^^^^^^^
Error: Layout mismatch in final type declaration consistency check.
       This is most often caused by the fact that type inference is not
       clever enough to propagate layouts through variables in different
       declarations. It is also not clever enough to produce a good error
       message, so we'll say this instead:
         The kind of 'a is value
           because of the annotation on the universal variable 'a.
         But the kind of 'a must be a subkind of value mod global
           because of the definition of t_global at line 1, characters 0-37.
       A good next step is to add a layout annotation on a parameter to
       the declaration where this error is reported.
|}]
[%%expect.type {|
type ('a : value mod global) t_global
|}]

type ('a : word mod external_ many aliased) t_complex

type s = { f : ('a : word mod external_ many aliased). 'a -> 'a u }
and 'a u = 'a t_complex
[%%expect.type {|
type ('a : word mod many aliased) t_complex
type s = { f : ('a : word mod many aliased). 'a -> 'a u; }
and ('a : word mod many aliased) u = 'a t_complex
|}]

(********************)
(* Test 5: newtypes *)

let f = fun (type (a : value)) (x : a) -> x
;;
[%%expect.type {|
val f : 'a -> 'a
|}]

let f = fun (type (a : immediate)) (x : a) -> x
;;
[%%expect.type {|
val f : ('a : immediate). 'a -> 'a
|}]

let f = fun (type (a : float64)) (x : a) -> x
;;
[%%expect.type {|
val f : ('a : float64). 'a -> 'a
|}]

let f = fun (type (a : value mod global)) (x : a) -> x
;;
[%%expect.type {|
val f : ('a : value mod global). 'a -> 'a
|}]

let f = fun (type (a : word mod external_ many aliased)) (x : a) -> x
;;
[%%expect.type {|
val f : ('a : word mod many aliased). 'a -> 'a
|}]

let f = fun (type (a : any)) (x : a) -> x
;;
[%%expect.error {|
Line 1, characters 29-36:
1 | let f = fun (type (a : any)) (x : a) -> x
                                 ^^^^^^^
Error: This pattern matches values of type "a"
       but a pattern was expected which matches values of type
         "('a : '_representable_layout_1)"
       The layout of a is any
         because of the annotation on the abstract type declaration for a.
       But the layout of a must be representable
         because we must know concretely how to pass a function argument.
|}]
[%%expect.type {|
|}]

(****************************************)
(* Test 6: abstract universal variables *)

let f : type (a : value). a -> a = fun x -> x
;;
[%%expect.type {|
val f : 'a -> 'a
|}]

let f : type (a : immediate). a -> a = fun x -> x
;;
[%%expect.type {|
val f : ('a : immediate). 'a -> 'a
|}]

let f : type (a : float64). a -> a = fun x -> x
;;
[%%expect.type {|
val f : ('a : float64). 'a -> 'a
|}]

let f : type (a : value mod global). a -> a = fun x -> x
;;
[%%expect.type {|
val f : ('a : value mod global). 'a -> 'a
|}]

let f : type (a : word mod external_ many aliased). a -> a = fun x -> x
;;
[%%expect.type {|
val f : ('a : word mod many aliased). 'a -> 'a
|}]

let f : type (a : any). a -> a = fun x -> x
;;
[%%expect.error {|
Line 1, characters 33-43:
1 | let f : type (a : any). a -> a = fun x -> x
                                     ^^^^^^^^^^
Error: Function arguments and returns must be representable.
       The layout of a is any
         because of the annotation on the abstract type declaration for a.
       But the layout of a must be representable
         because we must know concretely how to pass a function argument.
|}]
[%%expect.type {|
|}]

(**************************************************)
(* Test 7: Defaulting universal variable to value *)

module type S = sig
  val f : 'a. 'a t2_imm -> 'a t2_imm
end
;;
[%%expect.error {|
Line 2, characters 10-36:
2 |   val f : 'a. 'a t2_imm -> 'a t2_imm
              ^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The universal type variable 'a was defaulted to have kind value.
       But it was inferred to have kind immediate
         because of the definition of t2_imm at line 1, characters 0-28.
|}]
[%%expect.type {|
|}]

let f : 'a. 'a t2_imm -> 'a t2_imm = fun x -> x

[%%expect.error {|
Line 1, characters 8-34:
1 | let f : 'a. 'a t2_imm -> 'a t2_imm = fun x -> x
            ^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The universal type variable 'a was defaulted to have kind value.
       But it was inferred to have kind immediate
         because of the definition of t2_imm at line 1, characters 0-28.
|}]
[%%expect.type {|
|}]

(********************************************)
(* Test 8: Annotation on universal variable *)

module type S = sig
  val f : ('a : value). 'a t2 -> 'a t2
end
;;
[%%expect.type {|
module type S = sig val f : 'a t2 -> 'a t2 end
|}]

module type S = sig
  val f : ('a : value). 'a t2_imm -> 'a t2_imm
end
;;
[%%expect.error {|
Line 2, characters 10-46:
2 |   val f : ('a : value). 'a t2_imm -> 'a t2_imm
              ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The universal type variable 'a was declared to have kind value.
       But it was inferred to have kind immediate
         because of the definition of t2_imm at line 1, characters 0-28.
|}]
[%%expect.type {|
|}]

module type S = sig
  val f : ('a : value). 'a t2_global -> 'a t2_global
end
;;
[%%expect.error {|
Line 2, characters 10-52:
2 |   val f : ('a : value). 'a t2_global -> 'a t2_global
              ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The universal type variable 'a was declared to have kind value.
       But it was inferred to have kind value mod global
         because of the definition of t2_global at line 8, characters 0-38.
|}]
[%%expect.type {|
|}]

module type S = sig
  val f : ('a : value). 'a t2_complex -> 'a t2_complex
end
;;
[%%expect.error {|
Line 2, characters 24-26:
2 |   val f : ('a : value). 'a t2_complex -> 'a t2_complex
                            ^^
Error: This type "('a : value)" should be an instance of type
         "('b : word mod many aliased)"
       The layout of 'a is value
         because of the annotation on the universal variable 'a.
       But the layout of 'a must overlap with word
         because of the definition of t2_complex at line 10, characters 0-54.
|}]
[%%expect.type {|
|}]

module type S = sig
  val f : ('a : word mod aliased many external_). 'a t2_complex -> 'a t2_complex
end
;;
[%%expect.type {|
module type S =
  sig
    val f : ('a : word mod many aliased). 'a t2_complex -> 'a t2_complex
  end
|}]

module type S = sig
  val f : 'a t2_imm -> 'a t2_imm
  val g : ('a : immediate). 'a t2_imm -> 'a t2_imm
end
;;
[%%expect.type {|
module type S =
  sig
    val f : ('a : immediate). 'a t2_imm -> 'a t2_imm
    val g : ('a : immediate). 'a t2_imm -> 'a t2_imm
  end
|}]

module type S = sig
  val f : 'a t2_float64 -> 'a t2_float64
  val g : ('a : float64). 'a t2_float64 -> 'a t2_float64
end
;;
[%%expect.type {|
module type S =
  sig
    val f : ('a : float64). 'a t2_float64 -> 'a t2_float64
    val g : ('a : float64). 'a t2_float64 -> 'a t2_float64
  end
|}]

module type S = sig
  val f : 'a t2_global -> 'a t2_global
  val g : ('a : value mod global). 'a t2_global -> 'a t2_global
end
;;
[%%expect.type {|
module type S =
  sig
    val f : ('a : value mod global). 'a t2_global -> 'a t2_global
    val g : ('a : value mod global). 'a t2_global -> 'a t2_global
  end
|}]

module type S = sig
  val f : ('a : word mod external_ many aliased) t2_complex -> 'a t2_complex
  val g : ('a : word mod external_ many aliased). 'a t2_complex -> 'a t2_complex
  val h : ('a : word mod external_ many aliased). 'a t2_complex -> 'a t2_complex
end
;;
[%%expect.type {|
module type S =
  sig
    val f : ('a : word mod many aliased). 'a t2_complex -> 'a t2_complex
    val g : ('a : word mod many aliased). 'a t2_complex -> 'a t2_complex
    val h : ('a : word mod many aliased). 'a t2_complex -> 'a t2_complex
  end
|}]

(************************************************************)
(* Test 9: Annotation on universal in polymorphic parameter *)

let f (x : ('a : value). 'a -> 'a) = x "string", x 5

[%%expect.type {|
val f : ('a. 'a -> 'a) -> string * int
|}]

let f (x : ('a : word mod external_ many aliased). 'a -> 'a) =
  let native_int : nativeint_u = assert false in
  x native_int

[%%expect.type {|
val f : (('a : word mod many aliased). 'a -> 'a) -> nativeint_u
|}]

let f (x : ('a : immediate). 'a -> 'a) = x "string"

[%%expect.error {|
Line 1, characters 43-51:
1 | let f (x : ('a : immediate). 'a -> 'a) = x "string"
                                               ^^^^^^^^
Error: This constant has type "string" but an expression was expected of type
         "('a : immediate)"
       The layout of string is value non_float
         because it is the primitive type string.
       But the layout of string must be a sublayout of value non_pointer
         because of the annotation on the universal variable 'a.
       Note: The layout of immediate is value non_pointer.
       Note: The kinds mutable_data, immutable_data, and sync_data have
       the layout value non_float.
|}]
[%%expect.type {|
|}]

let f (x : ('a : value mod global). 'a -> 'a) = x "string"

[%%expect.error {|
Line 1, characters 50-58:
1 | let f (x : ('a : value mod global). 'a -> 'a) = x "string"
                                                      ^^^^^^^^
Error: This constant has type "string" but an expression was expected of type
         "('a : value mod global)"
       The kind of string is immutable_data
         because it is the primitive type string.
       But the kind of string must be a subkind of value mod global
         because of the annotation on the universal variable 'a.
|}]
[%%expect.type {|
|}]

(**************************************)
(* Test 10: Annotation of record type *)

type t_value : value
[%%expect.type {|
type t_value
|}]

type t = { x : int }
let f (x : t) : _ as (_ : value) = x
[%%expect.type {|
type t = { x : int; }
val f : t -> t
|}]

type t : value = { x : t_value }
[%%expect.type {|
type t = { x : t_value; }
|}]

type t : value mod global = { x : int}
[%%expect.error {|
Line 1, characters 0-38:
1 | type t : value mod global = { x : int}
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is immutable_data
         because it's a boxed record type.
       But the kind of type "t" must be a subkind of value mod global
         because of the annotation on the declaration of the type t.
|}]
[%%expect.type {|
|}]

type t : any mod portable = { x : float }
[%%expect.type {|
type t = { x : float; }
|}]

type t = { x : int } [@@unboxed]
let f (x : t) : _ as (_ : immediate) = x
[%%expect.type {|
type t = { x : int; } [@@unboxed]
val f : t -> t
|}]

type t : value = { x : int } [@@unboxed]
let f (x : t) : _ as (_ : immediate) = x
[%%expect.type {|
type t = { x : int; } [@@unboxed]
val f : t -> t
|}]

type t : immediate = { x : int } [@@unboxed]
let f (x : t) : _ as (_ : immediate) = x
[%%expect.type {|
type t = { x : int; } [@@unboxed]
val f : t -> t
|}]

type t : value mod global = { x : t_value }
[%%expect.error {|
Line 1, characters 0-43:
1 | type t : value mod global = { x : t_value }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is immutable_data with t_value
         because it's a boxed record type.
       But the kind of type "t" must be a subkind of value mod global
         because of the annotation on the declaration of the type t.
|}]
[%%expect.type {|
|}]

type t : value mod aliased = { x : t_value }
[%%expect.error {|
Line 1, characters 0-44:
1 | type t : value mod aliased = { x : t_value }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is immutable_data with t_value
         because it's a boxed record type.
       But the kind of type "t" must be a subkind of value mod aliased
         because of the annotation on the declaration of the type t.
|}]
[%%expect.type {|
|}]

type t : value mod many = { x : t_value }
[%%expect.error {|
Line 1, characters 0-41:
1 | type t : value mod many = { x : t_value }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is immutable_data with t_value
         because it's a boxed record type.
       But the kind of type "t" must be a subkind of value mod many
         because of the annotation on the declaration of the type t.
|}]
[%%expect.type {|
|}]

type t : value mod portable = { x : t_value }
[%%expect.error {|
Line 1, characters 0-45:
1 | type t : value mod portable = { x : t_value }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is immutable_data with t_value
         because it's a boxed record type.
       But the kind of type "t" must be a subkind of value mod portable
         because of the annotation on the declaration of the type t.
|}]
[%%expect.type {|
|}]

type t : value mod contended = { x : t_value }
[%%expect.error {|
Line 1, characters 0-46:
1 | type t : value mod contended = { x : t_value }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is immutable_data with t_value
         because it's a boxed record type.
       But the kind of type "t" must be a subkind of value mod contended
         because of the annotation on the declaration of the type t.
|}]
[%%expect.type {|
|}]

type t : value mod shareable = { x : t_value }
[%%expect.error {|
Line 1, characters 0-46:
1 | type t : value mod shareable = { x : t_value }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is immutable_data with t_value
         because it's a boxed record type.
       But the kind of type "t" must be a subkind of value mod shareable
         because of the annotation on the declaration of the type t.
|}]
[%%expect.type {|
|}]

type t : value mod shared = { x : t_value }
[%%expect.error {|
Line 1, characters 0-43:
1 | type t : value mod shared = { x : t_value }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is immutable_data with t_value
         because it's a boxed record type.
       But the kind of type "t" must be a subkind of value mod shared
         because of the annotation on the declaration of the type t.
|}]
[%%expect.type {|
|}]

type t : value mod reading = { x : t_value }
[%%expect.error {|
Line 1, characters 0-44:
1 | type t : value mod reading = { x : t_value }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is immutable_data with t_value
         because it's a boxed record type.
       But the kind of type "t" must be a subkind of value mod reading
         because of the annotation on the declaration of the type t.
|}]
[%%expect.type {|
|}]

type t : value mod read = { x : t_value }
[%%expect.error {|
Line 1, characters 0-41:
1 | type t : value mod read = { x : t_value }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is immutable_data with t_value
         because it's a boxed record type.
       But the kind of type "t" must be a subkind of value mod read
         because of the annotation on the declaration of the type t.
|}]
[%%expect.type {|
|}]

type t : value mod read corrupted = { x : t_value }
[%%expect.error {|
Line 1, characters 0-51:
1 | type t : value mod read corrupted = { x : t_value }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is immutable_data with t_value
         because it's a boxed record type.
       But the kind of type "t" must be a subkind of value mod read corrupted
         because of the annotation on the declaration of the type t.
|}]
[%%expect.type {|
|}]

type t : value mod immutable corrupted = { x : t_value }
[%%expect.error {|
Line 1, characters 0-56:
1 | type t : value mod immutable corrupted = { x : t_value }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is immutable_data with t_value
         because it's a boxed record type.
       But the kind of type "t" must be a subkind of
           value mod immutable corrupted
         because of the annotation on the declaration of the type t.
|}]
[%%expect.type {|
|}]

type t : value mod external_ = { x : t_value }
[%%expect.error {|
Line 1, characters 0-46:
1 | type t : value mod external_ = { x : t_value }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is immutable_data with t_value
         because it's a boxed record type.
       But the kind of type "t" must be a subkind of value mod external_
         because of the annotation on the declaration of the type t.
|}]
[%%expect.type {|
|}]

(***************************************)
(* Test 11: Annotation of variant type *)

type t = Foo of int
let f (x : t) : _ as (_ : value) = x
[%%expect.type {|
type t = Foo of int
val f : t -> t
|}]

type t : value = Foo of t_value
[%%expect.type {|
type t = Foo of t_value
|}]

type t : value mod global = Foo of int
[%%expect.error {|
Line 1, characters 0-38:
1 | type t : value mod global = Foo of int
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is immutable_data
         because it's a boxed variant type.
       But the kind of type "t" must be a subkind of value mod global
         because of the annotation on the declaration of the type t.
|}]
[%%expect.type {|
|}]

type t : any mod portable = Foo of float
[%%expect.type {|
type t = Foo of float
|}]

type t = Foo | Bar
let f (x : t) : _ as (_ : immediate) = x
[%%expect.type {|
type t = Foo | Bar
val f : t -> t
|}]

type t : value = Foo | Bar
let f (x : t) : _ as (_ : immediate) = x
[%%expect.type {|
type t = Foo | Bar
val f : t -> t
|}]

type t : immediate = Foo | Bar
let f (x : t) : _ as (_ : immediate) = x
[%%expect.type {|
type t = Foo | Bar
val f : t -> t
|}]

type t = Foo of int [@@unboxed]
let f (x : t) : _ as (_ : immediate) = x
[%%expect.type {|
type t = Foo of int [@@unboxed]
val f : t -> t
|}]

type t : value = Foo of int [@@unboxed]
let f (x : t) : _ as (_ : immediate) = x
[%%expect.type {|
type t = Foo of int [@@unboxed]
val f : t -> t
|}]

type t : immediate = Foo of int [@@unboxed]
let f (x : t) : _ as (_ : immediate) = x
[%%expect.type {|
type t = Foo of int [@@unboxed]
val f : t -> t
|}]

type t : value mod global = Foo of t_value
[%%expect.error {|
Line 1, characters 0-42:
1 | type t : value mod global = Foo of t_value
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is immutable_data with t_value
         because it's a boxed variant type.
       But the kind of type "t" must be a subkind of value mod global
         because of the annotation on the declaration of the type t.
|}]
[%%expect.type {|
|}]

type t : value mod aliased = Foo of t_value
[%%expect.error {|
Line 1, characters 0-43:
1 | type t : value mod aliased = Foo of t_value
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is immutable_data with t_value
         because it's a boxed variant type.
       But the kind of type "t" must be a subkind of value mod aliased
         because of the annotation on the declaration of the type t.
|}]
[%%expect.type {|
|}]

type t : value mod many = Foo of t_value
[%%expect.error {|
Line 1, characters 0-40:
1 | type t : value mod many = Foo of t_value
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is immutable_data with t_value
         because it's a boxed variant type.
       But the kind of type "t" must be a subkind of value mod many
         because of the annotation on the declaration of the type t.
|}]
[%%expect.type {|
|}]

type t : value mod portable = Foo of t_value
[%%expect.error {|
Line 1, characters 0-44:
1 | type t : value mod portable = Foo of t_value
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is immutable_data with t_value
         because it's a boxed variant type.
       But the kind of type "t" must be a subkind of value mod portable
         because of the annotation on the declaration of the type t.
|}]
[%%expect.type {|
|}]

type t : value mod contended = Foo of t_value
[%%expect.error {|
Line 1, characters 0-45:
1 | type t : value mod contended = Foo of t_value
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is immutable_data with t_value
         because it's a boxed variant type.
       But the kind of type "t" must be a subkind of value mod contended
         because of the annotation on the declaration of the type t.
|}]
[%%expect.type {|
|}]

type t : value mod external_ = Foo of t_value
[%%expect.error {|
Line 1, characters 0-45:
1 | type t : value mod external_ = Foo of t_value
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t" is immutable_data with t_value
         because it's a boxed variant type.
       But the kind of type "t" must be a subkind of value mod external_
         because of the annotation on the declaration of the type t.
|}]
[%%expect.type {|
|}]

(***************************************)
(* Test 12: Annotation on private type *)

type t = private int
let f (x : t) : _ as (_ : immediate) = x
[%%expect.type {|
type t = private int
val f : t -> t
|}]

type t : value = private int
let f (x : t) : _ as (_ : immediate) = x
[%%expect.type {|
type t = private int
val f : t -> t
|}]
(* CR layouts v2.8: This should fail since t is nominative. Internal ticket 5119. *)

type t : immediate = private int
let f (x : t) : _ as (_ : immediate) = x
[%%expect.type {|
type t = private int
val f : t -> t
|}]

type t : bits64 mod portable aliased
type u = private t
let f (x : t) : _ as (_ : bits64 mod portable aliased) = x
[%%expect.type {|
type t : bits64 mod aliased portable
type u = private t
val f : t -> t
|}]

type t : bits64 mod portable aliased
type u : bits64 = private t
let f (x : t) : _ as (_ : bits64 mod portable aliased) = x
[%%expect.type {|
type t : bits64 mod aliased portable
type u = private t
val f : t -> t
|}]
(* CR layouts v2.8: This should fail since u is nominative. Internal ticket 5119. *)

type t : bits64 mod portable aliased
type u : bits64 mod portable aliased = private t
let f (x : t) : _ as (_ : bits64 mod portable aliased) = x
[%%expect.type {|
type t : bits64 mod aliased portable
type u = private t
val f : t -> t
|}]

type t : float64 mod global portable
type u : bits64 mod global portable = private t
[%%expect.error {|
Line 2, characters 0-47:
2 | type u : bits64 mod global portable = private t
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The layout of type "t" is float64
         because of the definition of t at line 1, characters 0-36.
       But the layout of type "t" must be a sublayout of bits64
         because of the definition of u at line 2, characters 0-47.
|}]
[%%expect.type {|
type t : float64 mod global portable
|}]

type t : value
type u : value mod global = private t
[%%expect.error {|
Line 2, characters 0-37:
2 | type u : value mod global = private t
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t/2" is value
         because of the definition of t at line 1, characters 0-14.
       But the kind of type "t/2" must be a subkind of value mod global
         because of the definition of u at line 2, characters 0-37.
|}]
[%%expect.type {|
type t
|}]

type t : value
type u : value mod aliased = private t
[%%expect.error {|
Line 2, characters 0-38:
2 | type u : value mod aliased = private t
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t/3" is value
         because of the definition of t at line 1, characters 0-14.
       But the kind of type "t/3" must be a subkind of value mod aliased
         because of the definition of u at line 2, characters 0-38.
|}]
[%%expect.type {|
type t
|}]

type t : value
type u : value mod many = private t
[%%expect.error {|
Line 2, characters 0-35:
2 | type u : value mod many = private t
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t/4" is value
         because of the definition of t at line 1, characters 0-14.
       But the kind of type "t/4" must be a subkind of value mod many
         because of the definition of u at line 2, characters 0-35.
|}]
[%%expect.type {|
type t
|}]

type t : value
type u : value mod portable = private t
[%%expect.error {|
Line 2, characters 0-39:
2 | type u : value mod portable = private t
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t/5" is value
         because of the definition of t at line 1, characters 0-14.
       But the kind of type "t/5" must be a subkind of value mod portable
         because of the definition of u at line 2, characters 0-39.
|}]
[%%expect.type {|
type t
|}]

type t : value
type u : value mod contended = private t
[%%expect.error {|
Line 2, characters 0-40:
2 | type u : value mod contended = private t
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t/6" is value
         because of the definition of t at line 1, characters 0-14.
       But the kind of type "t/6" must be a subkind of value mod contended
         because of the definition of u at line 2, characters 0-40.
|}]
[%%expect.type {|
type t
|}]

type t : value
type u : value mod external_ = private t
[%%expect.error {|
Line 2, characters 0-40:
2 | type u : value mod external_ = private t
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "t/7" is value
         because of the definition of t at line 1, characters 0-14.
       But the kind of type "t/7" must be a subkind of value mod external_
         because of the definition of u at line 2, characters 0-40.
|}]
[%%expect.type {|
type t
|}]

(**************************************)
(* Test 13: Parsing & pretty-printing *)

let f (type a : value) (x : a) = x
let f (type a : immediate) (x : a) = x
let f (type a : value mod global) (x : a) = x
let f (type a : immediate mod global) (x : a) = x
let f (type a : word mod external_ many aliased) (x : a) = x

[%%expect.type {|
val f : 'a -> 'a
val f : ('a : immediate). 'a -> 'a
val f : ('a : value mod global). 'a -> 'a
val f : ('a : immediate). 'a -> 'a
val f : ('a : word mod many aliased). 'a -> 'a
|}]

let f = fun (type a : value) (x : a) -> x
let f = fun (type a : immediate) (x : a) -> x
let f = fun (type a : value mod global) (x : a) -> x
let f = fun (type a : immediate mod global) (x : a) -> x
let f = fun (type a : word mod external_ many aliased) (x : a) -> x

[%%expect.type {|
val f : 'a -> 'a
val f : ('a : immediate). 'a -> 'a
val f : ('a : value mod global). 'a -> 'a
val f : ('a : immediate). 'a -> 'a
val f : ('a : word mod many aliased). 'a -> 'a
|}]

let o = object
  method m : type (a : value). a -> a = fun x -> x
end
let o = object
  method m : type (a : immediate). a -> a = fun x -> x
end
let o = object
  method m : type (a : value mod global). a -> a = fun x -> x
end
let o = object
  method m : type (a : immediate mod global). a -> a = fun x -> x
end
let o = object
  method m : type (a : word mod external_ many aliased). a -> a = fun x -> x
end

[%%expect.type {|
val o : < m : 'a. 'a -> 'a >
val o : < m : ('a : immediate). 'a -> 'a >
val o : < m : ('a : value mod global). 'a -> 'a >
val o : < m : ('a : immediate). 'a -> 'a >
val o : < m : ('a : word mod many aliased). 'a -> 'a >
|}]

let f : type (a : value). a -> a = fun x -> x
let f : type (a : immediate). a -> a = fun x -> x
let f : type (a : value mod global). a -> a = fun x -> x
let f : type (a : immediate mod global). a -> a = fun x -> x
let f : type (a : word mod external_ many aliased). a -> a = fun x -> x

[%%expect.type {|
val f : 'a -> 'a
val f : ('a : immediate). 'a -> 'a
val f : ('a : value mod global). 'a -> 'a
val f : ('a : immediate). 'a -> 'a
val f : ('a : word mod many aliased). 'a -> 'a
|}]

let f x =
  let (g @ local) (type a : value) (x : a) = x in
  g x [@nontail]

let f x =
  let (g @ local) (type a : immediate) (x : a) = x in
  g x [@nontail]

let f x =
  let (g @ local) (type a : value mod global) (x : a) = x in
  g x [@nontail]

let f x =
  let (g @ local) (type a : immediate mod global) (x : a) = x in
  g x [@nontail]

let f x =
  let (g @ local) (type a : word mod external_ many aliased) (x : a) = x in
  g x [@nontail]

[%%expect.type {|
val f : 'a -> 'a
val f : ('a : immediate). 'a -> 'a
val f : ('a : value mod global). 'a -> 'a
val f : ('a : immediate). 'a -> 'a
val f : ('a : word mod many aliased). 'a -> 'a
|}]

let f = fun x y (type (a : value)) (z : a) -> z
let f = fun x y (type (a : immediate)) (z : a) -> z
let f = fun x y (type (a : value mod global)) (z : a) -> z
let f = fun x y (type (a : immediate mod global)) (z : a) -> z
let f = fun x y (type (a : word mod external_ many aliased)) (z : a) -> z

[%%expect.type {|
val f : 'b -> ('c -> 'a -> 'a) @ local
val f : 'b 'c ('a : immediate). 'b -> ('c -> 'a -> 'a) @ local
val f : 'b 'c ('a : value mod global). 'b -> ('c -> 'a -> 'a) @ local
val f : 'b 'c ('a : immediate). 'b -> ('c -> 'a -> 'a) @ local
val f : 'b 'c ('a : word mod many aliased). 'b -> ('c -> 'a -> 'a) @ local
|}]

let f = fun x y (type a : value) (z : a) -> z
let f = fun x y (type a : immediate) (z : a) -> z
let f = fun x y (type a : value mod global) (z : a) -> z
let f = fun x y (type a : immediate mod global) (z : a) -> z
let f = fun x y (type a : word mod external_ many aliased) (z : a) -> z

[%%expect.type {|
val f : 'b -> ('c -> 'a -> 'a) @ local
val f : 'b 'c ('a : immediate). 'b -> ('c -> 'a -> 'a) @ local
val f : 'b 'c ('a : value mod global). 'b -> ('c -> 'a -> 'a) @ local
val f : 'b 'c ('a : immediate). 'b -> ('c -> 'a -> 'a) @ local
val f : 'b 'c ('a : word mod many aliased). 'b -> ('c -> 'a -> 'a) @ local
|}]
(* CR layouts: canonicalizing the order of quantification here
   would reduce wibbles in error messages *)

external f : ('a : value). 'a -> 'a = "%identity"
external f : ('a : immediate). 'a -> 'a = "%identity"
external f : ('a : value mod global). 'a -> 'a = "%identity"
external f : ('a : immediate mod global). 'a -> 'a = "%identity"
external f : ('a : word mod external_ many aliased). 'a -> 'a = "%identity"

[%%expect.type {|
external f : 'a -> 'a = "%identity"
external f : ('a : immediate). 'a -> 'a = "%identity"
external f : ('a : value mod global). 'a -> 'a = "%identity"
external f : ('a : immediate). 'a -> 'a = "%identity"
external f : ('a : word mod many aliased). 'a -> 'a = "%identity"
|}]


type (_ : any) t2_any
exception E : ('a : value) ('b : any). 'b t2_any * 'a list -> exn
exception E : ('a : immediate) ('b : any). 'b t2_any * 'a list -> exn
exception E : ('a : value mod global) ('b : any). 'b t2_any * 'a list -> exn
exception E : ('a : immediate mod global) ('b : any). 'b t2_any * 'a list -> exn

[%%expect.type {|
type (_ : any) t2_any
exception E : ('b : any) 'a. 'b t2_any * 'a list -> exn
exception E : ('b : any) ('a : immediate). 'b t2_any * 'a list -> exn
exception E : ('b : any) ('a : value mod global). 'b t2_any * 'a list -> exn
exception E : ('b : any) ('a : immediate). 'b t2_any * 'a list -> exn
|}]

let f (x : ('a : value). 'a -> 'a) = x 3, x true
let f (x : ('a : immediate). 'a -> 'a) = x 3, x true
let f (x : ('a : value mod global). 'a -> 'a) = x 3, x true
let f (x : ('a : immediate mod global). 'a -> 'a) = x 3, x true

[%%expect.type {|
val f : ('a. 'a -> 'a) -> int * bool
val f : (('a : immediate). 'a -> 'a) -> int * bool
val f : (('a : value mod global). 'a -> 'a) -> int * bool
val f : (('a : immediate). 'a -> 'a) -> int * bool
|}]

type _ a = Mk : [> ] * ('a : value) -> int a
type _ a = Mk : [> ] * ('a : immediate) -> int a
type _ a = Mk : [> ] * ('a : value mod global) -> int a
type _ a = Mk : [> ] * ('a : immediate mod global) -> int a

[%%expect.type {|
type _ a = Mk : [>  ] * 'a -> int a
type _ a = Mk : ('a : immediate). [>  ] * 'a -> int a
type _ a = Mk : ('a : value mod global). [>  ] * 'a -> int a
type _ a = Mk : ('a : immediate). [>  ] * 'a -> int a
|}]

let f_imm : ('a : immediate). 'a -> 'a = fun x -> x

[%%expect.type {|
val f_imm : ('a : immediate). 'a -> 'a
|}]

let f_val : ('a : value). 'a -> 'a = fun x -> f_imm x

[%%expect.error {|
Line 1, characters 37-53:
1 | let f_val : ('a : value). 'a -> 'a = fun x -> f_imm x
                                         ^^^^^^^^^^^^^^^^
Error: This definition has type "'b -> 'b" which is less general than
         "'a. 'a -> 'a"
       The layout of 'a is value
         because of the annotation on the universal variable 'a.
       But the layout of 'a must be a sublayout of value non_pointer
         because of the definition of f_imm at line 1, characters 4-9.
       Note: The layout of immediate is value non_pointer.
|}]
[%%expect.type {|
|}]

type (_ : value) g =
  | A : ('a : value). 'a g
  | B : ('a : immediate). 'a g
  | C : ('a : value mod global). 'a g
  | D : ('a : immediate mod global). 'a g

[%%expect.type {|
type _ g =
    A : 'a g
  | B : ('a : immediate). 'a g
  | C : ('a : value mod global). 'a g
  | D : ('a : immediate). 'a g
|}]

type t = int as (_ : value)
type t = int as (_ : immediate)
type t = int as (_ : value mod global)
type t = int as (_ : immediate mod global)
type t = nativeint_u as (_ : word mod external_ many aliased)

[%%expect.type {|
type t = int
type t = int
type t = int
type t = int
type t = nativeint_u
|}]

(*********************************************************)
(* Test 14: annotation on existential variable in unpack *)
type packed = T : ('a : float64) . 'a -> packed

let f p =
  match p with
  | T (type (a : float64)) (_ : a) -> ()

[%%expect.type {|
type packed = T : ('a : float64). 'a -> packed
val f : packed -> unit
|}]

type ('a : value) boxed = Box of 'a

let bad p =
  match p with
  | T (type (a : float64)) (x : a) -> Box x
[%%expect.error {|
Line 5, characters 42-43:
5 |   | T (type (a : float64)) (x : a) -> Box x
                                              ^
Error: The value "x" has type "a" but an expression was expected of type
         "('a : value)"
       The layout of a is float64
         because of the annotation on the existential variable a.
       But the layout of a must be a value layout
         because of the definition of boxed at line 1, characters 0-35.
|}]
[%%expect.type {|
type 'a boxed = Box of 'a
|}]
