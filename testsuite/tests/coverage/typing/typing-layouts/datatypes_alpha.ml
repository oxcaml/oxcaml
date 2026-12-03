(* TEST
 flags = "-extension layouts_alpha";
 flags += " -w -53";
 oxpect;
*)

(* From testsuite/tests/typing-layouts/datatypes_alpha.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(* Tests for jkinds in algebraic datatypes *)

(* CR layouts v5: add mixed block restriction tests. *)
type t_void : void
[%%expect.type {|
type t_void : void
|}]
type t_any : any
[%%expect.type {|
type t_any : any
|}]
type t_value : value
[%%expect.type {|
type t_value
|}]
type t_immediate : immediate
[%%expect.type {|
type t_immediate : immediate
|}]

(***************************************************)
(* Test 1: constructor arguments may have any sort *)
type t1_void = T1_void of t_void [@immediate_all_void_constructor]
[%%expect.type {|
type t1_void = T1_void of t_void [@immediate_all_void_constructor]
|}]
type t1_value = T1_value of t_value
[%%expect.type {|
type t1_value = T1_value of t_value
|}]
type t1_immediate = T1_immediate of t_immediate
[%%expect.type {|
type t1_immediate = T1_immediate of t_immediate
|}]

type t1_mixed1 = T1_mixed1 of t_void * t_immediate
[%%expect.type {|
type t1_mixed1 = T1_mixed1 of t_void * t_immediate
|}]
type t1_mixed2 = T1_mixed2 of t_immediate * t_value * t_void
[%%expect.type {|
type t1_mixed2 = T1_mixed2 of t_immediate * t_value * t_void
|}]
type t1_mixed3 = T1_mixed3 of t_value * t_immediate
[%%expect.type {|
type t1_mixed3 = T1_mixed3 of t_value * t_immediate
|}]
;;

(*********************************************************)
(* Test 5: Allow void but not any in extensible variants *)
type t5 = ..
[%%expect.type {|
type t5 = ..
|}]

type t5 += T5_1 of t_void
[%%expect.error {|
File "_", line 1, characters 11-25:
Error: Extensible types can't have fields of unboxed type.
       Consider wrapping the unboxed fields in a record.
|}]
type t5 += T5_2 of t_value
[%%expect.type {|
type t5 += T5_2 of t_value
|}]
type t5 += T5_3 of t_immediate
[%%expect.type {|
type t5 += T5_3 of t_immediate
|}]

type t5 += T5_4 of t_void * t_immediate
[%%expect.error {|
File "_", line 1, characters 11-39:
Error: Extensible types can't have fields of unboxed type.
       Consider wrapping the unboxed fields in a record.
|}]
type t5 += T5_5 of t_immediate * t_value * t_void
[%%expect.error {|
File "_", line 1, characters 11-49:
Error: Extensible types can't have fields of unboxed type.
       Consider wrapping the unboxed fields in a record.
|}]
type t5 += T5_6 of t_value * t_immediate
[%%expect.type {|
type t5 += T5_6 of t_value * t_immediate
|}]

type t5 += T5_7 of t_any
[%%expect.error {|
File "_", line 1, characters 11-24:
Error: Constructor argument types must have a representable layout.
       The layout of t_any is any
         because of the definition of t_any at file "<phrase_1>", line 1, characters 0-16.
       But the layout of t_any must be representable
         because it's the type of an argument to an extension constructor.
|}]
;;

type t5 += T5_17 of { x : t_immediate; y : t_any }
[%%expect.error {|
File "_", line 1, characters 39-48:
Error: Record element types must have a representable layout.
       The layout of t_any is any
         because of the definition of t_any at file "<phrase_1>", line 1, characters 0-16.
       But the layout of t_any must be representable
         because it is the type of field y of an extension constructor.
|}]
;;

type ('a : immediate) imm_t
[%%expect.type {|
type ('a : immediate) imm_t
|}]
type 'a t10 = { x : 'a t10_2; y : string}
and 'a t10_2 = 'a imm_t
[%%expect.error {|
File "_", line 1, characters 20-28:
Error: Layout mismatch in final type declaration consistency check.
       This is most often caused by the fact that type inference is not
       clever enough to propagate layouts through variables in different
       declarations. It is also not clever enough to produce a good error
       message, so we'll say this instead:
         The layout of 'a is value
           because it instantiates an unannotated type parameter of t10,
           chosen to have layout value.
         But the layout of 'a must be a sublayout of value non_pointer
           because of the definition of imm_t at file "<phrase_19>", line 1, characters 0-27.
         Note: The layout of immediate is value non_pointer.
       A good next step is to add a layout annotation on a parameter to
       the declaration where this error is reported.
|}]
