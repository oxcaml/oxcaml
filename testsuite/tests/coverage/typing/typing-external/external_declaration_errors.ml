(* TEST
 flags += " -w -53";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-external/external_declaration_errors.ml, an expect test. *)

(* Errors in the types of externals. *)

(* An external is a function. *)
external f : int = "f"
[%%expect.error {|
File "_", line 1, characters 13-16:
Error: External identifiers must be functions
|}]


(* [@untagged], [@unpacked] and [@unsafe_unextended] apply to the arguments
   and result of an external, not to their components. *)
external f : (int [@untagged]) list -> unit = "f"
[%%expect.error {|
File "_", line 1, characters 14-17:
Error: The attribute @untagged should be attached to
       a direct argument or result of the primitive,
       it should not occur deeply into its type.
|}]


external f : (int [@unpacked]) list -> unit = "f"
[%%expect.error {|
File "_", line 1, characters 14-17:
Error: The attribute @unpacked should be attached to
       a direct argument or result of the primitive,
       it should not occur deeply into its type.
|}]


type ('a : any) p
[%%expect.type {|
type ('a : any) p
|}]
external f : (int8# [@unsafe_unextended]) p -> unit = "f"
[%%expect.error {|
File "_", line 1, characters 14-19:
Error: The attribute @unsafe_unextended should be attached to
       a direct argument or result of the primitive,
       it should not occur deeply into its type.
|}]


(* [@layout_poly] makes type variables of layout [any] representable, but not
   other types. *)
type t_any : any
[%%expect.type {|
type t_any : any
|}]
external f : ('a : any). 'a -> t_any = "%identity" [@@layout_poly]
[%%expect.error {|
File "_", line 1, characters 31-36:
Error: Types in an external must have a representable layout
       (locally-scoped type variables with layout 'any' are
       made representable by [@layout_poly]).
       The layout of t_any is any
         because of the definition of t_any at file "<phrase_5>", line 1, characters 0-16.
       But the layout of t_any must be representable
         because it's the type of the result of an external declaration.
|}]


(* A layout-polymorphic type variable can't be untagged: it may not be an
   immediate. *)
external f : ('a : any). ('a [@untagged]) -> unit = "f" "g" [@@layout_poly]
[%%expect.error {|
File "_", line 1, characters 26-28:
Error: Don't know how to untag this type. Only int, and
       other immediate types can be untagged.
|}]


(* Without [@layout_poly], primitives that inspect the layouts of the type
   variables in their types can't take type variables of layout [any]. *)
external len : ('a : any). 'a p -> int = "%array_length"
[%%expect.error {|
File "_", line 1, characters 15-38:
Error: The primitive %array_length doesn't work well with type variables of
       layout any. Consider using [@layout_poly].
|}]

