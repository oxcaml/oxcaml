(* TEST
 flags = "-extension layouts_alpha -extension layout_poly_alpha";
 flags += " -w -53";
 flags += " -principal";
 oxpect;
*)

(* From testsuite/tests/typing-layouts-box/kind_basics.ml (expect test, the
   variant with flags "-extension layouts_alpha -extension layout_poly_alpha"),
   with -principal, as the expect tool also runs it: the items of it that reach
   code that no other test in stage 1 reaches, converted to oxpect. *)

type t : (bits8 & bits8) addressable box
type ok = t nf_req
[%%expect.error {|
File "_", line 1, characters 12-18:
Error: Unbound type constructor nf_req
|}]
type bad = t np_req
[%%expect.error {|
File "_", line 1, characters 13-19:
Error: Unbound type constructor np_req
|}]

type t : (any & value) box
type bad = t v_req
[%%expect.error {|
File "_", line 1, characters 13-18:
Error: Unbound type constructor v_req
|}]

(* [box] is monotonic *)
type ('a : any box) any_box_req
type t : bits8 box
type ok = t any_box_req

(* Not all [value]s are box *)
type bad = string any_box_req
[%%expect.error {|
File "_", line 1, characters 11-17:
Error: This type string should be an instance of type ('a : any box)
       The layout of string is value non_float
         because it is the primitive type string.
       But the layout of string must be a sublayout of any box
         because of the definition of any_box_req at file "<phrase_5>", line 1, characters 0-31.
       Note: The kinds mutable_data, immutable_data, and sync_data have
       the layout value non_float.
|}]

(* [any box] is not treated as poly by [@layout_poly]. (Observable as this
   binding of [%identity] then fails the "same arg/return layout" check.) *)
external magic : ('a : any) ('b : any box). 'a -> 'b = "%identity"
[@@layout_poly]
[%%expect.error {|
File "_", line 1, characters 17-52:
Error: The primitive [%identity] is used in an invalid declaration.
       The declaration contains argument/return types with the wrong layout.
|}]

kind_ k
type t : k box
[%%expect.error {|
File "_", line 1, characters 11-14:
Error: The kind constructor box cannot yet be applied to the abstract kind k.
|}]

(* No kind for ['a] can give ['a or_null] a box kind *)
type 'a w = 'a or_null any_box_req
[%%expect.error {|
File "_", line 1, characters 12-22:
Error: This type 'a or_null should be an instance of type ('b : any box)
       The layout of 'a or_null is value_or_null
         because it is the primitive type or_null.
       But the layout of 'a or_null must be a sublayout of any box
         because of the definition of any_box_req at file "<phrase_5>", line 1, characters 0-31.
|}]

(**** Scannable axes of [_ box or_null] ****)

(* [or_null] preserves contents-implied [non_pointer]/[non_pointer64] *)
type ('a : value_or_null non_pointer) vonp_req
type ('a : value_or_null non_pointer64) vonp64_req
type t8 : bits8 box
type t32 : bits32 box
type ok = t8 or_null vonp_req
type ok = t32 or_null vonp64_req
type bad = t32 or_null vonp_req
[%%expect.error {|
File "_", line 1, characters 11-22:
Error: This type t32 or_null should be an instance of type
         ('a : value_or_null non_pointer)
       The layout of t32 or_null is value_or_null
         because it is the primitive type or_null.
       But the layout of t32 or_null must be a sublayout of 
           value_or_null non_pointer
         because of the definition of vonp_req at file "<phrase_13>", line 1, characters 0-46.
|}]

(**** Test subkinding by generalizing field values ****)

(* A field value may be more general than its label, as the label's kind
   need only be a subkind of the value's *)
type pf = { f : ('f : any box). 'f -> 'f }
type pg = { f : ('g : any box non_null). 'g -> 'g }
let ok (x : pf) : pg = { f = x.f }

let bad (x : pg) : pf = { f = x.f }
[%%expect.error {|
File "_", line 1, characters 30-33:
Error: This field value has type 'a -> 'a which is less general than
         ('f : any box). 'f -> 'f
       The layout of 'a is any box
         because of the definition of pf at file "<phrase_20>", line 1, characters 0-42.
       But the layout of 'a must be a sublayout of any box non_null
         because of the definition of pg at file "<phrase_21>", line 1, characters 0-51.
|}]

(* Boxes with incomparable axes are accepted in neither direction *)
type ph = { f : ('h : any box non_float). 'h -> 'h }
let bad (x : pg) : ph = { f = x.f }
[%%expect.error {|
File "_", line 1, characters 30-33:
Error: This field value has type 'a -> 'a which is less general than
         ('h : any box non_float). 'h -> 'h
       The layout of 'a is any box non_float
         because of the definition of ph at file "<phrase_24>", line 1, characters 0-52.
       But the layout of 'a must be a sublayout of any box non_float non_null
         because of the definition of pg at file "<phrase_21>", line 1, characters 0-51.
|}]

(**** GADT refines a type to box ****)

type ('a : any) is_box = T : ('a : any box). 'a is_box

module M : sig
  type t
  val witness : t is_box
  val t : t
end = struct
  type t : float64 box
  let witness = T
  let t = Obj.magic 1.
end

let require_box (type a : any box) (_ : a) = ()

let ok () =
  let T = M.witness in
  require_box M.t

let fail () = require_box M.t
[%%expect.error {|
File "_", line 1, characters 26-29:
Error: The value M.t has type M.t but an expression was expected of type
         ('a : any box)
       The layout of M.t is value
         because of the definition of t at file "<phrase_27>", line 1, characters 2-8.
       But the layout of M.t must be a sublayout of any box
         because of the definition of require_box at file "<phrase_28>", line 1, characters 16-47.
|}]
