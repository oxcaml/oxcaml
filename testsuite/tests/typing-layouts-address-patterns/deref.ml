(* TEST
   expect;
*)

(*************************************)
(* Positions of dereference patterns *)

(* Dereference patterns in boxed tuples bind immutable addresses *)
let tuple (!^a, !^b) = #(a, b)
[%%expect{|
val tuple : 'a * 'b -> #('a addr_imm * 'b addr_imm) = <fun>
|}]

(* Addresses into boxed records have the mutability of the field *)
type r = { imm : int; mutable mut : string }
let record { imm = !^a; mut = !^b } = #(a, b)
[%%expect{|
type r = { imm : int; mutable mut : string; }
val record : r -> #(int addr_imm * string addr) = <fun>
|}]

(* Addresses below address patterns have the mutability of the address *)
let addr (&^(!^a)) = a
let addr_imm (addr_imm_ (!^a)) = a
[%%expect{|
val addr : 'a addr -> 'a addr = <fun>
val addr_imm : 'a addr_imm -> 'a addr_imm = <fun>
|}]

(* Unboxed products keep the mutability of their position *)
type ur = #{ x : int; y : string }
type r2 = { mutable u : ur }
let unboxed_tuple (addr_imm_ #(!^a, _)) = a
let unboxed_record { u = #{ x = !^a; _ } } = a
[%%expect{|
type ur = #{ x : int; y : string; }
type r2 = { mutable u : ur; }
val unboxed_tuple : #('a * 'b) addr_imm -> 'a addr_imm = <fun>
val unboxed_record : r2 -> int addr = <fun>
|}]

type u_record = { f : int } [@@unboxed]
let unboxed_record_attr (&^{ f = !^a }) = a
[%%expect{|
type u_record = { f : int; } [@@unboxed]
val unboxed_record_attr : u_record addr -> int addr = <fun>
|}]

(* Unboxed products in boxed tuples extend the position of the element *)
let unboxed_tuple_in_tuple (!^a, #(!^b, !^c)) = #(a, b, c)
let unboxed_record_in_tuple (!^a, #{ x = !^b; y = !^c }) =
  #(a, b, c)
[%%expect{|
val unboxed_tuple_in_tuple :
  'a * #('b * 'c) -> #('a addr_imm * 'b addr_imm * 'c addr_imm) = <fun>
val unboxed_record_in_tuple :
  'a * ur -> #('a addr_imm * int addr_imm * string addr_imm) = <fun>
|}]

(* Positions extend through nested unboxed products *)
type nested_inner = #{ ni : string; nj : int }
type nested = { mutable nest : #(nested_inner * int) }
let nested_unboxed { nest = #(#{ ni = !^a; _ }, _) } = a
let nested_unboxed_in_tuple (_, #(_, { f = !^a })) = a
[%%expect{|
type nested_inner = #{ ni : string; nj : int; }
type nested = { mutable nest : #(nested_inner * int); }
val nested_unboxed : nested -> string addr = <fun>
val nested_unboxed_in_tuple : 'a * #('b * u_record) -> int addr_imm = <fun>
|}]

(* Aliases, constraints and local opens are transparent *)
let transparent ((!^a as b), (!^c : int), Stdlib.(!^d)) =
  #(a, b, c, d)
[%%expect{|
val transparent :
  'a * int * 'b -> #('a addr_imm * 'a * int addr_imm * 'b addr_imm) = <fun>
|}]

(* Dereference patterns are not allowed at the top level... *)
let top (!^a) = a
[%%expect{|
Line 1, characters 8-13:
1 | let top (!^a) = a
            ^^^^^
Error: Dereference patterns must match a value stored in a record,
       a tuple or at an address.
|}]

(* ...including in unboxed products at the top level *)
let top_unboxed_tuple (#(!^a, _) : #(int * int)) = a
[%%expect{|
Line 1, characters 25-28:
1 | let top_unboxed_tuple (#(!^a, _) : #(int * int)) = a
                             ^^^
Error: Dereference patterns must match a value stored in a record,
       a tuple or at an address.
|}]

let top_unboxed_record (#{ x = !^a; _ } : ur) = a
[%%expect{|
Line 1, characters 31-34:
1 | let top_unboxed_record (#{ x = !^a; _ } : ur) = a
                                   ^^^
Error: Dereference patterns must match a value stored in a record,
       a tuple or at an address.
|}]

let top_unboxed_record_attr ({ f = !^a } : u_record) = a
[%%expect{|
Line 1, characters 35-38:
1 | let top_unboxed_record_attr ({ f = !^a } : u_record) = a
                                       ^^^
Error: Dereference patterns must match a value stored in a record,
       a tuple or at an address.
|}]

(* Constructors, lazy and arrays don't have positions for their arguments *)
let constr (&^(Some (!^a))) = a
[%%expect{|
Line 1, characters 20-25:
1 | let constr (&^(Some (!^a))) = a
                        ^^^^^
Error: Dereference patterns must match a value stored in a record,
       a tuple or at an address.
|}]

let variant (`A (!^a), _) = a
[%%expect{|
Line 1, characters 16-21:
1 | let variant (`A (!^a), _) = a
                    ^^^^^
Error: Dereference patterns must match a value stored in a record,
       a tuple or at an address.
|}]

let lazy_ (lazy (!^a), _) = a
[%%expect{|
Line 1, characters 16-21:
1 | let lazy_ (lazy (!^a), _) = a
                    ^^^^^
Error: Dereference patterns must match a value stored in a record,
       a tuple or at an address.
|}]

let array (&^[| !^a |]) = a
[%%expect{|
Line 1, characters 16-19:
1 | let array (&^[| !^a |]) = a
                    ^^^
Error: Dereference patterns must match a value stored in a record,
       a tuple or at an address.
|}]

(* Neither do unboxed constructors. *)
type u_constr = U of string [@@unboxed]
let unboxed_constr_attr (U (!^a), _) = a
[%%expect{|
type u_constr = U of string [@@unboxed]
Line 2, characters 27-32:
2 | let unboxed_constr_attr (U (!^a), _) = a
                               ^^^^^
Error: Dereference patterns must match a value stored in a record,
       a tuple or at an address.
|}]

type mut_or_null = { mutable mon : string or_null }
let or_null { mon = This (!^a) } = a
[%%expect{|
type mut_or_null = { mutable mon : string or_null; }
Line 2, characters 25-30:
2 | let or_null { mon = This (!^a) } = a
                             ^^^^^
Error: Dereference patterns must match a value stored in a record,
       a tuple or at an address.
|}]

(* Or-patterns don't propagate the position... *)
let or_ ((!^a | !^a), _) = a
[%%expect{|
Line 1, characters 10-13:
1 | let or_ ((!^a | !^a), _) = a
              ^^^
Error: Dereference patterns must match a value stored in a record,
       a tuple or at an address.
|}]

(* ...but are fine around the container *)
let or_around ((`A as x), !^a | (`B as x), !^a) = #(x, a)
[%%expect{|
val or_around : [< `A | `B ] * 'a -> #([> `A | `B ] * 'a addr_imm) = <fun>
|}]

(* Dereference patterns must bind a variable *)
let bad_addr (!^(addr_imm_ x), _) = x
[%%expect{|
Line 1, characters 16-29:
1 | let bad_addr (!^(addr_imm_ x), _) = x
                    ^^^^^^^^^^^^^
Error: Dereference patterns must bind a variable, as in "!^x".
|}]

let bad_alias (!^(a as b), _) = #(a, b)
[%%expect{|
Line 1, characters 17-25:
1 | let bad_alias (!^(a as b), _) = #(a, b)
                     ^^^^^^^^
Error: Dereference patterns must bind a variable, as in "!^x".
|}]

let bad_constr (!^(Some a), _) = a
[%%expect{|
Line 1, characters 18-26:
1 | let bad_constr (!^(Some a), _) = a
                      ^^^^^^^^
Error: Dereference patterns must bind a variable, as in "!^x".
|}]

(* Not even a wildcard *)
let bad_wildcard (!^_, _) = ()
[%%expect{|
Line 1, characters 20-21:
1 | let bad_wildcard (!^_, _) = ()
                        ^
Error: Dereference patterns must bind a variable, as in "!^x".
|}]

(* In particular, dereference patterns can't be nested *)
let nested (!^(!^a), _) = a
[%%expect{|
Line 1, characters 14-19:
1 | let nested (!^(!^a), _) = a
                  ^^^^^
Error: Dereference patterns must bind a variable, as in "!^x".
|}]

let below_address &^ !^a = a
[%%expect{|
val below_address : 'a addr -> 'a addr = <fun>
|}]

(* In expressions, [&^] and [!^] are still ordinary operators *)
let operators x y =
  let ( &^ ) a b = a land lnot b in
  let ( !^ ) a = a + 1 in
  !^x &^ y &^ !^y
[%%expect{|
val operators : int -> int -> int = <fun>
|}]

(*************************************************************)
(* Restrictions on the path to the position, as for indices *)

(* Records whose fields are stored flat are not supported... *)
type float_record = { x : float; y : float }
let float_record { x = !^a; _ } = a
[%%expect{|
type float_record = { x : float; y : float; }
Line 2, characters 19-20:
2 | let float_record { x = !^a; _ } = a
                       ^
Error: Dereference patterns do not support float records.
|}]

type float_array_record = { fa : float# } [@@represent_as_float_array]
let float_array_record { fa = !^a } = a
[%%expect{|
type float_array_record = { fa : float#; }
Line 2, characters 25-27:
2 | let float_array_record { fa = !^a } = a
                             ^^
Error: Dereference patterns do not support [@@represent_as_float_array] records.
|}]

(* ...but mixed records are *)
type mixed_record = { s : string; i : float# }
let mixed_record { i = !^a; _ } = a
[%%expect{|
type mixed_record = { s : string; i : float#; }
val mixed_record : mixed_record -> float# addr_imm = <fun>
|}]

(* ...and so are mixed tuples *)
let mixed_tuple ((!^a : string), (!^b : float#)) = #(a, b)
[%%expect{|
val mixed_tuple : string * float# -> #(string addr_imm * float# addr_imm) =
  <fun>
|}]

(* ...including tuples of unboxed floats *)
let float_tuple ((!^a, !^b) : float# * float#) = #(a, b)
[%%expect{|
val float_tuple : float# * float# -> #(float# addr_imm * float# addr_imm) =
  <fun>
|}]

(* Inlined records are not supported *)
type inlined = I of { i : string }
let inlined (I { i = !^a }) = a
[%%expect{|
type inlined = I of { i : string; }
Line 2, characters 17-18:
2 | let inlined (I { i = !^a }) = a
                     ^
Error: Dereference patterns do not support inlined records.
|}]

(* Atomic fields are not supported *)
type atomic = { mutable at : int [@atomic] }
let atomic { at = !^a } = a
[%%expect{|
type atomic = { mutable at : int [@atomic]; }
Line 2, characters 13-15:
2 | let atomic { at = !^a } = a
                 ^^
Error: Dereference patterns do not support atomic fields.
|}]

(* Polymorphic fields are not supported *)
type poly = { poly : 'a. 'a -> 'a }
let poly { poly = !^a } = a
[%%expect{|
type poly = { poly : 'a. 'a -> 'a; }
Line 2, characters 11-15:
2 | let poly { poly = !^a } = a
               ^^^^
Error: Dereference patterns do not support polymorphic record fields
       (here "poly").
|}]

(* Private types need to respect mutability *)
module Private : sig
  type t = private { p : string; mutable pm : string }
  type unboxed = private #{ pu : string; other : string }
  type attr_unboxed = private { pa : string } [@@unboxed]
end = struct
  type t = { p : string; mutable pm : string }
  type unboxed = #{ pu : string; other : string }
  type attr_unboxed = { pa : string } [@@unboxed]
end
type has_private =
  { mutable mu : Private.unboxed; mutable ma : Private.attr_unboxed }
[%%expect{|
module Private :
  sig
    type t = private { p : string; mutable pm : string; }
    type unboxed = private #{ pu : string; other : string; }
    type attr_unboxed = private { pa : string; } [@@unboxed]
  end
type has_private = {
  mutable mu : Private.unboxed;
  mutable ma : Private.attr_unboxed;
}
|}]

let private_imm { Private.p = !^a; _ } = a
[%%expect{|
val private_imm : Private.t -> string addr_imm = <fun>
|}]

let private_mut { Private.pm = !^a; _ } = a
[%%expect{|
Line 1, characters 18-28:
1 | let private_mut { Private.pm = !^a; _ } = a
                      ^^^^^^^^^^
Error: Dereference patterns do not support private types in mutable positions.
|}]

(* CR address-patterns: these should be rejected, as they allow mutating the
   contents of private types. *)
let private_unboxed { mu = #{ Private.pu = !^a; _ }; _ } = a
[%%expect{|
val private_unboxed : has_private -> string addr = <fun>
|}]

let private_attr_unboxed { ma = { Private.pa = !^a }; _ } = a
[%%expect{|
val private_attr_unboxed : has_private -> string addr = <fun>
|}]

(* Addresses to (rather than through) values of private types are fine *)
let to_private { mu = !^a; _ } = a
[%%expect{|
val to_private : has_private -> Private.unboxed addr = <fun>
|}]

(* Non-default modalities are not supported... *)
type global_field = { g : string @@ global }
let global_field { g = !^a } = a
[%%expect{|
type global_field = { g : string @@ global; }
Line 2, characters 23-26:
2 | let global_field { g = !^a } = a
                           ^^^
Error: Dereference patterns do not yet support non-default modalities. In particular,
       immutable elements must have the identity modality, but this is aliased.
|}]

(* ...including along unboxed paths *)
type unboxed_global = #{ ug : string @@ global; other : string }
type contains_unboxed_global = { u : unboxed_global }
let unboxed_global { u = #{ ug = !^a; _ } } = a
[%%expect{|
type unboxed_global = #{ ug : string @@ global; other : string; }
type contains_unboxed_global = { u : unboxed_global; }
Line 3, characters 33-36:
3 | let unboxed_global { u = #{ ug = !^a; _ } } = a
                                     ^^^
Error: Dereference patterns do not yet support non-default modalities. In particular,
       immutable elements must have the identity modality, but this is aliased.
|}]

type unboxed_attr_global = { uag : string @@ global } [@@unboxed]
type contains_unboxed_attr_global = { ua : unboxed_attr_global }
let unboxed_attr_global { ua = { uag = !^a } } = a
[%%expect{|
type unboxed_attr_global = { uag : string @@ global; } [@@unboxed]
type contains_unboxed_attr_global = { ua : unboxed_attr_global; }
Line 3, characters 39-42:
3 | let unboxed_attr_global { ua = { uag = !^a } } = a
                                           ^^^
Error: Dereference patterns do not yet support non-default modalities. In particular,
       immutable elements must have the identity modality, but this is aliased.
|}]

(* ...at any depth *)
type contains_nested_unboxed_global = { nu : #(int * unboxed_global) }
let nested_unboxed_global { nu = #(_, #{ ug = !^a; _ }) } = a
[%%expect{|
type contains_nested_unboxed_global = { nu : #(int * unboxed_global); }
Line 2, characters 46-49:
2 | let nested_unboxed_global { nu = #(_, #{ ug = !^a; _ }) } = a
                                                  ^^^
Error: Dereference patterns do not yet support non-default modalities. In particular,
       immutable elements must have the identity modality, but this is aliased.
|}]

(* Non-default modalities are fine if they compose to the default *)
type 'a global_u = #{ gu : 'a @@ global; other_gu : int }
type 'a mut_local = { mutable ml : 'a global_u @@ local }
let composed { ml = #{ gu = !^a; _ } } = a
[%%expect{|
type 'a global_u = #{ gu : 'a @@ global; other_gu : int; }
type 'a mut_local = { mutable ml : 'a global_u @@ local; }
val composed : 'a mut_local -> 'a addr = <fun>
|}]

type unboxed_contended = #{ uc : string ref @@ contended; other_c : string }
type contains_unboxed_contended_mut = { mutable umc : unboxed_contended }
let unboxed_contended_mut { umc = #{ uc = !^a; _ } } = a
[%%expect{|
type unboxed_contended = #{ uc : string ref @@ contended; other_c : string; }
type contains_unboxed_contended_mut = { mutable umc : unboxed_contended; }
Line 3, characters 42-45:
3 | let unboxed_contended_mut { umc = #{ uc = !^a; _ } } = a
                                              ^^^
Error: Dereference patterns do not yet support non-default modalities. In particular,
       mutable elements must have the identity modality, but this is contended.
|}]

(*********)
(* Modes *)

let use_global_addr_imm : ('a : any). 'a addr_imm @ global -> unit =
  fun _ -> ()
let use_global_addr : ('a : any). 'a addr @ global -> unit = fun _ -> ()
[%%expect{|
val use_global_addr_imm : ('a : any). 'a addr_imm -> unit = <fun>
val use_global_addr : ('a : any). 'a addr -> unit = <fun>
|}]

(* The address has the mode of the container... *)
let bad_local (t : string * string @ local) =
  match t with (!^a, _) -> use_global_addr_imm a
[%%expect{|
Line 2, characters 47-48:
2 |   match t with (!^a, _) -> use_global_addr_imm a
                                                   ^
Error: This value is "local" to the parent region
         because it is an address derived from the value at line 2, characters 15-23
         which is "local" to the parent region.
       However, the highlighted expression is expected to be "global".
|}]

(* ...not the mode of the value at the position, which is global here *)
type mutable_field = { mutable m : string }
let bad_mutable (r : mutable_field @ local) =
  match r with { m = !^a } -> use_global_addr a
[%%expect{|
type mutable_field = { mutable m : string; }
Line 3, characters 46-47:
3 |   match r with { m = !^a } -> use_global_addr a
                                                  ^
Error: This value is "local" to the parent region
         because it is an address derived from the value at line 3, characters 15-26
         which is "local" to the parent region.
       However, the highlighted expression is expected to be "global".
|}]

let bad_local_addr (t : string addr @ local) =
  match t with &^(!^a) -> use_global_addr a
[%%expect{|
Line 2, characters 42-43:
2 |   match t with &^(!^a) -> use_global_addr a
                                              ^
Error: This value is "local" to the parent region
         because it is an address derived from the value at line 2, characters 15-22
         which is "local" to the parent region.
       However, the highlighted expression is expected to be "global".
|}]

(* Addresses into a tuple expression have the mode of the tuple *)
let bad_escaping_addr (x : string @ local) (y : string) =
  match (x, y) with (!^_a, !^b) -> b
[%%expect{|
Line 2, characters 35-36:
2 |   match (x, y) with (!^_a, !^b) -> b
                                       ^
Error: This value is "local"
         because it is an address derived from the value at line 2, characters 20-31
         which is "local"
         because it is allocated at line 2, characters 8-14 containing data
         which is "local" to the parent region
         because it is a tuple that contains the expression at line 2, characters 9-10
         which is "local" to the parent region.
       However, the highlighted expression is expected to be "local" to the parent region or "global"
         because it is a function return value.
         Hint: Use exclave_ to return a local value.
|}]

(**************)
(* Uniqueness *)

let use_addr_imm : ('a : any). 'a addr_imm -> unit = fun _ -> ()
let use_addr : ('a : any). 'a addr -> unit = fun _ -> ()
let use_aliased : 'a -> unit = fun _ -> ()
let consume : 'a @ unique -> unit = fun _ -> ()
let consume_addr_imm : ('a : any). 'a addr_imm @ unique -> unit =
  fun _ -> ()
let consume_addr : ('a : any). 'a addr @ unique -> unit = fun _ -> ()
[%%expect{|
val use_addr_imm : ('a : any). 'a addr_imm -> unit = <fun>
val use_addr : ('a : any). 'a addr -> unit = <fun>
val use_aliased : 'a -> unit = <fun>
val consume : 'a @ unique -> unit = <fun>
val consume_addr_imm : ('a : any). 'a addr_imm @ unique -> unit = <fun>
val consume_addr : ('a : any). 'a addr @ unique -> unit = <fun>
|}]

(* An address is part of its container... *)
let bad_consume_then_use (r : mutable_field @ unique) =
  match r with { m = !^a } -> consume r; use_addr a
[%%expect{|
Line 2, characters 50-51:
2 |   match r with { m = !^a } -> consume r; use_addr a
                                                      ^
Error: This value is used here, but it has already been used as unique at:
Line 2, characters 38-39:
2 |   match r with { m = !^a } -> consume r; use_addr a
                                          ^

|}]

(* ...but taking it doesn't use the container *)
let ok_consume (r : mutable_field @ unique) =
  match r with { m = !^_a } -> consume r
[%%expect{|
val ok_consume : mutable_field @ unique -> unit = <fun>
|}]

(* Addresses taken through an address are part of that address *)
let bad_consume_addr (t : string addr @ unique) =
  match t with &^(!^a) -> consume_addr t; use_addr a
[%%expect{|
Line 2, characters 51-52:
2 |   match t with &^(!^a) -> consume_addr t; use_addr a
                                                       ^
Error: This value is used here, but it has already been used as unique at:
Line 2, characters 39-40:
2 |   match t with &^(!^a) -> consume_addr t; use_addr a
                                           ^

|}]

(* Records in mutable fields are independent of the outer record... *)
type inner = { f : string }
type outer_mut = { mutable om : inner }
type outer_imm = { oi : inner }
let ok_boxed_in_mutable (r : outer_mut @ unique) =
  match r with { om = { f = !^a } } -> consume r; use_addr_imm a
[%%expect{|
type inner = { f : string; }
type outer_mut = { mutable om : inner; }
type outer_imm = { oi : inner; }
val ok_boxed_in_mutable : outer_mut @ unique -> unit = <fun>
|}]

(* ...but records in immutable fields are part of it *)
let bad_boxed_in_immutable (r : outer_imm @ unique) =
  match r with { oi = { f = !^a } } -> use_addr_imm a; consume r
[%%expect{|
Line 2, characters 63-64:
2 |   match r with { oi = { f = !^a } } -> use_addr_imm a; consume r
                                                                   ^
Error: This value is used here as unique,
       but part of it has already been used at:
Line 2, characters 52-53:
2 |   match r with { oi = { f = !^a } } -> use_addr_imm a; consume r
                                                        ^

|}]

(* An address owns the value at its position *)
type imm_field = { imm : string }
let bad_consume_value (r : imm_field @ unique) =
  match r with { imm = !^a as y } -> consume y; use_addr_imm a
[%%expect{|
type imm_field = { imm : string; }
Line 3, characters 61-62:
3 |   match r with { imm = !^a as y } -> consume y; use_addr_imm a
                                                                 ^
Error: This value is used here, but it has already been used as unique at:
Line 3, characters 45-46:
3 |   match r with { imm = !^a as y } -> consume y; use_addr_imm a
                                                 ^

|}]

(* Loading from an address gives the value at the position *)
type outer = { o : inner; n : int }
let bad_load_and_value (r : outer @ unique) =
  match r with
  | { o = !^a as v; _ } ->
    (match a with addr_imm_ { f = f1 } -> consume f1);
    (match v with { f } -> consume f)
[%%expect{|
type outer = { o : inner; n : int; }
Line 6, characters 35-36:
6 |     (match v with { f } -> consume f)
                                       ^
Error: This value is used here, but it has already been used as unique at:
Line 5, characters 50-52:
5 |     (match a with addr_imm_ { f = f1 } -> consume f1);
                                                      ^^

|}]

(* Addresses are independent of the values at other positions... *)
type imm_fields = { g1 : string; g2 : string }
let ok_sibling_field (r : imm_fields @ unique) =
  match r with { g1 = !^a; g2 = y } -> consume y; use_addr_imm a
[%%expect{|
type imm_fields = { g1 : string; g2 : string; }
val ok_sibling_field : imm_fields @ unique -> unit = <fun>
|}]

(* ...and of addresses of other positions *)
let ok_two_fields (r : imm_fields @ unique) =
  match r with
  | { g1 = !^a; g2 = !^b } -> consume_addr_imm a; consume_addr_imm b
[%%expect{|
val ok_two_fields : imm_fields @ unique -> unit = <fun>
|}]

let ok_two_tuple_elements (t : (string * string) @ unique) =
  let (!^a, !^b) = t in
  consume_addr_imm a; consume_addr_imm b
[%%expect{|
val ok_two_tuple_elements : string * string @ unique -> unit = <fun>
|}]

(* Unboxed accesses are tracked like projections *)
type imm_pair = { p : #(string * string) }
let ok_sibling_unboxed_tuple (r : imm_pair @ unique) =
  match r with { p = #(!^a, y) } -> consume y; use_addr_imm a
[%%expect{|
type imm_pair = { p : #(string * string); }
val ok_sibling_unboxed_tuple : imm_pair @ unique -> unit = <fun>
|}]

let bad_same_unboxed_tuple (r : imm_pair @ unique) =
  match r with { p = #(!^a as y, _) } -> consume y; use_addr_imm a
[%%expect{|
Line 2, characters 65-66:
2 |   match r with { p = #(!^a as y, _) } -> consume y; use_addr_imm a
                                                                     ^
Error: This value is used here, but it has already been used as unique at:
Line 2, characters 49-50:
2 |   match r with { p = #(!^a as y, _) } -> consume y; use_addr_imm a
                                                     ^

|}]

type ub = #{ u1 : string; u2 : string }
type ub_field = { ubf : ub }
let ok_sibling_unboxed_record (r : ub_field @ unique) =
  match r with
  | { ubf = #{ u1 = !^a; u2 = y } } -> consume y; use_addr_imm a
[%%expect{|
type ub = #{ u1 : string; u2 : string; }
type ub_field = { ubf : ub; }
val ok_sibling_unboxed_record : ub_field @ unique -> unit = <fun>
|}]

let bad_same_unboxed_record (r : ub_field @ unique) =
  match r with
  | { ubf = #{ u1 = !^a; _ } as y } -> consume y.#u1; use_addr_imm a
[%%expect{|
Line 3, characters 67-68:
3 |   | { ubf = #{ u1 = !^a; _ } as y } -> consume y.#u1; use_addr_imm a
                                                                       ^
Error: This value is used here, but it has already been used as unique at:
Line 3, characters 47-52:
3 |   | { ubf = #{ u1 = !^a; _ } as y } -> consume y.#u1; use_addr_imm a
                                                   ^^^^^

|}]

type ub_attr = { uba : string } [@@unboxed]
type ub_attr_field = { ubaf : ub_attr }
let bad_same_unboxed_record_attr (r : ub_attr_field @ unique) =
  match r with
  | { ubaf = { uba = !^a as y } } -> consume y; use_addr_imm a
[%%expect{|
type ub_attr = { uba : string; } [@@unboxed]
type ub_attr_field = { ubaf : ub_attr; }
Line 5, characters 61-62:
5 |   | { ubaf = { uba = !^a as y } } -> consume y; use_addr_imm a
                                                                 ^
Error: This value is used here, but it has already been used as unique at:
Line 5, characters 45-46:
5 |   | { ubaf = { uba = !^a as y } } -> consume y; use_addr_imm a
                                                 ^

|}]

(* Nested unboxed accesses are tracked like nested projections *)
type nested_pair = { np : #(ub * string) }
let ok_siblings_nested (r : nested_pair @ unique) =
  match r with
  | { np = #(#{ u1 = !^a; u2 = y }, z) } ->
    consume y; consume z; consume_addr_imm a
[%%expect{|
type nested_pair = { np : #(ub * string); }
val ok_siblings_nested : nested_pair @ unique -> unit = <fun>
|}]

let bad_same_nested (r : nested_pair @ unique) =
  match r with
  | { np = #(#{ u1 = !^a; _ } as w, _) } -> consume w.#u1; use_addr_imm a
[%%expect{|
Line 3, characters 72-73:
3 |   | { np = #(#{ u1 = !^a; _ } as w, _) } -> consume w.#u1; use_addr_imm a
                                                                            ^
Error: This value is used here, but it has already been used as unique at:
Line 3, characters 52-57:
3 |   | { np = #(#{ u1 = !^a; _ } as w, _) } -> consume w.#u1; use_addr_imm a
                                                        ^^^^^

|}]

(* Addresses into a tuple expression are identified with its components... *)
let bad_tuple_expr (x : string @ unique) =
  match (x, 0) with
  | (!^a, _) -> consume x; (match a with addr_imm_ y -> use_aliased y)
[%%expect{|
Line 3, characters 68-69:
3 |   | (!^a, _) -> consume x; (match a with addr_imm_ y -> use_aliased y)
                                                                        ^
Error: This value is used here, but it has already been used as unique at:
Line 3, characters 24-25:
3 |   | (!^a, _) -> consume x; (match a with addr_imm_ y -> use_aliased y)
                            ^

|}]

let ok_tuple_expr (x : string @ unique) (y : string @ unique) =
  match (x, y) with
  | (!^a, !^b) -> consume_addr_imm a; consume_addr_imm b
[%%expect{|
val ok_tuple_expr : string @ unique -> string @ unique -> unit = <fun>
|}]

(* ...which they don't use when unused *)
let ok_tuple_expr_unused (x : string @ unique) (y : string @ unique) =
  match (x, y) with (!^_a, _) -> consume x
[%%expect{|
val ok_tuple_expr_unused : string @ unique -> string @ unique -> unit = <fun>
|}]

type tuple_u = #{ s : string }
let bad_tuple_expr_unboxed_record (x : tuple_u @ unique) (y : int) =
  match (x, y) with
  | (#{ s = !^a }, _) -> consume_addr_imm a; consume x
[%%expect{|
type tuple_u = #{ s : string; }
Line 4, characters 53-54:
4 |   | (#{ s = !^a }, _) -> consume_addr_imm a; consume x
                                                         ^
Error: This value is used here,
       but part of it has already been used as unique at:
Line 4, characters 42-43:
4 |   | (#{ s = !^a }, _) -> consume_addr_imm a; consume x
                                              ^

|}]

(* Consuming an address prevents loading through a containing address... *)
let bad_consume_addr_then_load (r : imm_pair @ unique) =
  match r with
  | { p = !^q } ->
    (match q with addr_imm_ #(!^a, _) -> consume_addr_imm a);
    (match q with addr_imm_ #(_, y) -> consume y)
[%%expect{|
Line 5, characters 18-35:
5 |     (match q with addr_imm_ #(_, y) -> consume y)
                      ^^^^^^^^^^^^^^^^^
Error: This value is read from here,
       but it has already been used as unique at:
Line 4, characters 58-59:
4 |     (match q with addr_imm_ #(!^a, _) -> consume_addr_imm a);
                                                              ^

|}]

(* ...but reading other fields of the block is fine *)
let ok_consume_addr_then_field (r : outer @ unique) =
  match r with { o = !^a; _ } -> consume_addr_imm a; use_aliased r.n
[%%expect{|
val ok_consume_addr_then_field : outer @ unique -> unit = <fun>
|}]

let ok_consume_addr_then_wildcards (r : outer @ unique) =
  match r with
  | { o = !^a; _ } ->
    consume_addr_imm a;
    (match r with { o = _; n = _ } -> ())
[%%expect{|
val ok_consume_addr_then_wildcards : outer @ unique -> unit = <fun>
|}]

let ok_consume_addr_then_match (r : outer @ unique) =
  match r with
  | { o = !^a; _ } ->
    consume_addr_imm a; (match r with { n; _ } -> use_aliased n)
[%%expect{|
val ok_consume_addr_then_match : outer @ unique -> unit = <fun>
|}]

let ok_consume_addr_then_match_tuple (t : (string * string) @ unique) =
  match t with
  | (!^a, _) -> consume_addr_imm a; (match t with (_, y) -> consume y)
[%%expect{|
val ok_consume_addr_then_match_tuple : string * string @ unique -> unit =
  <fun>
|}]

type two_fields = { mutable f1 : string; mutable f2 : string }
let ok_consume_addr_then_set (r : two_fields @ unique) =
  match r with { f1 = !^a; _ } -> consume_addr a; r.f2 <- ""
[%%expect{|
type two_fields = { mutable f1 : string; mutable f2 : string; }
val ok_consume_addr_then_set : two_fields @ unique -> unit = <fun>
|}]

let ok_consume_addr_then_record_with (r : outer @ unique) =
  match r with
  | { o = !^a; _ } ->
    consume_addr_imm a; use_aliased { r with o = { f = "x" } }
[%%expect{|
val ok_consume_addr_then_record_with : outer @ unique -> unit = <fun>
|}]

(* An address into a mutable field owns the memory storing the field, so it
   conflicts with reading or writing the field... *)
let bad_consume_addr_then_read (r : mutable_field @ unique) =
  match r with { m = !^a } -> consume_addr a; use_aliased r.m
[%%expect{|
Line 2, characters 58-59:
2 |   match r with { m = !^a } -> consume_addr a; use_aliased r.m
                                                              ^
Error: This value is read from here,
       but it has already been used as unique at:
Line 2, characters 43-44:
2 |   match r with { m = !^a } -> consume_addr a; use_aliased r.m
                                               ^

|}]

let bad_consume_addr_then_write (r : mutable_field @ unique) =
  match r with { m = !^a } -> consume_addr a; r.m <- ""
[%%expect{|
Line 2, characters 46-47:
2 |   match r with { m = !^a } -> consume_addr a; r.m <- ""
                                                  ^
Error: This value is written to here,
       but it has already been used as unique at:
Line 2, characters 43-44:
2 |   match r with { m = !^a } -> consume_addr a; r.m <- ""
                                               ^

|}]

(* ...but writing the field only borrows that memory *)
let ok_write_then_consume_addr (r : mutable_field @ unique) =
  match r with { m = !^a } -> r.m <- ""; consume_addr a
[%%expect{|
val ok_write_then_consume_addr : mutable_field @ unique -> unit = <fun>
|}]

(* The value in a mutable field is aliased, so using it doesn't conflict with
   the address (unlike in [bad_consume_value]) *)
let ok_use_value_then_consume_addr (r : mutable_field @ unique) =
  match r with { m = !^a as y } -> use_aliased y; consume_addr a
[%%expect{|
val ok_use_value_then_consume_addr : mutable_field @ unique -> unit = <fun>
|}]

(* A record in a mutable field is aliased, and so are addresses into it *)
let bad_consume_addr_in_mutable (r : outer_mut @ unique) =
  match r with { om = { f = !^a } } -> consume_addr_imm a
[%%expect{|
Line 2, characters 56-57:
2 |   match r with { om = { f = !^a } } -> consume_addr_imm a
                                                            ^
Error: This value is "aliased"
         because it is an address derived from the value at line 2, characters 22-33
         which is "aliased"
         because it is the field "om" (with some modality) of the record at line 2, characters 15-35.
       However, the highlighted expression is expected to be "unique".
|}]

(* A functional update reads the memory of the kept fields. For a mutable
   field, the value isn't tracked, so only that memory conflicts with the
   address... *)
type mut_and_imm = { mutable mm : string; mi : string }
let bad_consume_addr_then_keep (r : mut_and_imm @ unique) =
  match r with
  | { mm = !^a; _ } -> consume_addr a; use_aliased { r with mi = "" }
[%%expect{|
type mut_and_imm = { mutable mm : string; mi : string; }
Line 4, characters 53-54:
4 |   | { mm = !^a; _ } -> consume_addr a; use_aliased { r with mi = "" }
                                                         ^
Error: This value is read from here,
       but it has already been used as unique at:
Line 4, characters 36-37:
4 |   | { mm = !^a; _ } -> consume_addr a; use_aliased { r with mi = "" }
                                        ^

|}]

(* ...but not that of the replaced fields, even if all of them are *)
let ok_consume_addr_then_replace_all (r : mut_and_imm @ unique) =
  match r with
  | { mm = !^a; _ } ->
    consume_addr a; use_aliased { r with mm = ""; mi = "" } [@warning "-23"]
[%%expect{|
val ok_consume_addr_then_replace_all : mut_and_imm @ unique -> unit = <fun>
|}]

(*************************************)
(* Exhaustiveness and other warnings *)

(* A dereference pattern at a position whose type has no values *)
type _ refute_gadt = Refute_int : int refute_gadt
let refute_deref_gadt (x : string refute_gadt * unit) =
  match x with (!^_y, ()) -> .
[%%expect{|
type _ refute_gadt = Refute_int : int refute_gadt
val refute_deref_gadt : string refute_gadt * unit -> 'a = <fun>
|}]

let unreachable_deref_gadt (x : string refute_gadt * bool) =
  match x with
  | (_, true) -> 0
  | (!^_y, false) -> 1
[%%expect{|
Line 4, characters 4-17:
4 |   | (!^_y, false) -> 1
        ^^^^^^^^^^^^^
Warning 56 [unreachable-case]: this match case is unreachable.
  Consider replacing it with a refutation case "<pat> -> ."

val unreachable_deref_gadt : string refute_gadt * bool -> int = <fun>
|}]

let refute_deref_below_addr : int addr_imm -> int =
  function addr_imm_ (!^_a) -> .
[%%expect{|
Line 2, characters 11-27:
2 |   function addr_imm_ (!^_a) -> .
               ^^^^^^^^^^^^^^^^
Error: This match case could not be refuted.
       Here is an example of a value that would reach it: "addr_imm_ _"
|}]

type refute_r = { refute_b : bool }
let refute_deref_in_field : refute_r -> int =
  function { refute_b = !^_a } -> .
[%%expect{|
type refute_r = { refute_b : bool; }
Line 3, characters 11-30:
3 |   function { refute_b = !^_a } -> .
               ^^^^^^^^^^^^^^^^^^^
Error: This match case could not be refuted.
       Here is an example of a value that would reach it: "{ _ }"
|}]

let exh_tuple x = match x with (!^_a, 0) -> 1 | (0, 1) -> 2
[%%expect{|
Line 1, characters 18-59:
1 | let exh_tuple x = match x with (!^_a, 0) -> 1 | (0, 1) -> 2
                      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "(0, 2)"

val exh_tuple : int * int -> int = <fun>
|}]

let amb_warn = function
  | (!^_a, ((Some x, _) | (_, Some x))) when x > 0 -> x
  | _ -> 1
[%%expect{|
Line 2, characters 4-39:
2 |   | (!^_a, ((Some x, _) | (_, Some x))) when x > 0 -> x
        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Warning 57 [ambiguous-var-in-pattern-guard]: Ambiguous or-pattern variables under
  guard; variable "x" appears in different places in different or-pattern
  alternatives.
  Only the first match will be used to evaluate the guard expression.
  (see manual section 13.5.4)

val amb_warn : 'a * (int option * int option) -> int = <fun>
|}]

(* Unused variables of dereference patterns are reported like those of
   aliases, unless they start with an underscore *)
let unused_deref (x : int * int) = match x with (!^a, _) -> 0
let unused_deref_underscore (x : int * int) =
  match x with (!^_a, _) -> 0
[%%expect{|
Line 1, characters 51-52:
1 | let unused_deref (x : int * int) = match x with (!^a, _) -> 0
                                                       ^
Warning 26 [unused-var]: unused variable "a".

val unused_deref : int * int -> int = <fun>
val unused_deref_underscore : int * int -> int = <fun>
|}]


(*****************************************************)
(* Alias dereference patterns [P as !^x] *)

(* They have the same positions as dereference patterns *)
let tuple_alias ((x as !^a), (_ as !^b)) = #(x, a, b)
let record_alias ({ imm = (x as !^a); mut = (y as !^b) } : r) =
  #(x, a, y, b)
[%%expect{|
val tuple_alias : 'a * 'b -> #('a * 'a addr_imm * 'b addr_imm) = <fun>
val record_alias : r -> #(int * int addr_imm * string * string addr) = <fun>
|}]

let addr_alias (&^(x as !^a)) = #(x, a)
let addr_imm_alias (addr_imm_ (x as !^a)) = #(x, a)
[%%expect{|
val addr_alias : 'a addr -> #('a * 'a addr) = <fun>
val addr_imm_alias : 'a addr_imm -> #('a * 'a addr_imm) = <fun>
|}]

let unboxed_tuple_alias (addr_imm_ #((x as !^a), _)) = #(x, a)
let unboxed_record_alias ({ u = #{ x = (x as !^a); _ } } : r2) = #(x, a)
let unboxed_record_attr_alias (&^({ f = (x as !^a) } : u_record)) =
  #(x, a)
[%%expect{|
val unboxed_tuple_alias : #('a * 'b) addr_imm -> #('a * 'a addr_imm) = <fun>
val unboxed_record_alias : r2 -> #(int * int addr) = <fun>
val unboxed_record_attr_alias : u_record addr -> #(int * int addr) = <fun>
|}]

let unboxed_tuple_in_tuple_alias ((_ as !^a), #((x as !^b), _)) =
  #(a, x, b)
let unboxed_record_in_tuple_alias
      ((_ as !^a), (#{ x = (x as !^b); _ } : ur)) =
  #(a, x, b)
[%%expect{|
val unboxed_tuple_in_tuple_alias :
  'a * #('b * 'c) -> #('a addr_imm * 'b * 'b addr_imm) = <fun>
val unboxed_record_in_tuple_alias :
  'a * ur -> #('a addr_imm * int * int addr_imm) = <fun>
|}]

let nested_unboxed_alias
      ({ nest = #(#{ ni = (x as !^a); _ }, _) } : nested) =
  #(x, a)
let nested_unboxed_in_tuple_alias
      (_, #(_, ({ f = (x as !^a) } : u_record))) =
  #(x, a)
[%%expect{|
val nested_unboxed_alias : nested -> #(string * string addr) = <fun>
val nested_unboxed_in_tuple_alias :
  'a * #('b * u_record) -> #(int * int addr_imm) = <fun>
|}]

let transparent_alias
      (((_ as !^a) as b), ((_ as !^c) : int),
       Stdlib.((_ as !^d))) =
  #(a, b, c, d)
[%%expect{|
val transparent_alias :
  'a * int * 'b -> #('a addr_imm * 'a * int addr_imm * 'b addr_imm) = <fun>
|}]

(* They are not allowed at the top level... *)
let top_alias (x as !^a) = #(x, a)
[%%expect{|
Line 1, characters 14-24:
1 | let top_alias (x as !^a) = #(x, a)
                  ^^^^^^^^^^
Error: Dereference patterns must match a value stored in a record,
       a tuple or at an address.
|}]

let top_unboxed_tuple_alias (#((_ as !^a), _) : #(int * int)) = a
[%%expect{|
Line 1, characters 31-41:
1 | let top_unboxed_tuple_alias (#((_ as !^a), _) : #(int * int)) = a
                                   ^^^^^^^^^^
Error: Dereference patterns must match a value stored in a record,
       a tuple or at an address.
|}]

let top_unboxed_record_alias (#{ x = (_ as !^a); _ } : ur) = a
[%%expect{|
Line 1, characters 37-47:
1 | let top_unboxed_record_alias (#{ x = (_ as !^a); _ } : ur) = a
                                         ^^^^^^^^^^
Error: Dereference patterns must match a value stored in a record,
       a tuple or at an address.
|}]

let top_unboxed_record_attr_alias ({ f = (_ as !^a) } : u_record) = a
[%%expect{|
Line 1, characters 41-51:
1 | let top_unboxed_record_attr_alias ({ f = (_ as !^a) } : u_record) = a
                                             ^^^^^^^^^^
Error: Dereference patterns must match a value stored in a record,
       a tuple or at an address.
|}]

(* ...nor below constructors, lazy, arrays and unboxed constructors *)
let constr_alias (&^(Some (_ as !^a))) = a
[%%expect{|
Line 1, characters 26-36:
1 | let constr_alias (&^(Some (_ as !^a))) = a
                              ^^^^^^^^^^
Error: Dereference patterns must match a value stored in a record,
       a tuple or at an address.
|}]

let variant_alias (`A (_ as !^a), _) = a
[%%expect{|
Line 1, characters 22-32:
1 | let variant_alias (`A (_ as !^a), _) = a
                          ^^^^^^^^^^
Error: Dereference patterns must match a value stored in a record,
       a tuple or at an address.
|}]

let lazy_alias (lazy (_ as !^a), _) = a
[%%expect{|
Line 1, characters 21-31:
1 | let lazy_alias (lazy (_ as !^a), _) = a
                         ^^^^^^^^^^
Error: Dereference patterns must match a value stored in a record,
       a tuple or at an address.
|}]

let array_alias (&^[| (_ as !^a) |]) = a
[%%expect{|
Line 1, characters 22-32:
1 | let array_alias (&^[| (_ as !^a) |]) = a
                          ^^^^^^^^^^
Error: Dereference patterns must match a value stored in a record,
       a tuple or at an address.
|}]

let unboxed_constr_attr_alias (U (_ as !^a), _) = a
[%%expect{|
Line 1, characters 33-43:
1 | let unboxed_constr_attr_alias (U (_ as !^a), _) = a
                                     ^^^^^^^^^^
Error: Dereference patterns must match a value stored in a record,
       a tuple or at an address.
|}]

let or_null_alias ({ mon = This (_ as !^a) } : mut_or_null) = a
[%%expect{|
Line 1, characters 32-42:
1 | let or_null_alias ({ mon = This (_ as !^a) } : mut_or_null) = a
                                    ^^^^^^^^^^
Error: Dereference patterns must match a value stored in a record,
       a tuple or at an address.
|}]

(* Or-patterns don't propagate the position... *)
let or_alias (((0 as !^a) | (_ as !^a)), _) = a
[%%expect{|
Line 1, characters 15-25:
1 | let or_alias (((0 as !^a) | (_ as !^a)), _) = a
                   ^^^^^^^^^^
Error: Dereference patterns must match a value stored in a record,
       a tuple or at an address.
|}]

(* ...but are fine inside [P] *)
let around_or_alias = function
  | (((0 | 1) as !^a), _) -> Some a
  | _ -> None
[%%expect{|
val around_or_alias : int * 'a -> int addr_imm option = <fun>
|}]

(* The restrictions on the path to the position apply *)
let float_record_alias ({ x = (_ as !^a); _ } : float_record) = a
[%%expect{|
Line 1, characters 26-27:
1 | let float_record_alias ({ x = (_ as !^a); _ } : float_record) = a
                              ^
Error: Dereference patterns do not support float records.
|}]

let float_array_record_alias { fa = (_ as !^a) } = a
[%%expect{|
Line 1, characters 31-33:
1 | let float_array_record_alias { fa = (_ as !^a) } = a
                                   ^^
Error: Dereference patterns do not support [@@represent_as_float_array] records.
|}]

let mixed_record_alias ({ i = (x as !^a); _ } : mixed_record) = #(x, a)
let mixed_tuple_alias (((x : string) as !^a), ((y : float#) as !^b))
  =
  #(x, a, y, b)
[%%expect{|
val mixed_record_alias : mixed_record -> #(float# * float# addr_imm) = <fun>
val mixed_tuple_alias :
  string * float# -> #(string * string addr_imm * float# * float# addr_imm) =
  <fun>
|}]

let inlined_alias (I { i = (_ as !^a) }) = a
[%%expect{|
Line 1, characters 23-24:
1 | let inlined_alias (I { i = (_ as !^a) }) = a
                           ^
Error: Dereference patterns do not support inlined records.
|}]

let atomic_alias ({ at = (_ as !^a) } : atomic) = a
[%%expect{|
Line 1, characters 20-22:
1 | let atomic_alias ({ at = (_ as !^a) } : atomic) = a
                        ^^
Error: Dereference patterns do not support atomic fields.
|}]

let poly_alias ({ poly = (_ as !^a) } : poly) = a
[%%expect{|
Line 1, characters 18-22:
1 | let poly_alias ({ poly = (_ as !^a) } : poly) = a
                      ^^^^
Error: Dereference patterns do not support polymorphic record fields
       (here "poly").
|}]

let global_field_alias ({ g = (_ as !^a) } : global_field) = a
[%%expect{|
Line 1, characters 30-40:
1 | let global_field_alias ({ g = (_ as !^a) } : global_field) = a
                                  ^^^^^^^^^^
Error: Dereference patterns do not yet support non-default modalities. In particular,
       immutable elements must have the identity modality, but this is aliased.
|}]

(* The address has the type of the position, unlike the variable of an
   alias *)
type pv = { mutable pv : [ `A | `B ] }
let not_narrowed = function { pv = `A as !^a } -> Some a | _ -> None
let narrowed = function { pv = `A as v } -> Some v | _ -> None
[%%expect{|
type pv = { mutable pv : [ `A | `B ]; }
val not_narrowed : pv -> [ `A | `B ] addr option = <fun>
val narrowed : pv -> [> `A ] option = <fun>
|}]

(* Dereference patterns in [P] have their own positions... *)
type leaf_r = { mutable leaf : string }
type node_r = { mutable node : leaf_r }
let nested_positions { node = { leaf = !^l } as !^n } = #(n, l)
[%%expect{|
type leaf_r = { mutable leaf : string; }
type node_r = { mutable node : leaf_r; }
val nested_positions : node_r -> #(leaf_r addr * string addr) = <fun>
|}]

(* ...unless they are at the same position *)
let same_position ((!^a as !^b), _) = #(a, b)
let alias_chain (((v as !^a) as w), _) = #(v, a, w)
[%%expect{|
val same_position : 'a * 'b -> #('a addr_imm * 'a addr_imm) = <fun>
val alias_chain : 'a * 'b -> #('a * 'a addr_imm * 'a) = <fun>
|}]

(* The address has the mode of the container *)
let bad_local_alias (t : string * string @ local) =
  match t with (_ as !^a), _ -> use_global_addr_imm a
[%%expect{|
Line 2, characters 52-53:
2 |   match t with (_ as !^a), _ -> use_global_addr_imm a
                                                        ^
Error: This value is "local" to the parent region
         because it is an address derived from the value at line 2, characters 15-28
         which is "local" to the parent region.
       However, the highlighted expression is expected to be "global".
|}]

(* The address owns the value matched by [P]... *)
let bad_consume_alias_value (r : imm_field @ unique) =
  match r with { imm = y as !^a } -> consume y; use_addr_imm a
[%%expect{|
Line 2, characters 61-62:
2 |   match r with { imm = y as !^a } -> consume y; use_addr_imm a
                                                                 ^
Error: This value is used here, but it has already been used as unique at:
Line 2, characters 45-46:
2 |   match r with { imm = y as !^a } -> consume y; use_addr_imm a
                                                 ^

|}]

(* ...but taking it doesn't use that value *)
let ok_consume_alias_part (r : outer @ unique) =
  match r with { o = { f } as !^_a; _ } -> consume f
[%%expect{|
val ok_consume_alias_part : outer @ unique -> unit = <fun>
|}]

(* The address owns the memory storing the value, but [P] doesn't *)
let bad_consume_alias_then_read (r : mutable_field @ unique) =
  match r with { m = _ as !^a } -> consume_addr a; use_aliased r.m
[%%expect{|
Line 2, characters 63-64:
2 |   match r with { m = _ as !^a } -> consume_addr a; use_aliased r.m
                                                                   ^
Error: This value is read from here,
       but it has already been used as unique at:
Line 2, characters 48-49:
2 |   match r with { m = _ as !^a } -> consume_addr a; use_aliased r.m
                                                    ^

|}]

let ok_consume_alias_value_then_memory (r : imm_fields @ unique) =
  match r with
  | { g1 = y as !^_a; _ } ->
    consume y; (match r with { g1 = !^_b; _ } -> ())
[%%expect{|
val ok_consume_alias_value_then_memory : imm_fields @ unique -> unit = <fun>
|}]

(* The value in a mutable field is aliased, so using it doesn't conflict with
   the address *)
let ok_use_alias_value_then_consume_addr (r : mutable_field @ unique) =
  match r with { m = y as !^a } -> use_aliased y; consume_addr a
[%%expect{|
val ok_use_alias_value_then_consume_addr : mutable_field @ unique -> unit =
  <fun>
|}]

(* [P] reads the value as usual *)
let bad_constant_alias (r : imm_fields @ unique) =
  match r with
  | { g1 = "" as !^a; _ } -> consume_addr_imm a
  | _ -> ()
[%%expect{|
Line 3, characters 46-47:
3 |   | { g1 = "" as !^a; _ } -> consume_addr_imm a
                                                  ^
Error: This value is used here as unique,
       but it has already been used in a constant pattern at:
Line 3, characters 11-13:
3 |   | { g1 = "" as !^a; _ } -> consume_addr_imm a
               ^^

|}]

(* Dereference patterns at the same position share the address *)
let bad_same_position_alias (r : imm_field @ unique) =
  match r with
  | { imm = !^a as !^b } -> consume_addr_imm a; use_addr_imm b
[%%expect{|
Line 3, characters 61-62:
3 |   | { imm = !^a as !^b } -> consume_addr_imm a; use_addr_imm b
                                                                 ^
Error: This value is used here, but it has already been used as unique at:
Line 3, characters 45-46:
3 |   | { imm = !^a as !^b } -> consume_addr_imm a; use_addr_imm b
                                                 ^

|}]

(* Positions in [P] are part of the address... *)
type inner2 = { h1 : string; h2 : string }
type outer2 = { o2 : inner2 }
let bad_nested_position_alias (r : outer2 @ unique) =
  match r with
  | { o2 = { h1 = !^b; _ } as !^a } ->
    consume_addr_imm b; use_addr_imm a
[%%expect{|
type inner2 = { h1 : string; h2 : string; }
type outer2 = { o2 : inner2; }
Line 6, characters 37-38:
6 |     consume_addr_imm b; use_addr_imm a
                                         ^
Error: This value is used here, but it has already been used as unique at:
Line 6, characters 21-22:
6 |     consume_addr_imm b; use_addr_imm a
                         ^

|}]

(* ...but independent of each other *)
let ok_nested_position_sibling (r : outer2 @ unique) =
  match r with
  | { o2 = { h1 = !^b; h2 = y } as !^_a } ->
    consume_addr_imm b; consume y
[%%expect{|
val ok_nested_position_sibling : outer2 @ unique -> unit = <fun>
|}]

(* Below an address, [P] matches the loaded value, which the address owns *)
let bad_consume_alias_below_addr_imm (t : string addr_imm @ unique) =
  match t with addr_imm_ (y as !^a) -> consume y; use_addr_imm a
[%%expect{|
Line 2, characters 63-64:
2 |   match t with addr_imm_ (y as !^a) -> consume y; use_addr_imm a
                                                                   ^
Error: This value is used here, but it has already been used as unique at:
Line 2, characters 47-48:
2 |   match t with addr_imm_ (y as !^a) -> consume y; use_addr_imm a
                                                   ^

|}]

(* In a tuple expression, the address is identified with the component *)
let bad_tuple_expr_alias (x : string @ unique) =
  match (x, 0) with
  | ((y as !^a), _) -> consume y; use_addr_imm a
[%%expect{|
Line 3, characters 47-48:
3 |   | ((y as !^a), _) -> consume y; use_addr_imm a
                                                   ^
Error: This value is used here, but it has already been used as unique at:
Line 3, characters 31-32:
3 |   | ((y as !^a), _) -> consume y; use_addr_imm a
                                   ^

|}]

(* Exhaustiveness and unused cases look inside [P] *)
let exh_alias = function (Some _ as !^a), _ -> a
[%%expect{|
Line 1, characters 16-48:
1 | let exh_alias = function (Some _ as !^a), _ -> a
                    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "(None, _)"

val exh_alias : 'a option * 'b -> 'a option addr_imm = <fun>
|}]

let unused_alias = function
  | (_ as !^a), _ -> a
  | (Some _ as !^a), _ -> a
[%%expect{|
Line 3, characters 4-22:
3 |   | (Some _ as !^a), _ -> a
        ^^^^^^^^^^^^^^^^^^
Warning 11 [redundant-case]: this match case is unused.

val unused_alias : 'a option * 'b -> 'a option addr_imm = <fun>
|}]

(* So does refutation *)
let refute_alias_gadt (x : string refute_gadt option * unit) =
  match x with
  | ((Some _ as !^_y), ()) -> .
  | (None, ()) -> ()
[%%expect{|
val refute_alias_gadt : string refute_gadt option * unit -> unit = <fun>
|}]

(* Unused variables of alias dereference patterns are reported, too *)
let unused_alias_deref (x : int option * int) =
  match x with ((_ as !^a), _) -> 0
[%%expect{|
Line 2, characters 24-25:
2 |   match x with ((_ as !^a), _) -> 0
                            ^
Warning 26 [unused-var]: unused variable "a".

val unused_alias_deref : int option * int -> int = <fun>
|}]
