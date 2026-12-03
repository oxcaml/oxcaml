(* TEST
 flags = "-extension small_numbers -no-ikinds -w -181-220";
 oxpect;
*)

(* From testsuite/tests/typing-jkind-bounds/basics.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

type 'a gel : kind_of_ 'a mod global
[%%expect.error {|
File "_", line 1, characters 14-25:
Error: Unimplemented kind syntax
|}]

kind_ immutable_data =
  value mod many contended portable forkable unyielding immutable stateless
            non_float
[%%expect.warn {|
File "_", line 1, characters 27-35:
Warning 211 [redundant-modifier]: This modifier is redundant
  because it is implied by stateless.
File "_", line 1, characters 17-26:
Warning 211 [redundant-modifier]: This modifier is redundant
  because it is implied by immutable.
|}]

type a : immediate64
type b : value non_pointer64 mod global many immutable stateless external64 = a
type c : value non_pointer64 mod global many immutable stateless external64
type d : immediate64 = c

type u : value

type t : any mod global = { x : u } [@@unboxed]
[%%expect.error {|
File "_", line 1, characters 0-47:
Error: The kind of type t is value mod everything mod dynamic with u
         because it's an @@unboxed record type.
       But the kind of type t must be a subkind of any mod global
         because of the annotation on the declaration of the type t.
|}]

type ('a : immediate) t : value mod global = { mutable x : 'a }
[%%expect.error {|
File "_", line 1, characters 0-63:
Error: The kind of type t is mutable_data with 'a @@ forkable unyielding many
         because it's a boxed record type.
       But the kind of type t must be a subkind of value mod global
         because of the annotation on the declaration of the type t.
       
       The first mode-crosses less than the second along:
         locality: mod local ≰ mod global
         uniqueness: mod unique ≰ mod aliased
|}]

type ('a : immediate) t : value mod external_ = { mutable x : 'a }
[%%expect.error {|
File "_", line 1, characters 0-66:
Error: The kind of type t is mutable_data with 'a @@ forkable unyielding many
         because it's a boxed record type.
       But the kind of type t must be a subkind of value mod external_
         because of the annotation on the declaration of the type t.
       
       The first mode-crosses less than the second along:
         externality: mod internal ≰ mod external_
|}]

type 'a t : value mod global immutable stateless many non_float =
  Foo of 'a @@ global immutable stateless many aliased [@@unboxed]
[%%expect.error {|
File "_", line 1, characters 0-66:
Error: The layout of type t is value
         because it's an @@unboxed variant type.
       But the layout of type t must be a sublayout of value non_float
         because of the annotation on the declaration of the type t.
       Note: The kinds mutable_data, immutable_data, and sync_data have
       the layout value non_float.
|}]

(* CR layouts v2.8: this could be accepted, if we infer ('a : value mod
   unyielding). We do not currently do this, because we finish inference of the
   type declaration before ever consulting the jkind annotation. Internal
   ticket 5120. *)
(* CR layouts v2.8: In addition, the error message is a little sad, in that it
   reports the jkind of t imprecisely. Really, its jkind should have "mod
   unyielding with 'a @@ stuff" -- because if 'a mode-crossing yielding, then so
   does 'a t (and this is true in practice). What's going on here is that the
   algorithm in typedecl uses the jkind of 'a (which is value) as the jkind of
   'a t (after taking modalities into account). This is misleading, though
   understandable. In the end, though, this bug manifests only as a confusing
   error message, not deeper misbehavior, and so is low priority. When we have
   [layout_of], we'll be able to give a better jkind to [@@unboxed] types, and
   this will likely improve. Internal ticket 5120. *)
type ('a : value mod global) t : value mod global = { x : 'a @@ global } [@@unboxed]
type ('a : immediate) t : immediate = { x : 'a @@ global } [@@unboxed]
type ('a : value mod global) t : value mod global = { x : 'a @@ local } [@@unboxed]
type ('a : value mod global) t : value mod global = Foo of 'a @@ global [@@unboxed]
type ('a : immediate) t : immediate = Foo of 'a @@ global [@@unboxed]
type ('a : value mod global) t : value mod global = Foo of 'a @@ local [@@unboxed]

let f : ('a : any mod global) -> ('a: any mod contended) = fun x -> x
let f : ('a : value mod external64) -> ('a: any mod external_) = fun x -> x
let f : ('a : value) -> ('a: immediate) = fun x -> x

let f : ('a : value) -> ('a: float32) = fun x -> x
[%%expect.error {|
File "_", line 1, characters 29-36:
Error: Bad layout annotation:
         The layout of 'a is value
           because of the annotation on the type variable 'a.
         But the layout of 'a must overlap with float32
           because of the annotation on the type variable 'a.
|}]

val x : 'a. ('a : value mod global)
[%%expect.error {|
File "_", line 1, characters 8-35:
Error: The universal type variable 'a was defaulted to have kind value.
       But it was inferred to have kind value mod global
         because of the annotation on the type variable 'a.
|}]

(*****************)
(* Test 9: GADTs *)
type _ t =
  | K : (_ : value mod global) t

let f (type a : value) (x : a t) =
  let y : a @ local = assert false in
  match x with
  | K -> y

let x : (_ as (_ : value mod portable)) = object end
[%%expect.error {|
File "_", line 1, characters 42-52:
Error: This expression has type <  > but an expression was expected of type
         ('a : value mod portable)
       The kind of <  > is value non_float mod global many
         because it's the type of an object.
       But the kind of <  > must be a subkind of value mod portable
         because of the annotation on the wildcard _ at file "<phrase_24>", line 1, characters 19-37.
|}]

(* Refining a parameter from the manifest must not skip checking its uses. *)
type 'a t : value mod global = 'a
and u = (int -> int) t
[%%expect.error {|
File "_", line 1, characters 8-22:
Error: Layout mismatch in final type declaration consistency check.
       This is most often caused by the fact that type inference is not
       clever enough to propagate layouts through variables in different
       declarations. It is also not clever enough to produce a good error
       message, so we'll say this instead:
         The kind of int -> int is value non_float mod aliased immutable
           because it's a function type.
         But the kind of int -> int must be a subkind of value mod global
           because of the definition of t at file "<phrase_25>", line 1, characters 0-33.
       A good next step is to add a layout annotation on a parameter to
       the declaration where this error is reported.
|}]

module M : sig
  type 'a t : value mod portable with 'a
end = struct
  type 'a t = Mk of { x : 'a } [@@unboxed]
end

module M : sig
  type 'a t : value mod portable with 'a
end = struct
  type 'a t = #{ x : 'a }
end

(***************************************************)
(* Test 20: printing of [mod everything separable] *)
module M : sig
  type 'a t : value_or_null mod everything separable
end = struct
  type 'a t : value_or_null mod everything
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type 'a t : value_or_null mod everything end
       is not included in
         sig type 'a t : (value_or_null mod everything) separable end
       Type declarations do not match:
         type 'a t : value_or_null mod everything
       is not included in
         type 'a t : (value_or_null mod everything) separable
       The layout of the first is value_or_null
         because of the definition of t at file "<phrase_28>", line 3, characters 2-42.
       But the layout of the first must be a sublayout of value_maybe_null
         because of the definition of t at file "<phrase_28>", line 1, characters 2-52.
       File "<phrase_28>", line 1, characters 2-52: Expected declaration
       File "<phrase_28>", line 3, characters 2-42: Actual declaration
|}]

type 'a r : immutable_data with 'a @@ portable
type 'a t : immutable_data with 'a r = { x : 'a @@ portable }
[%%expect.error {|
File "_", line 1, characters 0-61:
Error: The kind of type t is immutable_data with 'a @@ portable
         because it's a boxed record type.
       But the kind of type t must be a subkind of immutable_data with 'a r
         because of the annotation on the declaration of the type t.
       
       The first mode-crosses less than the second along:
         linearity: mod many with 'a ≰ mod many with 'a r
         contention: mod contended with 'a ≰ mod contended with 'a r
         forkable: mod forkable with 'a ≰ mod forkable with 'a r
         yielding: mod unyielding with 'a ≰ mod unyielding with 'a r
         statefulness: mod stateless with 'a ≰ mod stateless with 'a r
         visibility: mod immutable with 'a ≰ mod immutable with 'a r
|}]

type 'a portable = { portable : 'a @@ portable }
type 'a contended = { contended : 'a @@ contended }
type t : value
[%%expect.error {|
File "_", line 1, characters 0-14:
Error: Illegal shadowing of included type t/2 by t/3.
File "_", line 1, characters 0-32:
  Type t/2 came from this include.
File "_", line 1, characters 4-5:
  The value f has no valid type if t/2 is shadowed.
|}]
type q = t
type r : value mod portable contended =
  | Foo of int * (t * (bool -> string)) portable
  | Bar of string * (int ref * q) contended
[%%expect.error {|
File "_", lines 1-2, characters 0-43:
Error: The kind of type r is 
           value non_float
             mod portable contended
             with q @@ contended
             with t @@ portable
         because it's a boxed variant type.
       But the kind of type r must be a subkind of 
           value mod portable contended
         because of the annotation on the declaration of the type r.
       
       The first mode-crosses less than the second along:
         contention: mod contended with t ≰ mod contended
         portability: mod portable with q ≰ mod portable
|}]

type t : value mod contended
type a = [`Bar of t]
type b = Foo of a
type c : value mod portable contended = { a : a @@ portable; b : b }
[%%expect.error {|
File "_", line 1, characters 0-68:
Error: The kind of type c is immutable_data with t/2
         because it's a boxed record type.
       But the kind of type c must be a subkind of 
           value mod portable contended
         because of the annotation on the declaration of the type c.
|}]
