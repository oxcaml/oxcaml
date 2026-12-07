(* TEST
   flags = "-extension layout_poly_alpha";
   oxpect;
*)

module type S = sig
  val f : layout_ x y. ('a : x) ('b : y). 'a -> 'b -> unit
end
[%%expect.type {|
module type S = sig val poly_ f : 'a -> 'b -> unit end
|}]

(* layout instantiation requires static *)
module F (M : S) = struct
  let h = M.f
end
[%%expect.error {|
File "_", line 1, characters 10-13:
Error: The value M.f is dynamic
       but is expected to be static
         because it is layout-polymorphic and being instantiated here.
|}]
[%%expect.type {|
|}]

(* layout-poly values after instantiation are still [static]. The same cannot be
said for general static evaluation. *)
module F (M : S @ static) : sig
  val h : 'a -> 'b -> unit
end @ static = struct
  let h = M.f
end
[%%expect.type {|
module F : functor (M : S @ static) -> sig val h : 'a -> 'b -> unit end
|}]

module F (M : S @ static) : sig
  val g : int
end = struct
  let g = M.f
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig val g : 'a -> 'b -> unit end
       is not included in
         sig val g : int end
       Values do not match:
         val g : 'a -> 'b -> unit
       is not included in
         val g : int
       The type 'a -> 'b -> unit is not compatible with the type int
       File "<phrase_3>", line 1, characters 2-13: Expected declaration
       File "<phrase_3>", line 3, characters 6-7: Actual declaration
|}]
[%%expect.type {|
|}]

module F (M : S @ static) : sig
  val g : int
end = struct
  let poly_ g = M.f
end
[%%expect.error {|
File "_", line 3, characters 16-19:
Error: This expression is not allowed in a let poly_ definition;
       it must be a function.
|}]
[%%expect.type {|
|}]

module F (M : S @ static) = struct
  let g (x : int) (y : float#) =
    M.f x y;
    M.f y x
end
[%%expect.type {|
module F :
  functor (M : S @ static) -> sig val g : int -> (float# -> unit) @ local end
|}]

(* Two layout variables instantiated independently *)
module G (M : sig
  val map : layout_ x y. ('a : x) ('b : y). ('a -> 'b) -> 'a -> 'b
end @ static) = struct
  let apply_int_to_float (f : int -> float#) (x : int) = M.map f x
end
[%%expect.type {|
module G :
  functor (M : sig val poly_ map : ('a -> 'b) -> 'a -> 'b end @ static) ->
    sig val apply_int_to_float : (int -> float#) -> int -> float# end
|}]

(* partial instantiation; the uninstantiated sort stays a variable for further unification *)
module F (M :S @ static) = struct
  let g = M.f 42
  let h (x : float#)= g x
end
[%%expect.type {|
module F :
  functor (M : S @ static) ->
    sig val g : float# -> unit val h : float# -> unit end
|}]

(* partial instantiation; the uninstantiated sort defaults to [value] *)
module F (M : sig
  val f : layout_ x y. ('a : x) ('b : y). 'a -> 'b -> unit
end @ static) : sig
  val g : layout_ y. ('b : y). 'b -> unit
end = struct
  let g = M.f 42
end
[%%expect.error {|
File "_", lines 4-6, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig val g : '_weak1 -> unit end
       is not included in
         sig val poly_ g : 'b -> unit end
       Values do not match:
         val g : '_weak1 -> unit
       is not included in
         val poly_ g : 'b -> unit
       The type '_weak1 -> unit is not compatible with the type 'a -> unit
       Type '_weak1 is not compatible with type 'a
       File "<phrase_8>", line 3, characters 2-41: Expected declaration
       File "<phrase_8>", line 5, characters 6-7: Actual declaration
|}]
[%%expect.type {|
|}]

(* Re-generalization *)
module F (M : sig
  val f : layout_ x y. ('a : x) ('b : y). 'a -> 'b -> unit
end @ static) : sig
  val g : layout_ y. ('b : y). 'b -> unit
end = struct
  let poly_ g x = M.f 42 x
end
[%%expect.type {|
module F :
  functor (M : sig val poly_ f : 'a -> 'b -> unit end @ static) ->
    sig val poly_ g : 'b -> unit end
|}]

(* don't work without eta-expansion *)
module F (M : sig
  val f : layout_ x y. ('a : x) ('b : y). 'a -> 'b -> unit
end @ static) : sig
  val g : layout_ y. ('b : y). 'b -> unit
end = struct
  let poly_ g = M.f 42
end
[%%expect.error {|
File "_", line 5, characters 16-22:
Error: This expression is not allowed in a let poly_ definition;
       it must be a function.
|}]
[%%expect.type {|
|}]


(* Calling the function multiple times at different layouts *)
module H (M : sig
  val id : layout_ x. ('a : x). 'a -> 'a
end @ static) = struct
  let use (x : int) (y : float#) =
    let x' = M.id x in
    let y' = M.id y in
    (x', y')
end
[%%expect.type {|
module H :
  functor (M : sig val poly_ id : 'a -> 'a end @ static) ->
    sig val use : int -> float# -> int * float# end
|}]

(* Let binding: binding a layout-poly value *)
module I (M : sig
  val f : layout_ x. ('a : x). 'a -> 'a
end @ static) = struct
  let _ = M.f
end
[%%expect.type {|
module I : functor (M : sig val poly_ f : 'a -> 'a end @ static) -> sig end
|}]

(* Layout-poly value used in a type-constrained binding *)
module J (M : sig
  val id : layout_ x. ('a : x). 'a -> 'a
end @ static) = struct
  let f : int -> int = M.id
end
[%%expect.type {|
module J :
  functor (M : sig val poly_ id : 'a -> 'a end @ static) ->
    sig val f : int -> int end
|}]

(* Inst_mutvar: mutable variable of a layout-poly type *)
let poly_ f : layout_ x. ('a : x). 'a -> 'a = fun x -> x
[%%expect.error {|
File "_", line 1, characters 14-43:
Error: Layout polymorphism is not supported in term-level type annotations
|}]
let _ =
  let mutable g = f in
  g
[%%expect.error {|
File "_", line 1, characters 18-19:
Error: Unbound value f
|}]
[%%expect.warn {|
File "_", line 1, characters 14-15:
Warning 26 [unused-var]: unused variable g.
|}]
[%%expect.type {|
|}]

(* Inst_binding_op: layout-poly binding operator *)
let poly_ ( let+ ) : layout_ x. ('a : x). 'a -> 'a = fun x -> x
[%%expect.error {|
File "_", line 1, characters 21-50:
Error: Layout polymorphism is not supported in term-level type annotations
|}]
let _ = let+ x = 42 in x
[%%expect.error {|
File "_", line 1, characters 8-12:
Error: Unbound value (let+)
|}]
[%%expect.type {|
|}]

(* Binding_op from a module signature raises the unsupported error *)
module F (M : sig
  val ( let+ ) : layout_ x. ('a : x). 'a -> ('a -> 'b) -> 'b
end @ static) = struct
  open M
  let g = let+ x = 42 in x
end
[%%expect.error {|
File "_", line 4, characters 10-14:
Error: Instantiation of layout-polymorphic values is not yet supported for binding operators.
|}]
[%%expect.type {|
|}]
