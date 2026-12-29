(* TEST
 include stdlib_stable;
 flags = "-extension layouts_alpha -extension layout_poly_alpha";
 flambda2;
 { expect; expect.opt; }
*)

(* [generated_box_unbox_test.ml] mainly covers types that have unboxed versions,
   like [int8] and [int8#]. This file tests types like [int64_u], [nativeint_u],
   [int32_u] and [float32_u] that have no unboxed version.

   This file also tests some interesting edge cases for numeric boxing (via
   tagging), as well as [inherit]. *)

external box : ('a : any). ('a[@local_opt]) -> ('a box[@local_opt]) = "%box" [@@layout_poly]
external unbox : ('a : any). ('a box[@local_opt]) -> ('a[@local_opt]) = "%unbox" [@@layout_poly]
[%%expect{|
external box : ('a : any). ('a [@local_opt]) -> ('a box [@local_opt])
  = "%box" [@@layout_poly]
external unbox : ('a : any). ('a box [@local_opt]) -> ('a [@local_opt])
  = "%unbox" [@@layout_poly]
|}]

(* Comparison using [Obj], as polymorphic compare raises for mixed blocks. *)
let same_shape (a : Obj.t) (b : Obj.t) =
  if Obj.is_int a || Obj.is_int b
  then a == b
  else
    Obj.tag a = Obj.tag b
    && Obj.size a = Obj.size b
    && Obj.Uniform_or_mixed.(repr (of_block a) = repr (of_block b))

let check_shape boxed record =
  assert (same_shape (Obj.repr boxed) (Obj.repr record))
[%%expect{|
val same_shape : Obj.t -> Obj.t -> bool = <fun>
val check_shape : 'a -> 'b -> unit = <fun>
|}]

(* Prevents the optimizer from simplifying [unbox (box x)]. *)
external hide : ('a[@local_opt]) -> ('a[@local_opt]) = "%opaque"
[%%expect{|
external hide : ('a [@local_opt]) -> ('a [@local_opt]) = "%opaque"
|}]

external box_float32 : float32_u -> float32 = "%box_float32"
external box_int32 : int32_u -> int32 = "%box_int32"
external box_int64 : int64_u -> int64 = "%box_int64"
external box_nativeint : nativeint_u -> nativeint = "%box_nativeint"

let eq_i32 x y = Int32.equal (box_int32 x) (box_int32 y)
let eq_i64 x y = Int64.equal (box_int64 x) (box_int64 y)
let eq_n x y = Nativeint.equal (box_nativeint x) (box_nativeint y)
[%%expect{|
external box_float32 : float32_u -> float32 = "%box_float32"
external box_int32 : int32_u -> int32 = "%box_int32"
external box_int64 : int64_u -> int64 = "%box_int64"
external box_nativeint : nativeint_u -> nativeint = "%box_nativeint"
val eq_i32 : int32_u -> int32_u -> bool = <fun>
val eq_i64 : int64_u -> int64_u -> bool = <fun>
val eq_n : nativeint_u -> nativeint_u -> bool = <fun>
|}]

(* [int64_u] and [nativeint_u] are addressable, so they are boxed like a record
   with a single field. *)

type i64rec = { i64 : int64_u }
type nrec = { n : nativeint_u }
[%%expect{|
type i64rec = { i64 : int64_u; }
type nrec = { n : nativeint_u; }
|}]

let () =
  check_shape (hide (box #42L)) { i64 = #42L };
  check_shape (hide (box #42n)) { n = #42n };
  assert (eq_i64 (Obj.magic (hide (box #42L)) : i64rec).i64 #42L);
  assert (eq_n (Obj.magic (hide (box #42n)) : nrec).n #42n)
[%%expect{|
|}]

(* [int32_u box] and [float32_u box] are not [int32] and [float32], so they can
   be tagged immediates. A [float32_u] is tagged by its bits. *)

external unbox_int32 : int32 -> int32_u = "%unbox_int32"
external unbox_float32 : float32 -> float32_u = "%unbox_float32"
external box_float : float# -> float = "%box_float"
external unbox_float : float -> float# = "%unbox_float"
external untag_int : int -> int# = "%int#_of_int"
external eq_int : int# -> int# -> bool = "%int#_equal"
external untag_int8 : int8 -> int8# = "%untag_int8"
external eq_i8 : int8# -> int8# -> bool = "%int8#_equal"
external untag_int16 : int16 -> int16# = "%untag_int16"
external eq_i16 : int16# -> int16# -> bool = "%int16#_equal"

(* Even though [float32] and [float32_u] are both boxed on bytecode,
   [float32_u box] is stored as a tagged immediate (assuming it fits), to ensure
   that it matches native's polymorphic compare/equality behavior. *)
let check_tagged boxed expected =
  if Sys.int_size >= 32 then begin
    assert (Obj.is_int (Obj.repr boxed));
    assert ((Obj.magic boxed : int) = expected)
  end

let float32_bits f = Int32.to_int (Stdlib_stable.Float32.to_bits f)

let f32_bits_equal x y =
  Int32.equal
    (Stdlib_stable.Float32.to_bits (box_float32 x))
    (Stdlib_stable.Float32.to_bits (box_float32 y))

let float_bits_equal x y =
  Int64.equal (Int64.bits_of_float x) (Int64.bits_of_float y)
[%%expect{|
external unbox_int32 : int32 -> int32_u = "%unbox_int32"
external unbox_float32 : float32 -> float32_u = "%unbox_float32"
external box_float : float# -> float = "%box_float"
external unbox_float : float -> float# = "%unbox_float"
external untag_int : int -> int# = "%int#_of_int"
external eq_int : int# -> int# -> bool = "%int#_equal"
external untag_int8 : int8 -> int8# = "%untag_int8"
external eq_i8 : int8# -> int8# -> bool = "%int8#_equal"
external untag_int16 : int16 -> int16# = "%untag_int16"
external eq_i16 : int16# -> int16# -> bool = "%int16#_equal"
val check_tagged : 'a -> int -> unit = <fun>
val float32_bits : Stdlib_stable.Float32.t -> int = <fun>
val f32_bits_equal : float32_u -> float32_u -> bool = <fun>
val float_bits_equal : float -> float -> bool = <fun>
|}]

(* Extreme numeric values *)

let () =
  List.iter (fun b ->
      assert (hide (box (untag_int b)) = b);
      assert (eq_int (unbox (hide b)) (untag_int b)))
    [0; -1; max_int; min_int];
  List.iter (fun b ->
      assert (Stdlib_stable.Int8.equal (hide (box (untag_int8 b))) b);
      assert (eq_i8 (unbox (hide b)) (untag_int8 b)))
    Stdlib_stable.Int8.[zero; minus_one; max_int; min_int];
  List.iter (fun b ->
      assert (Stdlib_stable.Int16.equal (hide (box (untag_int16 b))) b);
      assert (eq_i16 (unbox (hide b)) (untag_int16 b)))
    Stdlib_stable.Int16.[zero; minus_one; max_int; min_int];
  (* There are no built-in types equal to [int32_u box] or [float32_u box], so
     we check their representation directly using [check_tagged]. *)
  List.iter (fun i ->
      let u = unbox_int32 i in
      let boxed = hide (box u) in
      check_tagged boxed (Int32.to_int i);
      assert (eq_i32 (unbox boxed) u))
    [42l; -42l; 0l; Int32.max_int; Int32.min_int];
  List.iter (fun f ->
      let u = unbox_float32 f in
      let boxed = hide (box u) in
      check_tagged boxed (float32_bits f);
      assert (f32_bits_equal (unbox boxed) u))
    Stdlib_stable.Float32.
      [3.25s; -3.25s; 0.0s; -0.0s; infinity; neg_infinity; quiet_nan;
       signaling_nan; max_float; min_float];
  List.iter (fun b ->
      assert (float_bits_equal (hide (box (unbox_float b))) b);
      assert (float_bits_equal (box_float (unbox (hide b))) b))
    [-0.; infinity; neg_infinity; nan; Float.signaling_nan]
[%%expect{|
|}]

(* Polymorphic equality and comparison are the same on native and bytecode. *)
let () =
  if Sys.int_size >= 32 then begin
    let b32 i = hide (box (unbox_int32 i)) in
    let bf32 f = hide (box (unbox_float32 f)) in
    assert (b32 42l = b32 42l && compare (b32 (-42l)) (b32 42l) < 0);
    assert (bf32 0.0s <> bf32 (-0.0s));
    assert (compare (bf32 (-2.0s)) (bf32 (-1.0s)) > 0)
  end
[%%expect{|
|}]

(* CR box: [char#] and [char] break the boxing invariant, as demonstrated below.
   [int8] is sign-extended while [char] is zero-extended, but both [int8#] and
   [char#] have layout [bits8]; [box] cannot properly box both of them.

   To fix this, we will delete [char#] entirely. *)
let boxed_chars =
  List.map (fun c ->
      let boxed = hide (box (Stdlib_stable.Char_u.of_char c)) in
      Char.code c, (Obj.magic boxed : int))
    ['\000'; '\127'; '\128'; '\255']
[%%expect{|
val boxed_chars : (int * int) list =
  [(0, 0); (127, 127); (128, -128); (255, -1)]
|}]

(* [inherit] unboxed singletons are boxed exactly like their field:
   [box #{ a = u }] has the shape of [box u], so is [box u] if that is an
   immediate. *)

type ('a : any) inh = #{ inherit a : 'a }
[%%expect{|
type ('a : any) inh = #{ inherit a : 'a; }
|}]

let () =
  check_shape (hide (box #{ a = #42s })) (hide (box #42s));
  check_shape (hide (box #{ a = #() })) (hide (box #()));
  check_shape (hide (box #{ a = #3.25 })) (hide (box #3.25));
  check_shape (hide (box #{ a = #42L })) (hide (box #42L));
  check_shape (hide (box #{ a = #(#42s, 7) })) (hide (box #(#42s, 7)))
[%%expect{|
|}]

(* Regression tests for [@layout_poly] primitives called with kinds constrained
   to addressable (where the sort variable isn't necessarily addressable). *)

type ('a : any) singleton = #{ a : 'a }

external box_addr : ('a : any addressable). 'a -> 'a box
  = "%box" [@@layout_poly]
external unbox_addr : ('a : any addressable). 'a box -> 'a
  = "%unbox" [@@layout_poly]
external box_singleton : ('a : any). 'a singleton -> 'a singleton box
  = "%box" [@@layout_poly]
external unbox_singleton : ('a : any). 'a singleton box -> 'a singleton
  = "%unbox" [@@layout_poly]
[%%expect{|
type ('a : any) singleton = #{ a : 'a; }
external box_addr : ('a : any addressable). 'a -> 'a box = "%box"
  [@@layout_poly]
external unbox_addr : ('a : any addressable). 'a box -> 'a = "%unbox"
  [@@layout_poly]
external box_singleton : ('a : any). 'a singleton -> 'a singleton box
  = "%box" [@@layout_poly]
external unbox_singleton : ('a : any). 'a singleton box -> 'a singleton
  = "%unbox" [@@layout_poly]
|}]

let () =
  let s = #{ a = #42s } in
  check_shape (hide (box_addr s)) (hide (box s));
  check_shape (hide (box_singleton s)) (hide (box s))
[%%expect{|
|}]

let () =
  let b = hide (box #{ a = #42s }) in
  assert (eq_i8 (unbox_addr b).#a #42s);
  assert (eq_i8 (unbox_singleton b).#a #42s)
[%%expect{|
|}]

(* [fr] is laid out like a boxed float, so an array of them can be a flat float
   array. *)
type fr = { inherit f : float# }
let () =
  let floats = Array.make 2 (hide { f = #3.25 }) in
  assert (float_bits_equal (box_float floats.(1).f) 3.25)
[%%expect{|
type fr = { inherit f : float#; }
|}]

(* [float] is already addressable, so [inherit] has no effect: these are still
   flat float records. *)
type ff = { inherit f : float }
type ff2 = { f1 : float; inherit f2 : float }
let () =
  let r = hide { f = 1.5 } and r2 = hide { f1 = 1.5; f2 = 2.5 } in
  assert (Obj.tag (Obj.repr r) = Obj.double_array_tag);
  assert (Obj.tag (Obj.repr r2) = Obj.double_array_tag);
  assert (r.f = 1.5 && r2.f1 = 1.5 && r2.f2 = 2.5)
[%%expect{|
type ff = { inherit f : float; }
type ff2 = { f1 : float; inherit f2 : float; }
|}]

(* [inherit] is also compatible with [@@represent_as_float_array]. *)
type uf = { inherit u : float# } [@@represent_as_float_array]
type uf2 = { u1 : float#; inherit u2 : float# } [@@represent_as_float_array]
let () =
  let r = hide { u = #1.5 } and r2 = hide { u1 = #1.5; u2 = #2.5 } in
  assert (Obj.tag (Obj.repr r) = Obj.double_array_tag);
  assert (Obj.tag (Obj.repr r2) = Obj.double_array_tag);
  assert (float_bits_equal (box_float r.u) 1.5);
  assert (float_bits_equal (box_float r2.u1) 1.5);
  assert (float_bits_equal (box_float r2.u2) 2.5)
[%%expect{|
type uf = { inherit u : float#; }
type uf2 = { u1 : float#; inherit u2 : float#; }
|}]

(* Layout-polymorphic construction, projection and matching *)
type ('a : any) binh = { inherit b : 'a }
let () =
  let[@inline never] poly_ mk x = { b = x } in
  let[@inline never] poly_ get r = r.b in
  let[@inline never] poly_ get_match { b } = b in
  let i8 = mk #42s and f = mk #3.25 in
  (* Same scalar, but an addressable specialization needs a block. *)
  let addr = mk #{ a = #42s } in
  check_shape (hide (box #{ a = #42s })) addr;
  assert (eq_i8 (get addr).#a #42s);
  assert (get_match (mk "hello") = "hello");
  check_shape (hide (box #{ b = #42s })) i8;
  check_shape (hide (box #3.25)) f;
  check_shape (hide (box #())) (mk #());
  assert (eq_i8 (get i8) #42s && eq_i8 (get_match i8) #42s);
  assert (eq_i8 (unbox (hide i8)).#b #42s);
  assert (float_bits_equal (box_float (get (hide f))) 3.25)
[%%expect{|
type ('a : any) binh = { inherit b : 'a; }
|}]

(* Printing a specialization must not try to read field 0 of an immediate. *)
let small = { b = #42s }
let empty = { b = #() }
let ordinary = { b = "hello" }
[%%expect{|
val small : int8# binh = {b = <abstr>}
val empty : unit# binh = {b = <void>}
val ordinary : string binh = {b = "hello"}
|}]

(* [stack_] is currently accepted even though this [inherit] record is an
   immediate. See the CR on [Pbox] in [Lambda.primitive_may_allocate]. *)
external is_immediate : 'a @ local -> bool = "%obj_is_int"
let () = assert (is_immediate (stack_ { b = #42s }))
[%%expect{|
external is_immediate : 'a @ local -> bool = "%obj_is_int"
|}]

type inner = #{ ix : int; iy : int }
type outer = { mutable u : inner; tag : int }

(* Aliasing and mutability. This test would fail on bytecode if [box] did not
   deeply copy.

   If we said that the boxed version was [Immutable], optimizations
   could cause a stale value to be read. Similarly, two different allocations
   could be CSE-ed away. *)
let () =
  let un = #{ u = #{ ix = Sys.opaque_identity 1; iy = 2 }; tag = 7 } in
  let r1 = (box un : outer @ global) in
  let r2 = (box un : outer @ global) in
  assert (r1 != r2);
  (* Write into the nested product in place. *)
  Stdlib_stable.Idx_mut.set r1 (.u.#ix) 10;
  assert (r1.u.#ix = 10 && r2.u.#ix = 1 && un.#u.#ix = 1);
  (* Replace the nested product wholesale. *)
  r1.u <- #{ ix = 20; iy = 30 };
  assert (r1.u.#iy = 30 && r2.u.#iy = 2 && un.#u.#iy = 2)
[%%expect{|
type inner = #{ ix : int; iy : int; }
type outer = { mutable u : inner; tag : int; }
|}]

(* In bytecode unboxed products are blocks, so [unbox] must copy deeply.
   Such records may be mutable, so unboxing must read the current contents. *)

let read_write_read (r : outer) =
  let before = unbox r in
  (* Write into the nested product in place. *)
  Stdlib_stable.Idx_mut.set r (.u.#ix) 10;
  let after = unbox r in
  assert (before.#u.#ix = 1 && after.#u.#ix = 10);
  (* Replace the nested product wholesale. *)
  r.u <- #{ ix = 20; iy = 30 };
  assert (before.#u.#iy = 2 && after.#u.#iy = 2 && (unbox r).#u.#iy = 30)

let () =
  read_write_read (Sys.opaque_identity { u = #{ ix = 1; iy = 2 }; tag = 7 })
[%%expect{|
val read_write_read : outer -> unit = <fun>
|}]

(* Abstraction. The client only sees [M.u], an abstract type of layout
   [value & value], so it cannot tell that [u box] is a record with a mutable
   field. [unbox] must still read its current contents. *)
module M : sig
  type u : value & value
  val make : int -> int -> u
  val c : u -> int
  val set_c : u box -> int -> unit
end = struct
  type t = { mutable c : int; d : int }
  type u = t#
  let make c d = #{ c; d }
  let c (#{ c; d = _ } : u) = c
  (* [u box] does not reduce to [t] through the alias, so annotate with [t] *)
  let set_c (r : t) v = r.c <- v
end

let () =
  let r = hide (box (M.make 1 0)) in
  let before = M.c (unbox r) in
  M.set_c r 2;
  let after = M.c (unbox r) in
  assert (before = 1 && after = 2)
[%%expect{|
module M :
  sig
    type u : value & value
    val make : int -> int -> u
    val c : u -> int
    val set_c : u box -> int -> unit
  end
|}]
