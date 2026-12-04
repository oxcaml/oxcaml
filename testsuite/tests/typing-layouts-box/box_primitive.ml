(* TEST
 include stdlib_stable;
 flags = "-extension layouts_alpha";
 flambda2;
 { expect; expect.opt; }
*)

external box : ('a : any). ('a[@local_opt]) -> ('a box[@local_opt]) = "%box" [@@layout_poly]
[%%expect{|
external box : ('a : any). ('a [@local_opt]) -> ('a box [@local_opt])
  = "%box" [@@layout_poly]
|}]

(* TESTING INVARIANT: boxing a value of an addressable layout produces a block
   with the same layout as a record with a single field of that type. When [t]
   is an unboxed record, the block has the same layout as the boxed record.

   Bare non-addressable layouts (which arise from the numbers themselves and
   from [inherit] fields) are instead boxed without a record wrapper: [float#]
   like [float], and [int#], [int8#], [int16#], [int32_u], [float32_u] (by its
   bits) and [unit#] as tagged immediates. *)

(* comparison using [Obj] to as polymorphic compare raises for mixed blocks *)

let native () = match Sys.backend_type with Native -> true | _ -> false

let same_shape (a : Obj.t) (b : Obj.t) =
  Obj.tag a = Obj.tag b
  && Obj.size a = Obj.size b
  && Obj.Uniform_or_mixed.(repr (of_block a) = repr (of_block b))

(* [boxed] must have the same shape as [record], the record it is supposed to
   be laid out like. Contents are read back by reinterpreting [boxed] as that
   record type with [Obj.magic]. *)
let check_shape boxed record =
  assert (same_shape (Obj.repr boxed) (Obj.repr record))
[%%expect{|
val native : unit -> bool = <fun>
val same_shape : Obj.t -> Obj.t -> bool = <fun>
val check_shape : 'a -> 'b -> unit = <fun>
|}]

external untag_int : int -> int# = "%int#_of_int"
external eq_int : int# -> int# -> bool = "%int#_equal"
external eq_i8 : int8# -> int8# -> bool = "%int8#_equal"
external eq_i16 : int16# -> int16# -> bool = "%int16#_equal"
external box_float : float# -> float = "%box_float"
external box_float32 : float32_u -> float32 = "%box_float32"
external box_int32 : int32_u -> int32 = "%box_int32"
external box_int64 : int64_u -> int64 = "%box_int64"
external box_nativeint : nativeint_u -> nativeint = "%box_nativeint"

let eq_f64 x y = Float.equal (box_float x) (box_float y)
let eq_f32 x y = box_float32 x = box_float32 y
let eq_i32 x y = Int32.equal (box_int32 x) (box_int32 y)
let eq_i64 x y = Int64.equal (box_int64 x) (box_int64 y)
let eq_n x y = Nativeint.equal (box_nativeint x) (box_nativeint y)
[%%expect{|
external untag_int : int -> int# = "%int#_of_int"
external eq_int : int# -> int# -> bool = "%int#_equal"
external eq_i8 : int8# -> int8# -> bool = "%int8#_equal"
external eq_i16 : int16# -> int16# -> bool = "%int16#_equal"
external box_float : float# -> float = "%box_float"
external box_float32 : float32_u -> float32 = "%box_float32"
external box_int32 : int32_u -> int32 = "%box_int32"
external box_int64 : int64_u -> int64 = "%box_int64"
external box_nativeint : nativeint_u -> nativeint = "%box_nativeint"
val eq_f64 : float# -> float# -> bool = <fun>
val eq_f32 : float32_u -> float32_u -> bool = <fun>
val eq_i32 : int32_u -> int32_u -> bool = <fun>
val eq_i64 : int64_u -> int64_u -> bool = <fun>
val eq_n : nativeint_u -> nativeint_u -> bool = <fun>
|}]

(* A string allocated at runtime so that the two blocks under comparison share
   a pointer rather than a statically allocated constant. *)
let s = String.make 3 'a'
[%%expect{|
val s : string = "aaa"
|}]

(* Values *)

type 'a vrec = { v : 'a }

type mixed = { mx : int64_u; my : string }
type with_product = { wp : #(int64_u * string); wq : int }
type all_flat = { af : float#; ag : int32_u }
type float_record = { fr1 : float; fr2 : float }
type variant = A of int64_u * string | B | C of #(float# * int)

(* Boxing a value gives a block shaped like [vrec] whose field is the value. *)
let check_value x =
  let boxed = box x in
  check_shape boxed { v = x };
  assert ((Obj.magic boxed : _ vrec).v == x)

let () =
  check_value 42;
  check_value s;
  check_value 3.25;
  check_value (Some s);
  check_value { mx = #1L; my = s };
  check_value { wp = #(#2L, s); wq = 3 };
  check_value { af = #1.5; ag = #4l };
  check_value { fr1 = 1.5; fr2 = 2.5 };
  check_value (A (#5L, s));
  check_value B;
  check_value (C #(#6.5, 7))
[%%expect{|
type 'a vrec = { v : 'a; }
type mixed = { mx : int64_u; my : string; }
type with_product = { wp : #(int64_u * string); wq : int; }
type all_flat = { af : float#; ag : int32_u; }
type float_record = { fr1 : float; fr2 : float; }
type variant = A of int64_u * string | B | C of #(float# * int)
val check_value : 'a -> unit = <fun>
|}]

(* Unboxed numbers. [int64_u] and [nativeint_u] are addressable, so they are
   boxed like a record with a single field. [float# box = float], so [float#] is
   boxed like [float]. *)

type i64rec = { i64 : int64_u }
type nrec = { n : nativeint_u }
[%%expect{|
type i64rec = { i64 : int64_u; }
type nrec = { n : nativeint_u; }
|}]

let () =
  let f : float = box #3.25 in
  check_shape f (Sys.opaque_identity 3.25);
  assert (Obj.tag (Obj.repr f) = Obj.double_tag && f = 3.25);
  check_shape (box #42L) { i64 = #42L };
  check_shape (box #42n) { n = #42n };
  assert (eq_i64 (Obj.magic (box #42L) : i64rec).i64 #42L);
  assert (eq_n (Obj.magic (box #42n) : nrec).n #42n)
[%%expect{|
|}]

(* Bare numbers that fit in an immediate are boxed as tagged immediates.
   [int# box = int], [int8# box = int8] and [int16# box = int16]. [int32_u box]
   and [float32_u box] are not [int32] and [float32], so they can be tagged too.
   A [float32_u] is tagged by its bits. *)

external untag_int8 : int8 -> int8# = "%untag_int8"
external untag_int16 : int16 -> int16# = "%untag_int16"
external unbox_int32 : int32 -> int32_u = "%unbox_int32"
external unbox_float32 : float32 -> float32_u = "%unbox_float32"

let check_tagged boxed expected =
  assert (Obj.is_int (Obj.repr boxed));
  assert ((Obj.magic boxed : int) = expected)

let float32_bits f = Int32.to_int (Stdlib_stable.Float32.to_bits f)
[%%expect{|
external untag_int8 : int8 -> int8# = "%untag_int8"
external untag_int16 : int16 -> int16# = "%untag_int16"
external unbox_int32 : int32 -> int32_u = "%unbox_int32"
external unbox_float32 : float32 -> float32_u = "%unbox_float32"
val check_tagged : 'a -> int -> unit = <fun>
val float32_bits : Stdlib_stable.Float32.t -> int = <fun>
|}]

let () =
  List.iter
    (fun i ->
      let boxed : int = box (untag_int i) in
      check_tagged boxed i)
    [42; -42; 0; max_int; min_int];
  List.iter
    (fun i ->
      let i = Stdlib_stable.Int8.of_int i in
      let boxed : int8 = box (untag_int8 i) in
      assert (boxed = i);
      check_tagged boxed (Stdlib_stable.Int8.to_int i))
    [42; -42; 0; 127; -128];
  List.iter
    (fun i ->
      let i = Stdlib_stable.Int16.of_int i in
      let boxed : int16 = box (untag_int16 i) in
      assert (boxed = i);
      check_tagged boxed (Stdlib_stable.Int16.to_int i))
    [42; -42; 0; 32767; -32768];
  List.iter
    (fun i -> check_tagged (box (unbox_int32 i)) (Int32.to_int i))
    [42l; -42l; 0l; Int32.max_int; Int32.min_int];
  List.iter
    (fun f -> check_tagged (box (unbox_float32 f)) (float32_bits f))
    Stdlib_stable.Float32.
      [3.25s; -3.25s; 0.0s; -0.0s; infinity; neg_infinity; quiet_nan;
       signaling_nan; max_float; min_float]
[%%expect{|
|}]

(* Unboxed products *)

type p_values = { a : int; b : string }
type p_flat_first = { c : int64_u; d : string }
type p_value_first = { e : string; f : int64_u }
type p_many = { g : int64_u; h : float#; k : string; l : int; m : int64_u }
type p_nested = { n1 : #(int64_u * string); n2 : float# }

let () =
  check_shape (box #(42, s)) { a = 42; b = s };
  let r : p_values = Obj.magic (box #(42, s)) in
  assert (r.a = 42 && r.b == s)
[%%expect{|
type p_values = { a : int; b : string; }
type p_flat_first = { c : int64_u; d : string; }
type p_value_first = { e : string; f : int64_u; }
type p_many = { g : int64_u; h : float#; k : string; l : int; m : int64_u; }
type p_nested = { n1 : #(int64_u * string); n2 : float#; }
|}]

let () =
  check_shape (box #(#42L, s)) { c = #42L; d = s };
  check_shape (box #(s, #42L)) { e = s; f = #42L };
  check_shape (box #(#1L, #2.5, s, 3, #4L))
    { g = #1L; h = #2.5; k = s; l = 3; m = #4L };
  check_shape (box #(#(#42L, s), #2.5)) { n1 = #(#42L, s); n2 = #2.5 };
  let r : p_flat_first = Obj.magic (box #(#42L, s)) in
  assert (eq_i64 r.c #42L && r.d == s);
  let r : p_many = Obj.magic (box #(#1L, #2.5, s, 3, #4L)) in
  assert (eq_i64 r.g #1L && eq_f64 r.h #2.5 && r.k == s && r.l = 3
          && eq_i64 r.m #4L)
[%%expect{|
|}]

type ur = { u1 : int64_u; u2 : string; u3 : int }

let () =
  let flat_first : p_flat_first = box #{ c = #42L; d = s } in
  check_shape flat_first { c = #42L; d = s };
  assert (eq_i64 flat_first.c #42L && flat_first.d == s);
  let value_first : p_value_first = box #{ e = s; f = #42L } in
  check_shape value_first { e = s; f = #42L };
  assert (value_first.e == s && eq_i64 value_first.f #42L);
  let many : p_many = box #{ g = #1L; h = #2.5; k = s; l = 3; m = #4L } in
  check_shape many { g = #1L; h = #2.5; k = s; l = 3; m = #4L };
  assert (eq_i64 many.g #1L && eq_f64 many.h #2.5 && many.k == s && many.l = 3
          && eq_i64 many.m #4L);
  let nested : p_nested = box #{ n1 = #(#42L, s); n2 = #2.5 } in
  check_shape nested { n1 = #(#42L, s); n2 = #2.5 };
  let #(n1a, n1b) = nested.n1 in
  assert (eq_i64 n1a #42L && n1b == s && eq_f64 nested.n2 #2.5);
  let boxed : ur = box #{ u1 = #42L; u2 = s; u3 = 7 } in
  check_shape boxed { u1 = #42L; u2 = s; u3 = 7 };
  assert (eq_i64 boxed.u1 #42L && boxed.u2 == s && boxed.u3 = 7)
[%%expect{|
type ur = { u1 : int64_u; u2 : string; u3 : int; }
|}]

(* Singleton products. A record whose only field is an unboxed product is laid
   out like that product, even when the product is wrapped in a singleton
   unboxed record. So boxing the tuple, and constructing or boxing either
   record, must all give blocks that agree. *)

type one_values = { p : #(int * string) }
type wrapped = #{ wt : #(int * string) }
type one_wrapped = { pw : wrapped }

let () =
  let check_values block =
    check_shape block { p = #(42, s) };
    let #(i, s') = (Obj.magic block : one_values).p in
    assert (i = 42 && s' == s)
  in
  check_values { p = #(42, s) };
  check_values { pw = #{ wt = #(42, s) } };
  check_values (box #(42, s));
  check_values (box #{ p = #(42, s) } : one_values);
  check_values (box #{ pw = #{ wt = #(42, s) } } : one_wrapped);
[%%expect{|
type one_values = { p : #(int * string); }
type wrapped = #{ wt : #(int * string); }
type one_wrapped = { pw : wrapped; }
|}]

(* All-void records *)

type one_void = { u : unit# }

let () =
  let boxed : one_void = box #{ u = #() } in
  check_shape boxed { u = #() };
  assert (Obj.size (Obj.repr boxed) = if native () then 0 else 1)
[%%expect{|
type one_void = { u : unit#; }
|}]

type all_void = { x : unit#; kept : unit# }

let () =
  let boxed : all_void = box #{ x = #(); kept = #() } in
  check_shape boxed { x = #(); kept = #() };
  assert ((not (native ())) || Obj.size (Obj.repr boxed) = 0)
[%%expect{|
type all_void = { x : unit#; kept : unit#; }
|}]

(* A bare void is not addressable, so it is boxed as an immediate.
   [unit# box = unit]. *)

let () =
  let boxed : unit = box #() in
  check_tagged boxed 0
[%%expect{|
|}]

(* Singleton records with a non-addressable field. The field is made
   addressable, so boxing the unboxed record gives a block laid out like the
   boxed record, not a tagged immediate or a boxed float. *)

type ai = { ai : int# }
type ai8 = { ai8 : int8# }
type ai16 = { ai16 : int16# }
type ai32 = { ai32 : int32_u }
type af32 = { af32 : float32_u }
type af64 = { af64 : float# }
[%%expect{|
type ai = { ai : int#; }
type ai8 = { ai8 : int8#; }
type ai16 = { ai16 : int16#; }
type ai32 = { ai32 : int32_u; }
type af32 = { af32 : float32_u; }
type af64 = { af64 : float#; }
|}]

let () =
  let boxed : ai = box #{ ai = untag_int 42 } in
  check_shape boxed { ai = untag_int 42 };
  assert (eq_int boxed.ai (untag_int 42));
  let boxed : ai8 = box #{ ai8 = #42s } in
  check_shape boxed { ai8 = #42s };
  assert (eq_i8 boxed.ai8 #42s);
  let boxed : ai16 = box #{ ai16 = #42S } in
  check_shape boxed { ai16 = #42S };
  assert (eq_i16 boxed.ai16 #42S);
  let boxed : ai32 = box #{ ai32 = #42l } in
  check_shape boxed { ai32 = #42l };
  assert (eq_i32 boxed.ai32 #42l);
  let boxed : af32 = box #{ af32 = #3.25s } in
  check_shape boxed { af32 = #3.25s };
  assert (eq_f32 boxed.af32 #3.25s);
  let boxed : af64 = box #{ af64 = #3.25 } in
  check_shape boxed { af64 = #3.25 };
  assert (eq_f64 boxed.af64 #3.25)
[%%expect{|
|}]

(* Such a block may be mutable, so each box is a fresh allocation and writes
   are observed. *)

type mut_i8 = { mutable mi8 : int8# }
type mut_f64 = { mutable mf64 : float# }

let () =
  let un = #{ mi8 = #1s } in
  let r1 = (box un : mut_i8 @ global) in
  let r2 = (box un : mut_i8 @ global) in
  assert (r1 != r2);
  r1.mi8 <- #2s;
  assert (eq_i8 r1.mi8 #2s && eq_i8 r2.mi8 #1s);
  let un = #{ mf64 = #1.5 } in
  let r1 = (box un : mut_f64 @ global) in
  let r2 = (box un : mut_f64 @ global) in
  assert (r1 != r2);
  r1.mf64 <- #2.5;
  assert (eq_f64 r1.mf64 #2.5 && eq_f64 r2.mf64 #1.5)
[%%expect{|
type mut_i8 = { mutable mi8 : int8#; }
type mut_f64 = { mutable mf64 : float#; }
|}]

(* Nesting singleton unboxed records does not change anything: the field is
   still addressable, and the box is laid out like the outermost record. *)

type in8 = #{ in8 : int8# }
type out8 = { out8 : in8 }
type in_f32 = #{ in_f32 : float32_u }
type out_f32 = { out_f32 : #(in_f32 * unit#) }

let () =
  let boxed : out8 = box #{ out8 = #{ in8 = #42s } } in
  check_shape boxed { out8 = #{ in8 = #42s } };
  assert (eq_i8 boxed.out8.#in8 #42s);
  let boxed : out_f32 = box #{ out_f32 = #(#{ in_f32 = #3.25s }, #()) } in
  check_shape boxed { out_f32 = #(#{ in_f32 = #3.25s }, #()) };
  let #(#{ in_f32 }, _) = boxed.out_f32 in
  assert (eq_f32 in_f32 #3.25s)
[%%expect{|
type in8 = #{ in8 : int8#; }
type out8 = { out8 : in8; }
type in_f32 = #{ in_f32 : float32_u; }
type out_f32 = { out_f32 : #(in_f32 * unit#); }
|}]

(* [inherit] fields are not made addressable, so an unboxed record with an
   [inherit] field is boxed like the field itself. There is no boxed record, so
   [t box] is abstract. *)

type ii8 = #{ inherit ii8 : int8# }
type ii32 = #{ inherit ii32 : int32_u }
type if32 = #{ inherit if32 : float32_u }
type if64 = #{ inherit if64 : float# }
type ivoid = #{ inherit ivoid : unit# }
type ii64 = #{ inherit ii64 : int64_u }
type iprod = #{ inherit iprod : #(int8# * string) }
type iprod_rec = { ipr1 : int8#; ipr2 : string }
[%%expect{|
type ii8 = #{ inherit ii8 : int8#; }
type ii32 = #{ inherit ii32 : int32_u; }
type if32 = #{ inherit if32 : float32_u; }
type if64 = #{ inherit if64 : float#; }
type ivoid = #{ inherit ivoid : unit#; }
type ii64 = #{ inherit ii64 : int64_u; }
type iprod = #{ inherit iprod : #(int8# * string); }
type iprod_rec = { ipr1 : int8#; ipr2 : string; }
|}]

let () =
  check_tagged (box #{ ii8 = untag_int8 (Stdlib_stable.Int8.of_int (-42)) })
    (-42);
  check_tagged (box #{ ii32 = unbox_int32 (-42l) }) (-42);
  check_tagged (box #{ if32 = unbox_float32 (-3.25s) })
    (float32_bits (-3.25s));
  check_tagged (box #{ ivoid = #() }) 0;
  let boxed = box #{ if64 = #3.25 } in
  check_shape boxed (Sys.opaque_identity 3.25);
  assert ((Obj.magic boxed : float) = 3.25);
  (* [inherit] on an addressable field changes nothing *)
  let boxed = box #{ ii64 = #42L } in
  check_shape boxed { i64 = #42L };
  assert (eq_i64 (Obj.magic boxed : i64rec).i64 #42L);
  (* A product is boxed as a block with one field per component *)
  let boxed = box #{ iprod = #(#42s, s) } in
  check_shape boxed { ipr1 = #42s; ipr2 = s };
  let r : iprod_rec = Obj.magic boxed in
  assert (eq_i8 r.ipr1 #42s && r.ipr2 == s)
[%%expect{|
|}]

(* Local allocation. We have to globalize before passing to [Obj] helpers *)

external globalize : 'a @ local -> 'a = "%obj_dup"
[%%expect{|
external globalize : 'a @ local -> 'a = "%obj_dup"
|}]

let () =
  let value @ local = box s in
  check_shape (globalize value) { v = s };
  let f @ local = box #3.25 in
  check_shape (globalize f) (Sys.opaque_identity 3.25);
  assert (globalize f = 3.25);
  let r @ local = box #{ af64 = #3.25 } in
  check_shape (globalize r) { af64 = #3.25 };
  assert (eq_f64 r.af64 #3.25);
  let record : p_many @ local = box #{ g = #1L; h = #2.5; k = s; l = 3; m = #4L } in
  check_shape (globalize record) { g = #1L; h = #2.5; k = s; l = 3; m = #4L };
  assert (eq_i64 record.g #1L && record.k == s && record.l = 3);
  let inner @ local = Some s in
  let outer @ local = box inner in
  assert ((Obj.magic (globalize outer) : string option vrec).v == inner)
[%%expect{|
|}]

(* Aliasing. This test would fail on bytecode if [box] did not deeply copy. *)

type inner = #{ ix : int; iy : int }
type outer = { mutable u : inner; tag : int }

let () =
  let un = #{ u = #{ ix = 1; iy = 2 }; tag = 7 } in
  let r : outer = box un in
  (* Write into the nested product in place. *)
  Stdlib_stable.Idx_mut.set r (.u.#ix) 10;
  assert (r.u.#ix = 10 && un.#u.#ix = 1);
  (* Replace the nested product wholesale. *)
  r.u <- #{ ix = 20; iy = 30 };
  assert (r.u.#iy = 30 && un.#u.#iy = 2)
[%%expect{|
type inner = #{ ix : int; iy : int; }
type outer = { mutable u : inner; tag : int; }
|}]

(* Mutability. If we said that the boxed version was [Immutable], optimizations
   could cause a stale value to be read. Simiarly, two different allocations
   could be CSE-ed away. *)
let () =
  let un = #{ u = #{ ix = Sys.opaque_identity 1; iy = 2 }; tag = 7 } in
  let r1 = (box un : outer @ global) in
  let r2 = (box un : outer @ global) in
  assert (r1 != r2);
  Stdlib_stable.Idx_mut.set r1 (.u.#ix) 40;
  assert (r1.u.#ix = 40 && r2.u.#ix = 1)
[%%expect{|
|}]
