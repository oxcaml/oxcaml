(* TEST
 modules = "stubs.c";
 flags = "-extension layouts_alpha -extension simd_beta";
 flambda2;
 {
   native;
 }
 {
   flags += " -O3";
   native;
 }
*)

(* [%box] and [%unbox] on SIMD vectors. A vector type [t] has an unboxed
   version, and [t# box = t]. So, as in [generated_box_unbox_test.ml], we build
   an unboxed [u] and a boxed [b] with the same contents, [b] without using
   [box], and check that:

   - boxing [u] gives [b], down to the header of the block;
   - unboxing [b] gives [u];
   - boxing then unboxing, and unboxing then boxing, are the identity.

   The vector builtins have no bytecode implementation, so these are not part
   of the generated test, which also runs in bytecode. *)

external box : ('a : any). ('a[@local_opt]) -> ('a box[@local_opt]) = "%box"
[@@layout_poly]

external unbox : ('a : any). ('a box[@local_opt]) -> ('a[@local_opt])
  = "%unbox"
[@@layout_poly]

let check what ok = if not ok then failwith ("failed: " ^ what)

(* Prevents the optimizer from simplifying [unbox (box x)]. *)
external hide : ('a[@local_opt]) -> ('a[@local_opt]) = "%opaque"

(* Whether two blocks have the same header. Polymorphic comparison cannot be
   used for this, as it raises on mixed blocks. *)
let same_shape (a : Obj.t) (b : Obj.t) =
  Obj.tag a = Obj.tag b
  && Obj.size a = Obj.size b
  && Obj.Uniform_or_mixed.(repr (of_block a) = repr (of_block b))

external globalize : 'a @ local -> 'a = "%obj_dup"

(* Vectors. They are built with compiler builtins, as in
   [typing-layouts-arrays/vector_elem.ml], and boxed without [box] with the
   dedicated primitives. *)

external int64x2_of_int64 : int64 -> int64x2#
  = "caml_vec128_unreachable" "caml_int64x2_low_of_int64"
  [@@noalloc] [@@unboxed] [@@builtin]
external int64_of_int64x2 : int64x2# -> int64
  = "caml_vec128_unreachable" "caml_int64x2_low_to_int64"
  [@@noalloc] [@@unboxed] [@@builtin]
external interleave_low_64 : int64x2# -> int64x2# -> int64x2#
  = "caml_vec128_unreachable" "caml_simd_vec128_interleave_low_64"
  [@@noalloc] [@@unboxed] [@@builtin]
external interleave_high_64 : int64x2# -> int64x2# -> int64x2#
  = "caml_vec128_unreachable" "caml_simd_vec128_interleave_high_64"
  [@@noalloc] [@@unboxed] [@@builtin]
external join_vec256 : int64x2# -> int64x2# -> int64x4# = "%join_vec256"
external split_vec256 : int64x4# -> #(int64x2# * int64x2#) = "%split_vec256"

external box_int64x2 : int64x2# -> int64x2 = "%box_vec128"
external unbox_int64x2 : (int64x2[@local_opt]) -> int64x2# = "%unbox_vec128"
external box_int64x4 : int64x4# -> int64x4 = "%box_vec256"
external unbox_int64x4 : (int64x4[@local_opt]) -> int64x4# = "%unbox_vec256"

let int64x2 lo hi =
  interleave_low_64 (int64x2_of_int64 lo) (int64x2_of_int64 hi)
let low v = int64_of_int64x2 v
let high v = int64_of_int64x2 (interleave_high_64 v v)

let int64x4 a b c d = join_vec256 (int64x2 a b) (int64x2 c d)

let eq_int64x2_u x y =
  Int64.equal (low x) (low y) && Int64.equal (high x) (high y)
let eq_int64x2 (x : int64x2 @ local) (y : int64x2 @ local) =
  eq_int64x2_u (unbox_int64x2 x) (unbox_int64x2 y)

let eq_int64x4_u x y =
  let #(x_low, x_high) = split_vec256 x in
  let #(y_low, y_high) = split_vec256 y in
  eq_int64x2_u x_low y_low && eq_int64x2_u x_high y_high
let eq_int64x4 (x : int64x4 @ local) (y : int64x4 @ local) =
  eq_int64x4_u (unbox_int64x4 x) (unbox_int64x4 y)

(* [int64x2# box = int64x2] *)
let () =
  let u = int64x2 1L 2L in
  let b = box_int64x2 (int64x2 1L 2L) in
  let boxed = hide (box u) in
  Gc.compact ();
  check "int64x2#: box u = b" (eq_int64x2 boxed b);
  check "int64x2#: box u has the shape of b"
    (same_shape (Obj.repr boxed) (Obj.repr b));
  check "int64x2#: unbox b = u" (eq_int64x2_u (unbox (hide b)) u);
  check "int64x2#: unbox (box u) = u" (eq_int64x2_u (unbox boxed) u);
  check "int64x2#: box (unbox b) = b"
    (eq_int64x2 (box (unbox (hide b) : int64x2#)) b);
  let boxed @ local = hide (box u) in
  check "int64x2#: local: box u = b" (eq_int64x2 boxed b);
  check "int64x2#: local: box u has the shape of b"
    (same_shape (Obj.repr (globalize boxed)) (Obj.repr b))

(* [int64x4# box = int64x4] *)
let () =
  let u = int64x4 1L 2L 3L 4L in
  let b = box_int64x4 (int64x4 1L 2L 3L 4L) in
  let boxed = hide (box u) in
  Gc.compact ();
  check "int64x4#: box u = b" (eq_int64x4 boxed b);
  check "int64x4#: box u has the shape of b"
    (same_shape (Obj.repr boxed) (Obj.repr b));
  check "int64x4#: unbox b = u" (eq_int64x4_u (unbox (hide b)) u);
  check "int64x4#: unbox (box u) = u" (eq_int64x4_u (unbox boxed) u);
  check "int64x4#: box (unbox b) = b"
    (eq_int64x4 (box (unbox (hide b) : int64x4#)) b)

(* A record with a vector field, so a mixed block with the vector in its flat
   part. [vrec# box = vrec]. *)

type vrec = { mutable v : int64x2#; tag : int }

let eq_vrec (x : vrec) (y : vrec) = eq_int64x2_u x.v y.v && x.tag = y.tag
let eq_vrec_u (x : vrec#) (y : vrec#) =
  eq_int64x2_u x.#v y.#v && x.#tag = y.#tag

let () =
  let u = #{ v = int64x2 1L 2L; tag = 7 } in
  let b = { v = int64x2 1L 2L; tag = 7 } in
  let boxed = hide (box u) in
  Gc.compact ();
  check "vrec#: box u = b" (eq_vrec boxed b);
  check "vrec#: box u has the shape of b"
    (same_shape (Obj.repr boxed) (Obj.repr b));
  check "vrec#: unbox b = u" (eq_vrec_u (unbox (hide b)) u);
  check "vrec#: unbox (box u) = u" (eq_vrec_u (unbox boxed) u);
  check "vrec#: box (unbox b) = b" (eq_vrec (box (unbox (hide b) : vrec#)) b);
  (* Each box is a fresh mutable block: a write to one box is seen by [unbox],
     but not by another box of the same value. *)
  let box1 = hide (box u) in
  let box2 = hide (box u) in
  check "vrec#: each box is a fresh block" (box1 != box2);
  box1.v <- int64x2 20L 30L;
  check "vrec#: unbox sees writes"
    (eq_vrec_u (unbox (hide box1)) #{ v = int64x2 20L 30L; tag = 7 });
  check "vrec#: writes to one box are not seen by another" (eq_vrec box2 b)

(* [unbox] sees writes to a mutable singleton vector record. *)

type vsingle = { mutable lane : int64x2# }

let[@inline never] unbox_around_write (b : vsingle) lane =
  let before = (unbox b : vsingle#).#lane in
  b.lane <- lane;
  let after = (unbox b : vsingle#).#lane in
  #(before, after)

let () =
  let b = { lane = int64x2 1L 2L } in
  let #(before, after) = unbox_around_write b (int64x2 3L 4L) in
  check "vsingle#: unbox before a write" (eq_int64x2_u before (int64x2 1L 2L));
  check "vsingle#: unbox after a write" (eq_int64x2_u after (int64x2 3L 4L))

(* Each box is a fresh mutable block, even when the boxes are not hidden from
   the optimizer. *)
let[@inline never] box_twice (u : vsingle#) = box u, box u

let () =
  let box1, box2 = box_twice #{ lane = int64x2 1L 2L } in
  check "vsingle#: each box is a fresh block" (box1 != box2);
  box1.lane <- int64x2 3L 4L;
  check "vsingle#: writes to one box are not seen by another"
    (eq_int64x2_u box2.lane (int64x2 1L 2L))

(* A box of a vector is a boxed vector, so it can be passed to the vector
   primitives and builtins even when the optimizer sees where it comes from. *)

external low_of_boxed : int64x2 -> int64
  = "caml_vec128_unreachable" "caml_int64x2_low_to_int64"
  [@@noalloc] [@@unboxed] [@@builtin]

let[@inline never] unbox_vec128_of_box (u : int64x2#) = unbox_int64x2 (box u)

let[@inline never] unbox_vec256_of_box (u : int64x4#) = unbox_int64x4 (box u)

let[@inline never] builtin_of_box (u : int64x2#) = low_of_boxed (box u)

let () =
  check "int64x2#: unbox_vec128 (box u) = u"
    (eq_int64x2_u (unbox_vec128_of_box (int64x2 1L 2L)) (int64x2 1L 2L));
  check "int64x4#: unbox_vec256 (box u) = u"
    (eq_int64x4_u
       (unbox_vec256_of_box (int64x4 1L 2L 3L 4L))
       (int64x4 1L 2L 3L 4L));
  check "int64x2#: builtin on box u"
    (Int64.equal (builtin_of_box (int64x2 5L 6L)) 5L)
