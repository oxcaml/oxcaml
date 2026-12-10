open Stdlib

(* [%box] and [%unbox] on 512-bit vectors and masks, where the optimizer sees
   the box both as the mutable block that [%box] makes and as a boxed vector or
   mask: it flows into [%unbox_vec512] and [%unbox_mask], and into join points,
   loops and functions that expect a boxed vector or mask. The same layouts
   also hold the unboxed versions of records with a single such field, whose
   boxes are records. *)

external box : ('a : any). ('a[@local_opt]) -> ('a box[@local_opt]) = "%box"
[@@layout_poly]

external unbox : ('a : any). ('a box[@local_opt]) -> ('a[@local_opt])
  = "%unbox"
[@@layout_poly]

(* [box] without [local_opt], so that the box is always on the heap. *)
external box_heap : ('a : any). 'a -> 'a box = "%box" [@@layout_poly]

external opaque : ('a[@local_opt]) -> ('a[@local_opt]) = "%opaque"

external box_int64x8 : int64x8# -> int64x8 = "%box_vec512"
external unbox_int64x8 : (int64x8[@local_opt]) -> int64x8# = "%unbox_vec512"
external box_mask : mask# -> mask = "%box_mask"
external unbox_mask : (mask[@local_opt]) -> mask# = "%unbox_mask"

external int64x8_of_int64s :
  int64 ->
  int64 ->
  int64 ->
  int64 ->
  int64 ->
  int64 ->
  int64 ->
  int64 ->
  int64x8# = "" "vec512_of_int64s"
[@@noalloc] [@@unboxed]

external w0 : int64x8# -> int64 = "" "vec512_w0" [@@noalloc] [@@unboxed]
external w1 : int64x8# -> int64 = "" "vec512_w1" [@@noalloc] [@@unboxed]
external w2 : int64x8# -> int64 = "" "vec512_w2" [@@noalloc] [@@unboxed]
external w3 : int64x8# -> int64 = "" "vec512_w3" [@@noalloc] [@@unboxed]
external w4 : int64x8# -> int64 = "" "vec512_w4" [@@noalloc] [@@unboxed]
external w5 : int64x8# -> int64 = "" "vec512_w5" [@@noalloc] [@@unboxed]
external w6 : int64x8# -> int64 = "" "vec512_w6" [@@noalloc] [@@unboxed]
external w7 : int64x8# -> int64 = "" "vec512_w7" [@@noalloc] [@@unboxed]

external mask_of_int64 : int64 -> mask# = "" "mask_ret" [@@noalloc] [@@unboxed]
external int64_of_mask : mask# -> int64 = "" "mask_bits" [@@noalloc] [@@unboxed]

let check what ok = if not ok then Printf.printf "failed: %s\n" what

(* The vector whose words are [a], [a + 1], ..., [a + 7]. *)
let[@inline] vec a =
  let w i = Int64.add a (Int64.of_int i) in
  int64x8_of_int64s (w 0) (w 1) (w 2) (w 3) (w 4) (w 5) (w 6) (w 7)

let[@inline never] is v a =
  let eq w i = Int64.equal w (Int64.add a (Int64.of_int i)) in
  eq (w0 v) 0
  && eq (w1 v) 1
  && eq (w2 v) 2
  && eq (w3 v) 3
  && eq (w4 v) 4
  && eq (w5 v) 5
  && eq (w6 v) 6
  && eq (w7 v) 7

(* Adds 100 to each word of a vector. *)
let[@inline] bump v = vec (Int64.add (w0 v) 100L)

let[@inline never] is_mask m bits = Int64.equal (int64_of_mask m) bits
let[@inline] bump_mask m = mask_of_int64 (Int64.add (int64_of_mask m) 1L)

(* 512-bit vectors: a box made one way and unboxed the other way. *)

let[@inline never] unbox_vec_of_box (u : int64x8#) = unbox_int64x8 (box u)

let[@inline never] unbox_of_box_vec (u : int64x8#) : int64x8# =
  unbox (box_int64x8 u)

let () =
  let u = vec 10L in
  check "unbox_vec_of_box" (is (unbox_vec_of_box u) 10L);
  check "unbox_of_box_vec" (is (unbox_of_box_vec u) 10L)

(* 512-bit vectors: join points. *)

let[@inline never] join_box_or_box_vec c (u : int64x8#) (w : int64x8#) =
  let b : int64x8 = if c then box u else box_int64x8 w in
  unbox_int64x8 b

let[@inline never] join_box_or_box_vec_heap c (u : int64x8#) (w : int64x8#) =
  let b : int64x8 = if c then box_heap u else box_int64x8 w in
  unbox_int64x8 b

let[@inline never] join_box_or_box c (u : int64x8#) (w : int64x8#) =
  let b : int64x8 = if c then box u else box (bump w) in
  unbox_int64x8 b

let[@inline never] join_generic_unbox c (u : int64x8#) w : int64x8# =
  let b : int64x8 = if c then box u else box_int64x8 w in
  unbox b

let[@inline never] join_box_vec_generic_unbox c (u : int64x8#) w : int64x8# =
  let b : int64x8 = if c then box_int64x8 u else box_int64x8 w in
  unbox b

let[@inline never] join_match n (u : int64x8#) (w : int64x8#) (p : int64x8) =
  let b : int64x8 =
    match n with
    | 0 -> box u
    | 1 -> box_int64x8 w
    | 2 -> p
    | 3 -> box (bump u)
    | _ -> box_heap (bump w)
  in
  unbox_int64x8 b

let () =
  let u = vec 10L and w = vec 20L in
  let p = box_int64x8 (vec 30L) in
  let q : int64x8 = opaque (box_heap (vec 40L)) in
  check "join_box_or_box_vec true" (is (join_box_or_box_vec true u w) 10L);
  check "join_box_or_box_vec false" (is (join_box_or_box_vec false u w) 20L);
  check "join_box_or_box_vec_heap true"
    (is (join_box_or_box_vec_heap true u w) 10L);
  check "join_box_or_box_vec_heap false"
    (is (join_box_or_box_vec_heap false u w) 20L);
  check "join_box_or_box true" (is (join_box_or_box true u w) 10L);
  check "join_box_or_box false" (is (join_box_or_box false u w) 120L);
  check "join_generic_unbox true" (is (join_generic_unbox true u w) 10L);
  check "join_generic_unbox false" (is (join_generic_unbox false u w) 20L);
  check "join_box_vec_generic_unbox true"
    (is (join_box_vec_generic_unbox true u w) 10L);
  check "join_box_vec_generic_unbox false"
    (is (join_box_vec_generic_unbox false u w) 20L);
  check "join_match 0" (is (join_match 0 u w p) 10L);
  check "join_match 1" (is (join_match 1 u w p) 20L);
  check "join_match 2" (is (join_match 2 u w p) 30L);
  check "join_match 2, box" (is (join_match 2 u w q) 40L);
  check "join_match 3" (is (join_match 3 u w p) 110L);
  check "join_match 4" (is (join_match 4 u w p) 120L)

(* 512-bit vectors: loops, wrappers, physical equality and toplevel boxes. *)

let[@inline never] loop_rec n (u : int64x8#) =
  let rec go i (acc : int64x8) =
    if i = 0
    then unbox_int64x8 acc
    else if i land 1 = 0
    then go (i - 1) (box (bump (unbox_int64x8 acc)))
    else go (i - 1) (box_int64x8 (bump (unbox acc)))
  in
  go n (box u)

let[@inline never] loop_for n (u : int64x8#) =
  let r = ref (box u : int64x8) in
  for _ = 1 to n do
    r := box (bump (unbox_int64x8 !r))
  done;
  unbox_int64x8 !r

let[@inline] box_inline (u : int64x8#) : int64x8 = box u
let[@inline never] box_never (u : int64x8#) : int64x8 = box u
let[@inline] unbox_inline (b : int64x8) : int64x8# = unbox b
let[@inline never] unbox_never (b : int64x8) : int64x8# = unbox b
let[@inline never] box_vec_never (u : int64x8#) = box_int64x8 u
let[@inline never] unbox_vec_never (b : int64x8) = unbox_int64x8 b

let[@inline never] box_poly_never : ('a : vec512). 'a -> 'a box =
 fun x -> box x

let[@inline] unbox_poly_inline : ('a : vec512). 'a box -> 'a = fun b -> unbox b

let[@inline never] id (b : int64x8) = b

let[@inline never] phys_equal (u : int64x8#) =
  let b : int64x8 = box_heap u in
  let b' = id b in
  let _ = unbox_int64x8 b' in
  b == b' && b' == b

let top_box : int64x8 = box_heap (vec 50L)
let top_box_vec : int64x8 = box_int64x8 (vec 60L)

let () =
  let u = vec 10L in
  check "loop_rec 0" (is (loop_rec 0 u) 10L);
  check "loop_rec 3" (is (loop_rec 3 u) 310L);
  check "loop_for 0" (is (loop_for 0 u) 10L);
  check "loop_for 2" (is (loop_for 2 u) 210L);
  check "box_inline, unbox_vec_never" (is (unbox_vec_never (box_inline u)) 10L);
  check "box_never, unbox_int64x8" (is (unbox_int64x8 (box_never u)) 10L);
  check "box_vec_never, unbox_inline" (is (unbox_inline (box_vec_never u)) 10L);
  check "box_vec_never, unbox_never" (is (unbox_never (box_vec_never u)) 10L);
  check "box_poly_never, unbox_vec_never"
    (is (unbox_vec_never (box_poly_never u)) 10L);
  check "box_vec_never, unbox_poly_inline"
    (is (unbox_poly_inline (box_vec_never u)) 10L);
  check "phys_equal" (phys_equal u);
  check "top_box" (is (unbox_int64x8 top_box) 50L);
  check "top_box_vec" (is (unbox top_box_vec) 60L)

(* Records with a single 512-bit vector field. *)

type iv = { x : int64x8# }
type mv = { mutable lane : int64x8# }

let[@inline never] iv_join c (u : int64x8#) (w : int64x8#) =
  let b : iv = if c then box #{ x = u } else { x = w } in
  #(b.x, (unbox b).#x)

let[@inline never] iv_unbox_param (b : iv) = (unbox b).#x

let[@inline never] mv_join c (u : int64x8#) (w : int64x8#) (z : int64x8#) =
  let b : mv = if c then box #{ lane = u } else { lane = w } in
  let before = (unbox b).#lane in
  b.lane <- z;
  #(before, (unbox b).#lane)

let[@inline never] mv_distinct (r : mv#) (w : int64x8#) =
  let b1 = box r in
  let b2 = box r in
  b1.lane <- w;
  #(b1 != b2, (unbox b1).#lane, (unbox b2).#lane)

let[@inline never] mv_loop n (u : int64x8#) =
  let b : mv = box #{ lane = u } in
  for _ = 1 to n do
    b.lane <- bump (unbox b).#lane
  done;
  (unbox b).#lane

let () =
  let u = vec 10L and w = vec 20L and z = vec 70L in
  let #(field, unboxed) = iv_join true u w in
  check "iv_join true field" (is field 10L);
  check "iv_join true unboxed" (is unboxed 10L);
  let #(field, unboxed) = iv_join false u w in
  check "iv_join false field" (is field 20L);
  check "iv_join false unboxed" (is unboxed 20L);
  check "iv_unbox_param, literal" (is (iv_unbox_param { x = u }) 10L);
  check "iv_unbox_param, box" (is (iv_unbox_param (box #{ x = w })) 20L);
  let #(before, after) = mv_join true u w z in
  check "mv_join true before" (is before 10L);
  check "mv_join true after" (is after 70L);
  let #(before, after) = mv_join false u w z in
  check "mv_join false before" (is before 20L);
  check "mv_join false after" (is after 70L);
  let #(distinct, unboxed1, unboxed2) = mv_distinct #{ lane = u } w in
  check "mv_distinct" distinct;
  check "mv_distinct unboxed1" (is unboxed1 20L);
  check "mv_distinct unboxed2" (is unboxed2 10L);
  check "mv_loop 0" (is (mv_loop 0 u) 10L);
  check "mv_loop 3" (is (mv_loop 3 u) 310L)

(* Masks: a box made one way and unboxed the other way. *)

let[@inline never] unbox_mask_of_box (m : mask#) = unbox_mask (box m)

let[@inline never] unbox_of_box_mask (m : mask#) : mask# = unbox (box_mask m)

let () =
  let m = mask_of_int64 0x5678L in
  check "unbox_mask_of_box" (is_mask (unbox_mask_of_box m) 0x5678L);
  check "unbox_of_box_mask" (is_mask (unbox_of_box_mask m) 0x5678L)

(* Masks: join points. *)

let[@inline never] mask_join_box_or_box_mask c (m : mask#) (n : mask#) =
  let b : mask = if c then box m else box_mask n in
  unbox_mask b

let[@inline never] mask_join_box_or_box_mask_heap c (m : mask#) (n : mask#) =
  let b : mask = if c then box_heap m else box_mask n in
  unbox_mask b

let[@inline never] mask_join_box_or_box c (m : mask#) (n : mask#) =
  let b : mask = if c then box m else box (bump_mask n) in
  unbox_mask b

let[@inline never] mask_join_generic_unbox c (m : mask#) (n : mask#) : mask# =
  let b : mask = if c then box m else box_mask n in
  unbox b

let[@inline never] mask_join_box_mask_generic_unbox c (m : mask#) n : mask# =
  let b : mask = if c then box_mask m else box_mask n in
  unbox b

let[@inline never] mask_join_match k (m : mask#) (n : mask#) (p : mask) =
  let b : mask =
    match k with
    | 0 -> box m
    | 1 -> box_mask n
    | 2 -> p
    | 3 -> box (bump_mask m)
    | _ -> box_heap (bump_mask n)
  in
  unbox_mask b

let () =
  let m = mask_of_int64 0x10L and n = mask_of_int64 0x20L in
  let p = box_mask (mask_of_int64 0x30L) in
  let q : mask = opaque (box_heap (mask_of_int64 0x40L)) in
  check "mask_join_box_or_box_mask true"
    (is_mask (mask_join_box_or_box_mask true m n) 0x10L);
  check "mask_join_box_or_box_mask false"
    (is_mask (mask_join_box_or_box_mask false m n) 0x20L);
  check "mask_join_box_or_box_mask_heap true"
    (is_mask (mask_join_box_or_box_mask_heap true m n) 0x10L);
  check "mask_join_box_or_box_mask_heap false"
    (is_mask (mask_join_box_or_box_mask_heap false m n) 0x20L);
  check "mask_join_box_or_box true"
    (is_mask (mask_join_box_or_box true m n) 0x10L);
  check "mask_join_box_or_box false"
    (is_mask (mask_join_box_or_box false m n) 0x21L);
  check "mask_join_generic_unbox true"
    (is_mask (mask_join_generic_unbox true m n) 0x10L);
  check "mask_join_generic_unbox false"
    (is_mask (mask_join_generic_unbox false m n) 0x20L);
  check "mask_join_box_mask_generic_unbox true"
    (is_mask (mask_join_box_mask_generic_unbox true m n) 0x10L);
  check "mask_join_box_mask_generic_unbox false"
    (is_mask (mask_join_box_mask_generic_unbox false m n) 0x20L);
  check "mask_join_match 0" (is_mask (mask_join_match 0 m n p) 0x10L);
  check "mask_join_match 1" (is_mask (mask_join_match 1 m n p) 0x20L);
  check "mask_join_match 2" (is_mask (mask_join_match 2 m n p) 0x30L);
  check "mask_join_match 2, box" (is_mask (mask_join_match 2 m n q) 0x40L);
  check "mask_join_match 3" (is_mask (mask_join_match 3 m n p) 0x11L);
  check "mask_join_match 4" (is_mask (mask_join_match 4 m n p) 0x21L)

(* Masks: loops, wrappers, physical equality and toplevel boxes. *)

let[@inline never] mask_loop_rec k (m : mask#) =
  let rec go i (acc : mask) =
    if i = 0
    then unbox_mask acc
    else if i land 1 = 0
    then go (i - 1) (box (bump_mask (unbox_mask acc)))
    else go (i - 1) (box_mask (bump_mask (unbox acc)))
  in
  go k (box m)

let[@inline never] mask_loop_for k (m : mask#) =
  let r = ref (box m : mask) in
  for _ = 1 to k do
    r := box (bump_mask (unbox_mask !r))
  done;
  unbox_mask !r

let[@inline] mask_box_inline (m : mask#) : mask = box m
let[@inline never] mask_box_never (m : mask#) : mask = box m
let[@inline] mask_unbox_inline (b : mask) : mask# = unbox b
let[@inline never] mask_unbox_never (b : mask) : mask# = unbox b
let[@inline never] box_mask_never (m : mask#) = box_mask m
let[@inline never] unbox_mask_never (b : mask) = unbox_mask b

let[@inline never] mask_id (b : mask) = b

let[@inline never] mask_phys_equal (m : mask#) =
  let b : mask = box_heap m in
  let b' = mask_id b in
  let _ = unbox_mask b' in
  b == b' && b' == b

let top_mask : mask = box_heap (mask_of_int64 0x50L)
let top_box_mask : mask = box_mask (mask_of_int64 0x60L)

let () =
  let m = mask_of_int64 0x10L in
  check "mask_loop_rec 0" (is_mask (mask_loop_rec 0 m) 0x10L);
  check "mask_loop_rec 3" (is_mask (mask_loop_rec 3 m) 0x13L);
  check "mask_loop_for 0" (is_mask (mask_loop_for 0 m) 0x10L);
  check "mask_loop_for 2" (is_mask (mask_loop_for 2 m) 0x12L);
  check "mask_box_inline, unbox_mask_never"
    (is_mask (unbox_mask_never (mask_box_inline m)) 0x10L);
  check "mask_box_never, unbox_mask"
    (is_mask (unbox_mask (mask_box_never m)) 0x10L);
  check "box_mask_never, mask_unbox_inline"
    (is_mask (mask_unbox_inline (box_mask_never m)) 0x10L);
  check "box_mask_never, mask_unbox_never"
    (is_mask (mask_unbox_never (box_mask_never m)) 0x10L);
  check "mask_phys_equal" (mask_phys_equal m);
  check "top_mask" (is_mask (unbox_mask top_mask) 0x50L);
  check "top_box_mask" (is_mask (unbox top_box_mask) 0x60L)

(* Records with a single mask field. *)

type im = { k : mask# }
type mm = { mutable bits : mask# }

let[@inline never] im_join c (m : mask#) (n : mask#) =
  let b : im = if c then box #{ k = m } else { k = n } in
  #(b.k, (unbox b).#k)

let[@inline never] mm_join c (m : mask#) (n : mask#) (z : mask#) =
  let b : mm = if c then box #{ bits = m } else { bits = n } in
  let before = (unbox b).#bits in
  b.bits <- z;
  #(before, (unbox b).#bits)

let[@inline never] mm_distinct (r : mm#) (n : mask#) =
  let b1 = box r in
  let b2 = box r in
  b1.bits <- n;
  #(b1 != b2, (unbox b1).#bits, (unbox b2).#bits)

let () =
  let m = mask_of_int64 0x10L and n = mask_of_int64 0x20L in
  let z = mask_of_int64 0x70L in
  let #(field, unboxed) = im_join true m n in
  check "im_join true field" (is_mask field 0x10L);
  check "im_join true unboxed" (is_mask unboxed 0x10L);
  let #(field, unboxed) = im_join false m n in
  check "im_join false field" (is_mask field 0x20L);
  check "im_join false unboxed" (is_mask unboxed 0x20L);
  let #(before, after) = mm_join true m n z in
  check "mm_join true before" (is_mask before 0x10L);
  check "mm_join true after" (is_mask after 0x70L);
  let #(before, after) = mm_join false m n z in
  check "mm_join false before" (is_mask before 0x20L);
  check "mm_join false after" (is_mask after 0x70L);
  let #(distinct, unboxed1, unboxed2) = mm_distinct #{ bits = m } n in
  check "mm_distinct" distinct;
  check "mm_distinct unboxed1" (is_mask unboxed1 0x20L);
  check "mm_distinct unboxed2" (is_mask unboxed2 0x10L)
