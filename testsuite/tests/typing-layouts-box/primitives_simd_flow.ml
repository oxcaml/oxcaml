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
 {
   flags += " -Oclassic";
   native;
 }
 {
   flags += " -flambda2-reaper";
   native;
 }
 {
   flags += " -O3 -flambda2-reaper -reaper-local-fields";
   native;
 }
 {
   flags += " -O3 -flambda2-join-algorithm=n-way";
   native;
 }
*)

(* [%box] and [%unbox] on SIMD vectors, where the optimizer sees the box both
   as the mutable block that [%box] makes and as a boxed vector: a vector type
   [t] has [t# box = t], so a box flows into the vector primitives, and into
   join points, loops and functions that expect a boxed vector. The same
   layout also holds the unboxed versions of records with a single vector
   field, whose boxes are records.

   The tests of [primitives_simd.ml] hide most values from the optimizer.
   These do not. *)

external box : ('a : any). ('a[@local_opt]) -> ('a box[@local_opt]) = "%box"
[@@layout_poly]

external unbox : ('a : any). ('a box[@local_opt]) -> ('a[@local_opt])
  = "%unbox"
[@@layout_poly]

(* [box] without [local_opt], so that the box is always on the heap. *)
external box_heap : ('a : any). 'a -> 'a box = "%box" [@@layout_poly]

let check what ok = if not ok then failwith ("failed: " ^ what)

external opaque : ('a[@local_opt]) -> ('a[@local_opt]) = "%opaque"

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
external low_of_boxed : int64x2 -> int64
  = "caml_vec128_unreachable" "caml_int64x2_low_to_int64"
  [@@noalloc] [@@unboxed] [@@builtin]
external join_vec256 : int64x2# -> int64x2# -> int64x4# = "%join_vec256"
external split_vec256 : int64x4# -> #(int64x2# * int64x2#) = "%split_vec256"

external box_int64x2 : int64x2# -> int64x2 = "%box_vec128"
external unbox_int64x2 : (int64x2[@local_opt]) -> int64x2# = "%unbox_vec128"
external box_int64x4 : int64x4# -> int64x4 = "%box_vec256"
external unbox_int64x4 : (int64x4[@local_opt]) -> int64x4# = "%unbox_vec256"

let[@inline] vec lo hi =
  interleave_low_64 (int64x2_of_int64 lo) (int64x2_of_int64 hi)
let[@inline] low v = int64_of_int64x2 v
let[@inline] high v = int64_of_int64x2 (interleave_high_64 v v)

(* Swaps the two halves of a vector. *)
let[@inline] swap v = interleave_low_64 (interleave_high_64 v v) v

let[@inline never] is v lo hi =
  Int64.equal (low v) lo && Int64.equal (high v) hi

(* A box made one way and unboxed the other way, in the same function. *)

let[@inline never] unbox_vec_of_box (u : int64x2#) = unbox_int64x2 (box u)

let[@inline never] unbox_vec_of_box_heap (u : int64x2#) =
  unbox_int64x2 (box_heap u)

let[@inline never] unbox_of_box_vec (u : int64x2#) : int64x2# =
  unbox (box_int64x2 u)

let[@inline never] unbox_of_box_vec_local c (u : int64x2#) w : int64x2# =
  let[@inline never] local_unbox (b : int64x2) : int64x2# = unbox b in
  local_unbox (if c then box_int64x2 u else box_int64x2 w)

let () =
  let u = vec 1L 2L and w = vec 3L 4L in
  check "unbox_vec_of_box" (is (unbox_vec_of_box u) 1L 2L);
  check "unbox_vec_of_box_heap" (is (unbox_vec_of_box_heap u) 1L 2L);
  check "unbox_of_box_vec" (is (unbox_of_box_vec u) 1L 2L);
  check "unbox_of_box_vec_local true"
    (is (unbox_of_box_vec_local true u w) 1L 2L);
  check "unbox_of_box_vec_local false"
    (is (unbox_of_box_vec_local false u w) 3L 4L)

(* Join points: the box is the result of a conditional or of a match, and at
   least one branch is a [box]. *)

let[@inline never] join_box_or_box_vec c (u : int64x2#) (w : int64x2#) =
  let b : int64x2 = if c then box u else box_int64x2 w in
  unbox_int64x2 b

let[@inline never] join_box_or_box_vec_heap c (u : int64x2#) (w : int64x2#) =
  let b : int64x2 = if c then box_heap u else box_int64x2 w in
  unbox_int64x2 b

let escaped : int64x2 option ref = ref None

let[@inline never] join_box_or_box_vec_escaping c (u : int64x2#) w =
  let b : int64x2 = if c then box u else box_int64x2 w in
  escaped := Some b;
  unbox_int64x2 b

let[@inline never] join_box_or_box c (u : int64x2#) (w : int64x2#) =
  let b : int64x2 = if c then box u else box (swap w) in
  unbox_int64x2 b

let[@inline never] join_box_or_param c (u : int64x2#) (p : int64x2) =
  let b : int64x2 = if c then box u else p in
  unbox_int64x2 b

let[@inline never] join_generic_unbox c (u : int64x2#) (w : int64x2#) =
  let b : int64x2 = if c then box u else box_int64x2 w in
  (unbox b : int64x2#)

let[@inline never] join_box_vec_generic_unbox c (u : int64x2#) w : int64x2# =
  let b : int64x2 = if c then box_int64x2 u else box_int64x2 w in
  unbox b

let[@inline never] join_builtin c (u : int64x2#) (w : int64x2#) =
  let b : int64x2 = if c then box u else box_int64x2 w in
  low_of_boxed b

let[@inline never] join_both_unboxes c (u : int64x2#) (w : int64x2#) =
  let b : int64x2 = if c then box u else box_int64x2 w in
  let x = unbox_int64x2 b in
  let y : int64x2# = unbox b in
  interleave_low_64 x (swap y)

let[@inline never] join_match n (u : int64x2#) (w : int64x2#) (p : int64x2) =
  let b : int64x2 =
    match n with
    | 0 -> box u
    | 1 -> box_int64x2 w
    | 2 -> p
    | 3 -> box (swap u)
    | _ -> box_heap (swap w)
  in
  unbox_int64x2 b

let[@inline never] join_nested c d (u : int64x2#) (w : int64x2#) =
  let b : int64x2 =
    if c
    then if d then box u else box_int64x2 w
    else if d
    then box_int64x2 (swap u)
    else box (swap w)
  in
  let b : int64x2 = if d then b else box (swap (unbox_int64x2 b)) in
  unbox_int64x2 b

let () =
  let u = vec 1L 2L and w = vec 3L 4L in
  let p = box_int64x2 (vec 5L 6L) in
  let q : int64x2 = opaque (box_heap (vec 7L 8L)) in
  check "join_box_or_box_vec true" (is (join_box_or_box_vec true u w) 1L 2L);
  check "join_box_or_box_vec false" (is (join_box_or_box_vec false u w) 3L 4L);
  check "join_box_or_box_vec_heap true"
    (is (join_box_or_box_vec_heap true u w) 1L 2L);
  check "join_box_or_box_vec_heap false"
    (is (join_box_or_box_vec_heap false u w) 3L 4L);
  check "join_box_or_box_vec_escaping true"
    (is (join_box_or_box_vec_escaping true u w) 1L 2L);
  check "join_box_or_box_vec_escaping false"
    (is (join_box_or_box_vec_escaping false u w) 3L 4L);
  check "join_box_or_box true" (is (join_box_or_box true u w) 1L 2L);
  check "join_box_or_box false" (is (join_box_or_box false u w) 4L 3L);
  check "join_box_or_param true" (is (join_box_or_param true u p) 1L 2L);
  check "join_box_or_param false" (is (join_box_or_param false u p) 5L 6L);
  check "join_box_or_param false, box"
    (is (join_box_or_param false u q) 7L 8L);
  check "join_generic_unbox true" (is (join_generic_unbox true u w) 1L 2L);
  check "join_generic_unbox false" (is (join_generic_unbox false u w) 3L 4L);
  check "join_box_vec_generic_unbox true"
    (is (join_box_vec_generic_unbox true u w) 1L 2L);
  check "join_box_vec_generic_unbox false"
    (is (join_box_vec_generic_unbox false u w) 3L 4L);
  check "join_builtin true" (Int64.equal (join_builtin true u w) 1L);
  check "join_builtin false" (Int64.equal (join_builtin false u w) 3L);
  check "join_both_unboxes true" (is (join_both_unboxes true u w) 1L 2L);
  check "join_both_unboxes false" (is (join_both_unboxes false u w) 3L 4L);
  check "join_match 0" (is (join_match 0 u w p) 1L 2L);
  check "join_match 1" (is (join_match 1 u w p) 3L 4L);
  check "join_match 2" (is (join_match 2 u w p) 5L 6L);
  check "join_match 2, box" (is (join_match 2 u w q) 7L 8L);
  check "join_match 3" (is (join_match 3 u w p) 2L 1L);
  check "join_match 4" (is (join_match 4 u w p) 4L 3L);
  check "join_nested true true" (is (join_nested true true u w) 1L 2L);
  check "join_nested true false" (is (join_nested true false u w) 4L 3L);
  check "join_nested false true" (is (join_nested false true u w) 2L 1L);
  check "join_nested false false" (is (join_nested false false u w) 3L 4L)

(* Loops and recursive local functions that carry a boxed vector. *)

let[@inline never] loop_rec n (u : int64x2#) =
  let rec go i (acc : int64x2) =
    if i = 0
    then unbox_int64x2 acc
    else go (i - 1) (box (swap (unbox_int64x2 acc)))
  in
  go n (box u)

let[@inline never] loop_rec_mixed n (u : int64x2#) =
  let rec go i (acc : int64x2) =
    if i = 0
    then unbox_int64x2 acc
    else if i land 1 = 0
    then go (i - 1) (box (swap (unbox_int64x2 acc)))
    else go (i - 1) (box_int64x2 (swap (unbox acc)))
  in
  go n (box_int64x2 u)

let[@inline never] loop_rec_generic_unbox n (u : int64x2#) : int64x2# =
  let rec go i (acc : int64x2) =
    if i = 0 then unbox acc else go (i - 1) (box_int64x2 (swap (unbox acc)))
  in
  go n (box_int64x2 u)

let[@inline never] loop_for n (u : int64x2#) =
  let r = ref (box u : int64x2) in
  for _ = 1 to n do
    r := box (swap (unbox_int64x2 !r))
  done;
  unbox_int64x2 !r

let[@inline never] loop_while n (u : int64x2#) (p : int64x2) =
  let r = ref p in
  let i = ref 0 in
  while !i < n do
    r := (if !i land 1 = 0 then box u else box_int64x2 (swap (unbox !r)));
    incr i
  done;
  unbox_int64x2 !r

let () =
  let u = vec 1L 2L in
  let p = box_int64x2 (vec 5L 6L) in
  check "loop_rec 0" (is (loop_rec 0 u) 1L 2L);
  check "loop_rec 3" (is (loop_rec 3 u) 2L 1L);
  check "loop_rec_mixed 0" (is (loop_rec_mixed 0 u) 1L 2L);
  check "loop_rec_mixed 5" (is (loop_rec_mixed 5 u) 2L 1L);
  check "loop_rec_generic_unbox 0" (is (loop_rec_generic_unbox 0 u) 1L 2L);
  check "loop_rec_generic_unbox 3" (is (loop_rec_generic_unbox 3 u) 2L 1L);
  check "loop_for 0" (is (loop_for 0 u) 1L 2L);
  check "loop_for 4" (is (loop_for 4 u) 1L 2L);
  check "loop_for 5" (is (loop_for 5 u) 2L 1L);
  check "loop_while 0" (is (loop_while 0 u p) 5L 6L);
  check "loop_while 1" (is (loop_while 1 u p) 1L 2L);
  check "loop_while 2" (is (loop_while 2 u p) 2L 1L)

(* Wrappers, inlined or not, one of them polymorphic in the vector type. *)

let[@inline] box_inline (u : int64x2#) : int64x2 = box u
let[@inline never] box_never (u : int64x2#) : int64x2 = box u
let[@inline] unbox_inline (b : int64x2) : int64x2# = unbox b
let[@inline never] unbox_never (b : int64x2) : int64x2# = unbox b
let[@inline] box_vec_inline (u : int64x2#) = box_int64x2 u
let[@inline never] box_vec_never (u : int64x2#) = box_int64x2 u
let[@inline] unbox_vec_inline (b : int64x2) = unbox_int64x2 b
let[@inline never] unbox_vec_never (b : int64x2) = unbox_int64x2 b

let[@inline] box_poly_inline : ('a : vec128). 'a -> 'a box = fun x -> box x
let[@inline never] box_poly_never : ('a : vec128). 'a -> 'a box =
 fun x -> box x
let[@inline] unbox_poly_inline : ('a : vec128). 'a box -> 'a =
 fun b -> unbox b
let[@inline never] unbox_poly_never : ('a : vec128). 'a box -> 'a =
 fun b -> unbox b

let[@inline never] wrappers c (u : int64x2#) (w : int64x2#) =
  let check_closures what (f : int64x2# -> int64x2) (g : int64x2 -> int64x2#)
      =
    check (what ^ ", u") (is (g (f u)) 1L 2L);
    check (what ^ ", w") (is (g (f w)) 3L 4L)
  in
  check "box_inline, unbox_vec_inline"
    (is (unbox_vec_inline (box_inline u)) 1L 2L);
  check "box_inline, unbox_vec_never"
    (is (unbox_vec_never (box_inline u)) 1L 2L);
  check "box_never, unbox_vec_inline"
    (is (unbox_vec_inline (box_never u)) 1L 2L);
  check "box_never, unbox_vec_never"
    (is (unbox_vec_never (box_never u)) 1L 2L);
  check "box_vec_inline, unbox_inline"
    (is (unbox_inline (box_vec_inline u)) 1L 2L);
  check "box_vec_inline, unbox_never"
    (is (unbox_never (box_vec_inline u)) 1L 2L);
  check "box_vec_never, unbox_inline"
    (is (unbox_inline (box_vec_never u)) 1L 2L);
  check "box_vec_never, unbox_never"
    (is (unbox_never (box_vec_never u)) 1L 2L);
  check "box_poly_inline, unbox_vec_inline"
    (is (unbox_vec_inline (box_poly_inline u)) 1L 2L);
  check "box_poly_inline, unbox_vec_never"
    (is (unbox_vec_never (box_poly_inline u)) 1L 2L);
  check "box_poly_never, unbox_vec_inline"
    (is (unbox_vec_inline (box_poly_never u)) 1L 2L);
  check "box_poly_never, unbox_vec_never"
    (is (unbox_vec_never (box_poly_never u)) 1L 2L);
  check "box_vec_inline, unbox_poly_inline"
    (is (unbox_poly_inline (box_vec_inline u)) 1L 2L);
  check "box_vec_never, unbox_poly_never"
    (is (unbox_poly_never (box_vec_never u)) 1L 2L);
  check "box_poly_never, unbox_poly_inline"
    (is (unbox_poly_inline (box_poly_never u)) 1L 2L);
  check_closures "box_never, unbox_vec_never" box_never unbox_vec_never;
  check_closures "box_vec_never, unbox_never" box_vec_never unbox_never;
  check_closures "box_poly_never, unbox_poly_never" box_poly_never
    unbox_poly_never;
  let b : int64x2 =
    if c
    then box_inline u
    else if opaque true
    then box_vec_inline w
    else box_poly_inline w
  in
  check "join of inlined wrappers"
    (if c then is (unbox_vec_inline b) 1L 2L else is (unbox_inline b) 3L 4L);
  let b : int64x2 =
    if c
    then box_never u
    else if opaque true
    then box_vec_never w
    else box_poly_never w
  in
  check "join of wrappers"
    (if c
     then is (unbox_vec_inline b) 1L 2L
     else is (unbox_poly_inline b) 3L 4L)

let () =
  wrappers true (vec 1L 2L) (vec 3L 4L);
  wrappers false (vec 1L 2L) (vec 3L 4L)

(* Physical equality: a box is equal to itself, whichever way the optimizer
   sees each side. *)

let[@inline never] id (b : int64x2) = b

let[@inline never] phys_equal_after_call (u : int64x2#) =
  let b : int64x2 = box_heap u in
  let b' = id b in
  b == b'

let[@inline never] phys_equal_join c (u : int64x2#) (p : int64x2) =
  let b : int64x2 = box_heap u in
  let b' = if c then b else p in
  b == b'

let[@inline never] phys_equal_after_unbox (u : int64x2#) =
  let b : int64x2 = box_heap u in
  let b' : int64x2 = opaque b in
  let _ = unbox_int64x2 b' in
  b == b' && b' == b

let () =
  let u = vec 1L 2L in
  check "phys_equal_after_call" (phys_equal_after_call u);
  check "phys_equal_join true" (phys_equal_join true u (box_int64x2 u));
  check "phys_equal_join false"
    (not (phys_equal_join false u (box_int64x2 u)));
  check "phys_equal_after_unbox" (phys_equal_after_unbox u)

(* Boxes made at toplevel. *)

let top_box : int64x2 = box_heap (vec 11L 12L)
let top_box_vec : int64x2 = box_int64x2 (vec 13L 14L)
let[@inline never] get_top_box () = unbox_int64x2 top_box
let[@inline never] get_top_box_vec () : int64x2# = unbox top_box_vec
let[@inline never] get_top c = if c then top_box else top_box_vec

let () =
  check "top_box" (is (get_top_box ()) 11L 12L);
  check "top_box_vec" (is (get_top_box_vec ()) 13L 14L);
  check "top_box, unbox" (is (unbox top_box) 11L 12L);
  check "top_box_vec, unbox_int64x2" (is (unbox_int64x2 top_box_vec) 13L 14L);
  check "get_top true" (is (unbox_int64x2 (get_top true)) 11L 12L);
  check "get_top false" (is (unbox (get_top false)) 13L 14L)

(* A record with a single immutable vector field. Its unboxed version has the
   layout of the vector, so it is boxed the same way, but the box is a record
   and not a boxed vector: its field is read like that of any record. *)

type iv = { x : int64x2# }

let[@inline never] iv_box_field (u : int64x2#) = (box #{ x = u }).x
let[@inline never] iv_box_field_let (r : iv#) =
  let b = box r in
  b.x
let[@inline never] iv_unbox_literal (u : int64x2#) = (unbox { x = u }).#x
let[@inline never] iv_unbox_param (b : iv) = (unbox b).#x
let[@inline never] iv_field_param (b : iv) = b.x
let[@inline never] iv_make (u : int64x2#) : iv = box #{ x = u }
let[@inline never] iv_make_literal (u : int64x2#) : iv = { x = u }
let[@inline] iv_make_inline (u : int64x2#) : iv = box #{ x = u }

let[@inline never] iv_join c (u : int64x2#) (w : int64x2#) =
  let b : iv = if c then box #{ x = u } else { x = w } in
  b.x

let[@inline never] iv_join_unbox c (u : int64x2#) (w : int64x2#) =
  let b : iv = if c then box #{ x = u } else { x = w } in
  (unbox b).#x

let[@inline never] iv_join_param c (u : int64x2#) (p : iv) =
  let b : iv = if c then box #{ x = u } else p in
  interleave_low_64 b.x (swap (unbox b).#x)

let[@inline never] iv_match n (u : int64x2#) (w : int64x2#) (p : iv) =
  let b : iv =
    match n with
    | 0 -> box #{ x = u }
    | 1 -> { x = w }
    | 2 -> p
    | _ -> iv_make_inline (swap u)
  in
  b.x

let[@inline never] iv_loop n (u : int64x2#) =
  let rec go i (acc : iv) =
    if i = 0
    then acc.x
    else if i land 1 = 0
    then go (i - 1) (box #{ x = swap acc.x })
    else go (i - 1) { x = swap (unbox acc).#x }
  in
  go n (box #{ x = u })

let[@inline never] iv_closure (u : int64x2#) =
  let b : iv = box #{ x = u } in
  fun () -> b.x

let[@inline never] iv_partial (b : iv) (n : int) =
  if n = 0 then b.x else swap b.x

let[@inline never] iv_phys_equal (u : int64x2#) =
  let b : iv = box #{ x = u } in
  let b' : iv = opaque b in
  let _ = b'.x in
  b == b'

let () =
  let u = vec 1L 2L and w = vec 3L 4L in
  let p = { x = vec 5L 6L } in
  let q : iv = opaque (box #{ x = vec 7L 8L }) in
  check "iv_box_field" (is (iv_box_field u) 1L 2L);
  check "iv_box_field_let" (is (iv_box_field_let #{ x = u }) 1L 2L);
  check "iv_unbox_literal" (is (iv_unbox_literal u) 1L 2L);
  check "iv_unbox_param, literal" (is (iv_unbox_param p) 5L 6L);
  check "iv_unbox_param, opaque box" (is (iv_unbox_param q) 7L 8L);
  check "iv_unbox_param, box" (is (iv_unbox_param (box #{ x = u })) 1L 2L);
  check "iv_field_param, literal" (is (iv_field_param p) 5L 6L);
  check "iv_field_param, opaque box" (is (iv_field_param q) 7L 8L);
  check "iv_field_param, box" (is (iv_field_param (box #{ x = u })) 1L 2L);
  check "iv_make" (is (iv_make u).x 1L 2L);
  check "iv_make, unbox" (is (unbox (iv_make u)).#x 1L 2L);
  check "iv_make_literal, unbox" (is (unbox (iv_make_literal u)).#x 1L 2L);
  check "iv_make_inline" (is (iv_make_inline u).x 1L 2L);
  check "iv, polymorphic wrappers"
    (is (unbox_poly_never (box_poly_never #{ x = u })).#x 1L 2L);
  check "iv, inlined polymorphic wrappers"
    (is (unbox_poly_inline (box_poly_inline #{ x = u })).#x 1L 2L);
  check "iv_join true" (is (iv_join true u w) 1L 2L);
  check "iv_join false" (is (iv_join false u w) 3L 4L);
  check "iv_join_unbox true" (is (iv_join_unbox true u w) 1L 2L);
  check "iv_join_unbox false" (is (iv_join_unbox false u w) 3L 4L);
  check "iv_join_param true" (is (iv_join_param true u p) 1L 2L);
  check "iv_join_param false" (is (iv_join_param false u p) 5L 6L);
  check "iv_join_param false, box" (is (iv_join_param false u q) 7L 8L);
  check "iv_match 0" (is (iv_match 0 u w p) 1L 2L);
  check "iv_match 1" (is (iv_match 1 u w p) 3L 4L);
  check "iv_match 2" (is (iv_match 2 u w p) 5L 6L);
  check "iv_match 2, box" (is (iv_match 2 u w q) 7L 8L);
  check "iv_match 3" (is (iv_match 3 u w p) 2L 1L);
  check "iv_loop 0" (is (iv_loop 0 u) 1L 2L);
  check "iv_loop 3" (is (iv_loop 3 u) 2L 1L);
  check "iv_closure" (is (iv_closure u ()) 1L 2L);
  check "iv_partial" (is ((opaque (iv_partial (box #{ x = u }))) 1) 2L 1L);
  check "iv_phys_equal" (iv_phys_equal u)

(* A record with a single mutable vector field: each box is a fresh block, and
   [unbox] sees the writes to it. *)

type mv = { mutable lane : int64x2# }

let[@inline never] mv_write_unbox (u : int64x2#) (w : int64x2#) =
  let b : mv = box #{ lane = u } in
  let before = (unbox b).#lane in
  b.lane <- w;
  let after = (unbox b).#lane in
  #(before, after, b.lane)

let[@inline never] mv_write_param (b : mv) (w : int64x2#) =
  let before = (unbox b).#lane in
  let before' = b.lane in
  b.lane <- w;
  let after = (unbox b).#lane in
  #(before, before', after, b.lane)

let[@inline never] mv_join c (u : int64x2#) (w : int64x2#) (z : int64x2#) =
  let b : mv = if c then box #{ lane = u } else { lane = w } in
  let before = (unbox b).#lane in
  b.lane <- z;
  #(before, (unbox b).#lane)

let[@inline never] mv_join_param c (u : int64x2#) (p : mv) (z : int64x2#) =
  let b : mv = if c then box #{ lane = u } else p in
  let before = b.lane in
  b.lane <- z;
  #(before, (unbox b).#lane)

let[@inline never] mv_distinct (r : mv#) (w : int64x2#) =
  let b1 = box r in
  let b2 = box r in
  b1.lane <- w;
  #(b1 != b2, b1.lane, b2.lane, (unbox b1).#lane, (unbox b2).#lane)

let[@inline never] mv_loop n (u : int64x2#) =
  let b : mv = box #{ lane = u } in
  for _ = 1 to n do
    b.lane <- swap (unbox b).#lane
  done;
  (unbox b).#lane

let[@inline never] mv_loop_fresh n (u : int64x2#) =
  let r = ref (box #{ lane = u } : mv) in
  for i = 1 to n do
    let b = !r in
    if i land 1 = 0
    then b.lane <- swap b.lane
    else r := box #{ lane = swap (unbox b).#lane }
  done;
  !r.lane

let[@inline never] mv_alias (u : int64x2#) (w : int64x2#) =
  let b : mv = box #{ lane = u } in
  let b' : mv = opaque b in
  b'.lane <- w;
  #(b == b', (unbox b).#lane, b.lane)

let[@inline never] mv_make (u : int64x2#) : mv = box #{ lane = u }
let[@inline] mv_make_inline (u : int64x2#) : mv = box #{ lane = u }
let[@inline never] mv_set (b : mv) (w : int64x2#) = b.lane <- w

let () =
  let u = vec 1L 2L and w = vec 3L 4L and z = vec 9L 10L in
  let #(before, after, field) = mv_write_unbox u w in
  check "mv_write_unbox before" (is before 1L 2L);
  check "mv_write_unbox after" (is after 3L 4L);
  check "mv_write_unbox field" (is field 3L 4L);
  let #(before, before', after, field) = mv_write_param { lane = u } w in
  check "mv_write_param before" (is before 1L 2L);
  check "mv_write_param before'" (is before' 1L 2L);
  check "mv_write_param after" (is after 3L 4L);
  check "mv_write_param field" (is field 3L 4L);
  let #(before, before', after, field) =
    mv_write_param (box #{ lane = u }) w
  in
  check "mv_write_param, box before" (is before 1L 2L);
  check "mv_write_param, box before'" (is before' 1L 2L);
  check "mv_write_param, box after" (is after 3L 4L);
  check "mv_write_param, box field" (is field 3L 4L);
  let #(before, after) = mv_join true u w z in
  check "mv_join true before" (is before 1L 2L);
  check "mv_join true after" (is after 9L 10L);
  let #(before, after) = mv_join false u w z in
  check "mv_join false before" (is before 3L 4L);
  check "mv_join false after" (is after 9L 10L);
  let p = { lane = w } in
  let #(before, after) = mv_join_param true u p z in
  check "mv_join_param true before" (is before 1L 2L);
  check "mv_join_param true after" (is after 9L 10L);
  check "mv_join_param true, p unchanged" (is p.lane 3L 4L);
  let #(before, after) = mv_join_param false u p z in
  check "mv_join_param false before" (is before 3L 4L);
  check "mv_join_param false after" (is after 9L 10L);
  check "mv_join_param false, p changed" (is p.lane 9L 10L);
  let #(distinct, field1, field2, unboxed1, unboxed2) =
    mv_distinct #{ lane = u } w
  in
  check "mv_distinct" distinct;
  check "mv_distinct field1" (is field1 3L 4L);
  check "mv_distinct field2" (is field2 1L 2L);
  check "mv_distinct unboxed1" (is unboxed1 3L 4L);
  check "mv_distinct unboxed2" (is unboxed2 1L 2L);
  check "mv_loop 0" (is (mv_loop 0 u) 1L 2L);
  check "mv_loop 3" (is (mv_loop 3 u) 2L 1L);
  check "mv_loop_fresh 0" (is (mv_loop_fresh 0 u) 1L 2L);
  check "mv_loop_fresh 3" (is (mv_loop_fresh 3 u) 2L 1L);
  let #(same, unboxed, field) = mv_alias u w in
  check "mv_alias same" same;
  check "mv_alias unboxed" (is unboxed 3L 4L);
  check "mv_alias field" (is field 3L 4L);
  let b = mv_make u in
  mv_set b w;
  check "mv_make, mv_set" (is (unbox b).#lane 3L 4L);
  let b = mv_make_inline u in
  mv_set b w;
  check "mv_make_inline, mv_set" (is (unbox b).#lane 3L 4L);
  let b = mv_make_inline u in
  b.lane <- z;
  check "mv_make_inline, write" (is (unbox b).#lane 9L 10L);
  let b : mv = box_poly_inline #{ lane = u } in
  b.lane <- z;
  check "mv, polymorphic wrappers" (is (unbox_poly_never b).#lane 9L 10L)

(* Records made at toplevel. *)

let top_iv : iv = box_heap #{ x = vec 21L 22L }
let top_iv_literal : iv = { x = vec 23L 24L }
let top_mv : mv = box_heap #{ lane = vec 25L 26L }
let top_mv_literal : mv = { lane = vec 27L 28L }

let[@inline never] get_top_iv c = if c then top_iv else top_iv_literal
let[@inline never] get_top_mv c = if c then top_mv else top_mv_literal

let () =
  check "top_iv" (is top_iv.x 21L 22L);
  check "top_iv, unbox" (is (unbox top_iv).#x 21L 22L);
  check "top_iv_literal, unbox" (is (unbox top_iv_literal).#x 23L 24L);
  check "get_top_iv true" (is (get_top_iv true).x 21L 22L);
  check "get_top_iv false" (is (unbox (get_top_iv false)).#x 23L 24L);
  top_mv.lane <- vec 31L 32L;
  top_mv_literal.lane <- vec 33L 34L;
  check "top_mv" (is (unbox top_mv).#lane 31L 32L);
  check "top_mv_literal" (is (unbox top_mv_literal).#lane 33L 34L);
  mv_set (get_top_mv true) (vec 35L 36L);
  mv_set (get_top_mv false) (vec 37L 38L);
  check "get_top_mv true" (is (unbox (get_top_mv true)).#lane 35L 36L);
  check "get_top_mv false" (is (get_top_mv false).lane 37L 38L)

(* 256-bit vectors. *)

let[@inline] vec4 a b c d = join_vec256 (vec a b) (vec c d)

let[@inline] swap4 v =
  let #(lo, hi) = split_vec256 v in
  join_vec256 hi lo

let[@inline never] is4 v a b c d =
  let #(lo, hi) = split_vec256 v in
  is lo a b && is hi c d

type iv4 = { x4 : int64x4# }
type mv4 = { mutable lane4 : int64x4# }

let[@inline never] join4_box_or_box_vec c (u : int64x4#) (w : int64x4#) =
  let b : int64x4 = if c then box u else box_int64x4 w in
  unbox_int64x4 b

let[@inline never] join4_generic_unbox c (u : int64x4#) w : int64x4# =
  let b : int64x4 = if c then box u else box_int64x4 w in
  unbox b

let[@inline never] join4_match n (u : int64x4#) (w : int64x4#) (p : int64x4) =
  let b : int64x4 =
    match n with
    | 0 -> box u
    | 1 -> box_int64x4 w
    | 2 -> p
    | _ -> box_heap (swap4 w)
  in
  unbox_int64x4 b

let[@inline never] loop4 n (u : int64x4#) =
  let rec go i (acc : int64x4) =
    if i = 0
    then unbox_int64x4 acc
    else if i land 1 = 0
    then go (i - 1) (box (swap4 (unbox_int64x4 acc)))
    else go (i - 1) (box_int64x4 (swap4 (unbox acc)))
  in
  go n (box u)

let[@inline never] id4 (b : int64x4) = b

let[@inline never] phys_equal4 (u : int64x4#) =
  let b : int64x4 = box_heap u in
  let b' = id4 b in
  let _ = unbox_int64x4 b' in
  b == b' && b' == b

let[@inline never] iv4_join c (u : int64x4#) (w : int64x4#) =
  let b : iv4 = if c then box #{ x4 = u } else { x4 = w } in
  #(b.x4, (unbox b).#x4)

let[@inline never] mv4_join c (u : int64x4#) (w : int64x4#) (z : int64x4#) =
  let b : mv4 = if c then box #{ lane4 = u } else { lane4 = w } in
  let before = (unbox b).#lane4 in
  b.lane4 <- z;
  #(before, (unbox b).#lane4)

let[@inline never] mv4_distinct (r : mv4#) (w : int64x4#) =
  let b1 = box r in
  let b2 = box r in
  b1.lane4 <- w;
  #(b1 != b2, (unbox b1).#lane4, (unbox b2).#lane4)

let top_box4 : int64x4 = box_heap (vec4 11L 12L 13L 14L)
let top_box_vec4 : int64x4 = box_int64x4 (vec4 15L 16L 17L 18L)

let () =
  let u = vec4 1L 2L 3L 4L and w = vec4 5L 6L 7L 8L in
  let z = vec4 21L 22L 23L 24L in
  let p = box_int64x4 (vec4 9L 10L 11L 12L) in
  check "join4_box_or_box_vec true"
    (is4 (join4_box_or_box_vec true u w) 1L 2L 3L 4L);
  check "join4_box_or_box_vec false"
    (is4 (join4_box_or_box_vec false u w) 5L 6L 7L 8L);
  check "join4_generic_unbox true"
    (is4 (join4_generic_unbox true u w) 1L 2L 3L 4L);
  check "join4_generic_unbox false"
    (is4 (join4_generic_unbox false u w) 5L 6L 7L 8L);
  check "join4_match 0" (is4 (join4_match 0 u w p) 1L 2L 3L 4L);
  check "join4_match 1" (is4 (join4_match 1 u w p) 5L 6L 7L 8L);
  check "join4_match 2" (is4 (join4_match 2 u w p) 9L 10L 11L 12L);
  check "join4_match 3" (is4 (join4_match 3 u w p) 7L 8L 5L 6L);
  check "loop4 0" (is4 (loop4 0 u) 1L 2L 3L 4L);
  check "loop4 3" (is4 (loop4 3 u) 3L 4L 1L 2L);
  check "phys_equal4" (phys_equal4 u);
  let #(field, unboxed) = iv4_join true u w in
  check "iv4_join true field" (is4 field 1L 2L 3L 4L);
  check "iv4_join true unboxed" (is4 unboxed 1L 2L 3L 4L);
  let #(field, unboxed) = iv4_join false u w in
  check "iv4_join false field" (is4 field 5L 6L 7L 8L);
  check "iv4_join false unboxed" (is4 unboxed 5L 6L 7L 8L);
  let #(before, after) = mv4_join true u w z in
  check "mv4_join true before" (is4 before 1L 2L 3L 4L);
  check "mv4_join true after" (is4 after 21L 22L 23L 24L);
  let #(before, after) = mv4_join false u w z in
  check "mv4_join false before" (is4 before 5L 6L 7L 8L);
  check "mv4_join false after" (is4 after 21L 22L 23L 24L);
  let #(distinct, unboxed1, unboxed2) = mv4_distinct #{ lane4 = u } w in
  check "mv4_distinct" distinct;
  check "mv4_distinct unboxed1" (is4 unboxed1 5L 6L 7L 8L);
  check "mv4_distinct unboxed2" (is4 unboxed2 1L 2L 3L 4L);
  check "top_box4" (is4 (unbox_int64x4 top_box4) 11L 12L 13L 14L);
  check "top_box_vec4" (is4 (unbox top_box_vec4) 15L 16L 17L 18L)
