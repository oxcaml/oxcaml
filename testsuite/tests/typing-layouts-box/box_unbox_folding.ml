(* TEST
 flags += " -O3 -extension layouts_alpha -extension simd_beta";
 only-default-codegen;
 expect.opt;
*)

(* Whether [unbox (box x)], and [box (unbox x)] where the box is immutable,
   fold away. Ideally, each function compiles to just [ret]. *)

external box : ('a : any). ('a[@local_opt]) -> ('a box[@local_opt])
  = "%box" [@@layout_poly]
external unbox : ('a : any). ('a box[@local_opt]) -> ('a[@local_opt])
  = "%unbox" [@@layout_poly]

let unbox_box_int (x : int#) = unbox (box x)
[%%expect_asm X86_64{|
unbox_box_int:
  ret
|}]

let box_unbox_int (x : int) = box (unbox x)
[%%expect_asm X86_64{|
box_unbox_int:
  ret
|}]

let unbox_box_unit (x : unit#) = unbox (box x)
[%%expect_asm X86_64{|
unbox_box_unit:
  ret
|}]

(* Folds to the constant [()] *)
let box_unbox_unit (x : unit) = box (unbox x)
[%%expect_asm X86_64{|
box_unbox_unit:
  movl  $1, %eax
  ret
|}]

let unbox_box_float (x : float#) = unbox (box x)
[%%expect_asm X86_64{|
unbox_box_float:
  ret
|}]

(* CR box: allocates a fresh [float] instead of returning [x] *)
let box_unbox_float (x : float) = box (unbox x)
[%%expect_asm X86_64{|
box_unbox_float:
  subq  $8, %rsp
  movq  %rax, %rbx
  subq  $16, %r15
  cmpq  (%r14), %r15
  jb    <hidden GC jump pad>
.L0:
  leaq  8(%r15), %rax
  movq  $1277, -8(%rax)
  vmovsd (%rbx), %xmm0
  vmovsd %xmm0, (%rax)
  addq  $8, %rsp
  ret
|}]

let unbox_box_vec128 (x : int64x2#) = unbox (box x)
[%%expect_asm X86_64{|
unbox_box_vec128:
  ret
|}]

(* CR box: allocates a fresh vector instead of returning [x] *)
let box_unbox_vec128 (x : int64x2) = box (unbox x)
[%%expect_asm X86_64{|
box_unbox_vec128:
  subq  $8, %rsp
  movq  %rax, %rbx
  subq  $24, %r15
  cmpq  (%r14), %r15
  jb    <hidden GC jump pad>
.L0:
  leaq  8(%r15), %rax
  movabsq $72057594037929984, %rdi
  movq  %rdi, -8(%rax)
  vmovupd (%rbx), %xmm0
  vmovupd %xmm0, (%rax)
  addq  $8, %rsp
  ret
|}]

(* CR box: redundant sign extension *)
let unbox_box_int8 (x : int8#) = unbox (box x)
[%%expect_asm X86_64{|
unbox_box_int8:
  salq  $56, %rax
  sarq  $56, %rax
  ret
|}]

(* CR box: redundant sign extension and retagging *)
let box_unbox_int8 (x : int8) = box (unbox x)
[%%expect_asm X86_64{|
box_unbox_int8:
  salq  $55, %rax
  sarq  $55, %rax
  orq   $1, %rax
  ret
|}]

(* CR box: redundant sign extension *)
let unbox_box_int16 (x : int16#) = unbox (box x)
[%%expect_asm X86_64{|
unbox_box_int16:
  salq  $48, %rax
  sarq  $48, %rax
  ret
|}]

(* CR box: redundant sign extension and retagging *)
let box_unbox_int16 (x : int16) = box (unbox x)
[%%expect_asm X86_64{|
box_unbox_int16:
  salq  $47, %rax
  sarq  $47, %rax
  orq   $1, %rax
  ret
|}]

(* CR box: redundant sign extension *)
let unbox_box_int32 (x : int32_u) = unbox (box x)
[%%expect_asm X86_64{|
unbox_box_int32:
  movslq %eax, %rax
  ret
|}]

(* CR box: redundant sign extension and retagging *)
let box_unbox_int32 (x : int32_u box) = box (unbox x)
[%%expect_asm X86_64{|
box_unbox_int32:
  salq  $31, %rax
  sarq  $31, %rax
  orq   $1, %rax
  ret
|}]

(* CR box: redundant sign extension, which keeps the reinterpret casts to and
   from the bits from cancelling *)
let unbox_box_float32 (x : float32_u) = unbox (box x)
[%%expect_asm X86_64{|
unbox_box_float32:
  vmovd %xmm0, %eax
  movslq %eax, %rax
  vmovd %eax, %xmm0
  ret
|}]

(* CR box: redundant sign extension and retagging *)
let box_unbox_float32 (x : float32_u box) = box (unbox x)
[%%expect_asm X86_64{|
box_unbox_float32:
  salq  $31, %rax
  sarq  $31, %rax
  orq   $1, %rax
  ret
|}]

(* Boxed as blocks, which are treated as mutable, so [box (unbox x)] must
   allocate a fresh block *)

let unbox_box_int64 (x : int64_u) = unbox (box x)
[%%expect_asm X86_64{|
unbox_box_int64:
  ret
|}]

(* CR box: If we lower to flambda based on the type (and not just the layout),
   we could learn that [int64_u] is immutable and thus this can be simplified.
   Mutable kinds might also improve this situation. *)
let box_unbox_int64 (x : int64_u box) = box (unbox x)
[%%expect_asm X86_64{|
box_unbox_int64:
  subq  $8, %rsp
  movq  %rax, %rbx
  subq  $16, %r15
  cmpq  (%r14), %r15
  jb    <hidden GC jump pad>
.L0:
  leaq  8(%r15), %rax
  movabsq $72057594037928960, %rdi
  movq  %rdi, -8(%rax)
  movq  (%rbx), %rbx
  movq  %rbx, (%rax)
  addq  $8, %rsp
  ret
|}]

let unbox_box_nativeint (x : nativeint_u) = unbox (box x)
[%%expect_asm X86_64{|
unbox_box_nativeint:
  ret
|}]

let unbox_box_value (x : string) = unbox (box x)
[%%expect_asm X86_64{|
unbox_box_value:
  ret
|}]

let unbox_box_values (x : #(int * string)) = unbox (box x)
[%%expect_asm X86_64{|
unbox_box_values:
  ret
|}]

let unbox_box_mixed (x : #(int64_u * string * float#)) = unbox (box x)
[%%expect_asm X86_64{|
unbox_box_mixed:
  ret
|}]

(* Addressable fields, boxed as blocks even where the bare numbers are not.
   These all fold, including the ones whose bare numbers do not. *)

type ai8 = { ai8 : int8# }
type ai32 = { ai32 : int32_u }
type af32 = { af32 : float32_u }
type af64 = { af64 : float# }

let unbox_box_addressable_int8 (x : ai8#) = unbox (box x)
[%%expect_asm X86_64{|
unbox_box_addressable_int8:
  ret
|}]

let unbox_box_addressable_int32 (x : ai32#) = unbox (box x)
[%%expect_asm X86_64{|
unbox_box_addressable_int32:
  ret
|}]

let unbox_box_addressable_float32 (x : af32#) = unbox (box x)
[%%expect_asm X86_64{|
unbox_box_addressable_float32:
  ret
|}]

let unbox_box_addressable_float (x : af64#) = unbox (box x)
[%%expect_asm X86_64{|
unbox_box_addressable_float:
  ret
|}]

(* An [inherit] field is not addressable, so it is boxed like the bare number *)

type ii8 = #{ inherit ii8 : int8# }

(* CR box: redundant sign extension *)
let unbox_box_inherit_int8 (x : ii8) = unbox (box x)
[%%expect_asm X86_64{|
unbox_box_inherit_int8:
  salq  $56, %rax
  sarq  $56, %rax
  ret
|}]

(* [box] and [unbox] agree with the dedicated primitives, so mixing them folds
   in the same way, and a box made by one has the header of a box made by the
   other. *)

external box_float : float# -> float = "%box_float"
external unbox_float : float -> float# = "%unbox_float"
external tag_int : int# -> int = "%tag_int"
external untag_int : int -> int# = "%untag_int"
external tag_int8 : int8# -> int8 = "%tag_int8"
external untag_int8 : int8 -> int8# = "%untag_int8"
external tag_int16 : int16# -> int16 = "%tag_int16"
external untag_int16 : int16 -> int16# = "%untag_int16"
external box_vec128 : int64x2# -> int64x2 = "%box_vec128"
external unbox_vec128 : int64x2 -> int64x2# = "%unbox_vec128"
external box_vec256 : int64x4# -> int64x4 = "%box_vec256"
external unbox_vec256 : int64x4 -> int64x4# = "%unbox_vec256"

let unbox_float_of_box (x : float#) = unbox_float (box x)
[%%expect_asm X86_64{|
unbox_float_of_box:
  ret
|}]

let unbox_of_box_float (x : float#) : float# = unbox (box_float x)
[%%expect_asm X86_64{|
unbox_of_box_float:
  ret
|}]

(* CR box: allocates a fresh [float] instead of returning [x], as
   [box_unbox_float] *)
let box_of_unbox_float (x : float) : float = box (unbox_float x)
[%%expect_asm X86_64{|
box_of_unbox_float:
  subq  $8, %rsp
  movq  %rax, %rbx
  subq  $16, %r15
  cmpq  (%r14), %r15
  jb    <hidden GC jump pad>
.L0:
  leaq  8(%r15), %rax
  movq  $1277, -8(%rax)
  vmovsd (%rbx), %xmm0
  vmovsd %xmm0, (%rax)
  addq  $8, %rsp
  ret
|}]

(* CR box: allocates a fresh [float] instead of returning [x], as
   [box_unbox_float] *)
let box_float_of_unbox (x : float) = box_float (unbox x : float#)
[%%expect_asm X86_64{|
box_float_of_unbox:
  subq  $8, %rsp
  movq  %rax, %rbx
  subq  $16, %r15
  cmpq  (%r14), %r15
  jb    <hidden GC jump pad>
.L0:
  leaq  8(%r15), %rax
  movq  $1277, -8(%rax)
  vmovsd (%rbx), %xmm0
  vmovsd %xmm0, (%rax)
  addq  $8, %rsp
  ret
|}]

let untag_int_of_box (x : int#) = untag_int (box x)
[%%expect_asm X86_64{|
untag_int_of_box:
  ret
|}]

let unbox_of_tag_int (x : int#) : int# = unbox (tag_int x)
[%%expect_asm X86_64{|
unbox_of_tag_int:
  ret
|}]

(* CR box: redundant sign extension *)
let untag_int8_of_box (x : int8#) = untag_int8 (box x)
[%%expect_asm X86_64{|
untag_int8_of_box:
  salq  $56, %rax
  sarq  $56, %rax
  ret
|}]

(* CR box: redundant sign extension *)
let unbox_of_tag_int8 (x : int8#) : int8# = unbox (tag_int8 x)
[%%expect_asm X86_64{|
unbox_of_tag_int8:
  salq  $56, %rax
  sarq  $56, %rax
  ret
|}]

(* CR box: redundant sign extension *)
let untag_int16_of_box (x : int16#) = untag_int16 (box x)
[%%expect_asm X86_64{|
untag_int16_of_box:
  salq  $48, %rax
  sarq  $48, %rax
  ret
|}]

(* CR box: redundant sign extension *)
let unbox_of_tag_int16 (x : int16#) : int16# = unbox (tag_int16 x)
[%%expect_asm X86_64{|
unbox_of_tag_int16:
  salq  $48, %rax
  sarq  $48, %rax
  ret
|}]

(* CR box: does not fold, as [%unbox_vec128] does not see the contents of the
   mutable block that [box] makes. *)
let unbox_vec128_of_box (x : int64x2#) = unbox_vec128 (box x)
[%%expect_asm X86_64{|
unbox_vec128_of_box:
  subq  $8, %rsp
  subq  $24, %r15
  cmpq  (%r14), %r15
  jb    <hidden GC jump pad>
.L0:
  leaq  8(%r15), %rax
  movabsq $72057594037929984, %rbx
  movq  %rbx, -8(%rax)
  vmovupd %xmm0, (%rax)
  vmovupd (%rax), %xmm0
  addq  $8, %rsp
  ret
|}]

(* CR box: does not fold, as [unbox] is a mutable load. *)
let unbox_of_box_vec128 (x : int64x2#) : int64x2# = unbox (box_vec128 x)
[%%expect_asm X86_64{|
unbox_of_box_vec128:
  subq  $8, %rsp
  subq  $24, %r15
  cmpq  (%r14), %r15
  jb    <hidden GC jump pad>
.L0:
  leaq  8(%r15), %rax
  movabsq $72057594037929984, %rbx
  movq  %rbx, -8(%rax)
  vmovupd %xmm0, (%rax)
  vmovupd (%rax), %xmm0
  addq  $8, %rsp
  ret
|}]

(* The box has the header of a boxed vector *)
let box_of_unbox_vec128 (x : int64x2) : int64x2 = box (unbox_vec128 x)
[%%expect_asm X86_64{|
box_of_unbox_vec128:
  subq  $8, %rsp
  movq  %rax, %rbx
  subq  $24, %r15
  cmpq  (%r14), %r15
  jb    <hidden GC jump pad>
.L0:
  leaq  8(%r15), %rax
  movabsq $72057594037929984, %rdi
  movq  %rdi, -8(%rax)
  vmovupd (%rbx), %xmm0
  vmovupd %xmm0, (%rax)
  addq  $8, %rsp
  ret
|}]

let box_vec128_of_unbox (x : int64x2) = box_vec128 (unbox x : int64x2#)
[%%expect_asm X86_64{|
box_vec128_of_unbox:
  subq  $8, %rsp
  movq  %rax, %rbx
  subq  $24, %r15
  cmpq  (%r14), %r15
  jb    <hidden GC jump pad>
.L0:
  leaq  8(%r15), %rax
  movabsq $72057594037929984, %rdi
  movq  %rdi, -8(%rax)
  vmovupd (%rbx), %xmm0
  vmovupd %xmm0, (%rax)
  addq  $8, %rsp
  ret
|}]

(* CR box: does not fold, as for [unbox_vec128_of_box] *)
let unbox_vec256_of_box (x : int64x4#) = unbox_vec256 (box x)
[%%expect_asm X86_64{|
unbox_vec256_of_box:
  subq  $8, %rsp
  subq  $40, %r15
  cmpq  (%r14), %r15
  jb    <hidden GC jump pad>
.L0:
  leaq  8(%r15), %rax
  movabsq $72057594037932032, %rbx
  movq  %rbx, -8(%rax)
  vmovupd %ymm0, (%rax)
  vmovupd (%rax), %ymm0
  addq  $8, %rsp
  ret
|}]

(* CR box: does not fold, as for [unbox_of_box_vec128] *)
let unbox_of_box_vec256 (x : int64x4#) : int64x4# = unbox (box_vec256 x)
[%%expect_asm X86_64{|
unbox_of_box_vec256:
  subq  $8, %rsp
  subq  $40, %r15
  cmpq  (%r14), %r15
  jb    <hidden GC jump pad>
.L0:
  leaq  8(%r15), %rax
  movabsq $72057594037932032, %rbx
  movq  %rbx, -8(%rax)
  vmovupd %ymm0, (%rax)
  vmovupd (%rax), %ymm0
  addq  $8, %rsp
  ret
|}]
