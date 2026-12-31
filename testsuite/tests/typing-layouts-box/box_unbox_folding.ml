(* TEST
 flags += " -O3 -extension layouts_alpha";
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

(* CR box: allocates a fresh [float] instead of returning [x]. See internal
   ticket 8555. *)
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

(* CR box: redundant sign extension. See internal ticket 8555. *)
let unbox_box_int8 (x : int8#) = unbox (box x)
[%%expect_asm X86_64{|
unbox_box_int8:
  salq  $56, %rax
  sarq  $56, %rax
  ret
|}]

(* CR box: redundant sign extension and retagging. See internal ticket 8555. *)
let box_unbox_int8 (x : int8) = box (unbox x)
[%%expect_asm X86_64{|
box_unbox_int8:
  salq  $55, %rax
  sarq  $55, %rax
  orq   $1, %rax
  ret
|}]

(* CR box: redundant sign extension. See internal ticket 8555. *)
let unbox_box_int16 (x : int16#) = unbox (box x)
[%%expect_asm X86_64{|
unbox_box_int16:
  salq  $48, %rax
  sarq  $48, %rax
  ret
|}]

(* CR box: redundant sign extension and retagging. See internal ticket 8555. *)
let box_unbox_int16 (x : int16) = box (unbox x)
[%%expect_asm X86_64{|
box_unbox_int16:
  salq  $47, %rax
  sarq  $47, %rax
  orq   $1, %rax
  ret
|}]

(* CR box: redundant sign extension. See internal ticket 8555. *)
let unbox_box_int32 (x : int32_u) = unbox (box x)
[%%expect_asm X86_64{|
unbox_box_int32:
  movslq %eax, %rax
  ret
|}]

(* CR box: redundant sign extension and retagging. See internal ticket 8555. *)
let box_unbox_int32 (x : int32_u box) = box (unbox x)
[%%expect_asm X86_64{|
box_unbox_int32:
  salq  $31, %rax
  sarq  $31, %rax
  orq   $1, %rax
  ret
|}]

(* CR box: redundant sign extension, which keeps the reinterpret casts to and
   from the bits from cancelling. See internal ticket 8555. *)
let unbox_box_float32 (x : float32_u) = unbox (box x)
[%%expect_asm X86_64{|
unbox_box_float32:
  vmovd %xmm0, %eax
  movslq %eax, %rax
  vmovd %eax, %xmm0
  ret
|}]

(* CR box: redundant sign extension and retagging. See internal ticket 8555. *)
let box_unbox_float32 (x : float32_u box) = box (unbox x)
[%%expect_asm X86_64{|
box_unbox_float32:
  salq  $31, %rax
  sarq  $31, %rax
  orq   $1, %rax
  ret
|}]

(* Boxed as blocks. [box (unbox x)] can fold away only when the type of [x]
   shows that the block is immutable. *)

let unbox_box_int64 (x : int64_u) = unbox (box x)
[%%expect_asm X86_64{|
unbox_box_int64:
  ret
|}]

(* CR box: [box] and [unbox] are immutable here, but this still allocates, as
   [Typeopt.value_kind] still gives [Pgenval] for [Tbox]. See internal ticket
   8555. *)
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

(* [int64_u box] can't hide a mutable record, so it is immutable, and a
   constant box is static *)

let box_constant_int64 () = box #42L
[%%expect_asm X86_64{|
box_constant_int64:
  movq  <hidden PC-relative offset>(%rip), %rax
  ret
|}]

let unbox_box_nativeint (x : nativeint_u) = unbox (box x)
[%%expect_asm X86_64{|
unbox_box_nativeint:
  ret
|}]

(* CR box: allocates, as for [box_unbox_int64] *)
let box_unbox_nativeint (x : nativeint_u box) = box (unbox x)
[%%expect_asm X86_64{|
box_unbox_nativeint:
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

let unbox_box_value (x : string) = unbox (box x)
[%%expect_asm X86_64{|
unbox_box_value:
  ret
|}]

(* CR box: allocates, as for [box_unbox_int64] *)
let box_unbox_value (x : string box) = box (unbox x)
[%%expect_asm X86_64{|
box_unbox_value:
  subq  $8, %rsp
  movq  %rax, %rbx
  subq  $16, %r15
  cmpq  (%r14), %r15
  jb    <hidden GC jump pad>
.L0:
  leaq  8(%r15), %rax
  movq  $1024, -8(%rax)
  movq  (%rbx), %rbx
  movq  %rbx, (%rax)
  addq  $8, %rsp
  ret
|}]

let unbox_box_values (x : #(int * string)) = unbox (box x)
[%%expect_asm X86_64{|
unbox_box_values:
  ret
|}]

(* [#(int * string) box] is [int * string] *)
let box_unbox_values (x : #(int * string) box) = box (unbox x)
[%%expect_asm X86_64{|
box_unbox_values:
  ret
|}]

let unbox_box_mixed (x : #(int64_u * string * float#)) = unbox (box x)
[%%expect_asm X86_64{|
unbox_box_mixed:
  ret
|}]

let box_unbox_mixed (x : #(int64_u * string * float#) box) = box (unbox x)
[%%expect_asm X86_64{|
box_unbox_mixed:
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

let box_unbox_addressable_int8 (x : ai8# box) = box (unbox x)
[%%expect_asm X86_64{|
box_unbox_addressable_int8:
  ret
|}]

let box_unbox_addressable_int32 (x : ai32# box) = box (unbox x)
[%%expect_asm X86_64{|
box_unbox_addressable_int32:
  ret
|}]

let box_unbox_addressable_float32 (x : af32# box) = box (unbox x)
[%%expect_asm X86_64{|
box_unbox_addressable_float32:
  ret
|}]

let box_unbox_addressable_float (x : af64# box) = box (unbox x)
[%%expect_asm X86_64{|
box_unbox_addressable_float:
  ret
|}]

(* Reads of an immutable field of a record with mutable fields agree, so
   [i == i'] folds to [true] *)

type mixed = { mutable m : int64_u; i : string }

external unbox_mixed : mixed -> mixed# = "%unbox"

let unbox_immutable_field_twice (x : mixed) =
  let #{ m = _; i } = unbox_mixed x in
  let #{ m = _; i = i' } = unbox_mixed x in
  i == i'
[%%expect_asm X86_64{|
unbox_immutable_field_twice:
  movl  $3, %eax
  ret
|}]

(* An [inherit] field is not addressable, so it is boxed like the bare number *)

type ii8 = #{ inherit ii8 : int8# }

(* CR box: redundant sign extension. See internal ticket 8555. *)
let unbox_box_inherit_int8 (x : ii8) = unbox (box x)
[%%expect_asm X86_64{|
unbox_box_inherit_int8:
  salq  $56, %rax
  sarq  $56, %rax
  ret
|}]

(* CR box: redundant sign extension and retagging. See internal ticket 8555. *)
let box_unbox_inherit_int8 (x : ii8 box) = box (unbox x)
[%%expect_asm X86_64{|
box_unbox_inherit_int8:
  salq  $55, %rax
  sarq  $55, %rax
  orq   $1, %rax
  ret
|}]
