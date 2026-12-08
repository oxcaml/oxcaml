(* TEST
 readonly_files = "intrinsics.ml stubs.c";
 setup-ocamlopt.opt-build-env;
 all_modules = "intrinsics.ml stubs.c";
 compile_only = "true";
 ocamlopt.opt;

 only-default-codegen;
 flags = " -O3 -I ocamlopt.opt";
 flags += " -experimental-optimizations";
 flags += " -g -gdwarf-inlined-frames";
 expect.opt;
*)

open Intrinsics


(* CR ttebbi: This use of select is the identity on the value representation *)
let select_identity x = Builtins.select x 1 0
[%%expect_asm X86_64{|
select_identity:
  movl  $1, %ebx
  movl  $3, %edi
  movq  %rax, %rsi
  movq  %rbx, %rax
  cmpq  $1, %rsi
  cmovne %rdi, %rax
  ret
|}]


(* CR ttebbi: This could use fewer instructions by flipping
   the condition and cmov registers. *)
let select_cmp (x : int) = Builtins.select (x > 10) x 55
[%%expect_asm X86_64{|
select_cmp:
  movl  $111, %ebx
  movq  %rax, %rdi
  cmpq  $21, %rdi
  cmovg %rax, %rbx
  movq  %rbx, %rax
  ret
|}]

(* CR ttebbi: We shouldn't materialize the bit. *)
let select_cmp_twice (x : int) (y: int) =
  (Builtins.select (x < y) x y) + (Builtins.select (x < y) 10 20)
[%%expect_asm X86_64{|
select_cmp_twice:
  movq  %rax, %rsi
  movq  %rbx, %rax
  movq  %rsi, %rdi
  cmpq  %rax, %rdi
  setl  %al
  movzbq %al, %rax
  leaq  1(%rax,%rax), %rax
  movq  %rax, %rdi
  movl  $41, %eax
  movl  $21, %edx
  cmpq  $1, %rdi
  cmovne %rdx, %rax
  cmovne %rsi, %rbx
  leaq  -1(%rbx,%rax), %rax
  ret
|}]


let select_constant (x : int) = Builtins.select true x 55
[%%expect_asm X86_64{|
select_constant:
  ret
|}]


(* CR ttebbi: Unnecessary moves. *)
let select_int32 b (x : int32_u) (y : int32_u) =
  Builtins.select_int32 b x y
[%%expect_asm X86_64{|
select_int32:
  movq  %rax, %rsi
  movq  %rdi, %rax
  cmpq  $1, %rsi
  cmovne %rbx, %rax
  ret
|}]


(* CR ttebbi: Unnecessary moves. *)
let select_int64 b (x : int64_u) (y : int64_u) =
  Builtins.select_int64 b x y
[%%expect_asm X86_64{|
select_int64:
  movq  %rax, %rsi
  movq  %rdi, %rax
  cmpq  $1, %rsi
  cmovne %rbx, %rax
  ret
|}]


(* CR ttebbi: Unnecessary moves. *)
let select_nativeint b (x : nativeint_u) (y : nativeint_u) =
  Builtins.select_nativeint b x y
[%%expect_asm X86_64{|
select_nativeint:
  movq  %rax, %rsi
  movq  %rdi, %rax
  cmpq  $1, %rsi
  cmovne %rbx, %rax
  ret
|}]

(* CR ttebbi: We should not materialize a boolean. *)
let repeated_select_shared x y z w  a b =
  let c = (Int64_u.to_int64 x) < (Int64_u.to_int64 y) in
  let q = Builtins.select_int64 c z w in
  let r = Builtins.select_int64 c a b in
  #(q,r)
[%%expect_asm X86_64{|
repeated_select_shared:
  cmpq  %rbx, %rax
  setl  %al
  movzbq %al, %rax
  leaq  1(%rax,%rax), %rax
  movq  %rax, %r8
  movq  %rsi, %rax
  cmpq  $1, %r8
  cmovne %rdi, %rax
  movq  %rcx, %rbx
  cmovne %rdx, %rbx
  ret
|}]

(* CR ttebbi: We should not materialize the boolean. *)
let repeated_select_repeated x y z w  a b =
  let q =
    Builtins.select_int64 ((Int64_u.to_int64 x) < (Int64_u.to_int64 y)) z w
  in
  let r =
    Builtins.select_int64 ((Int64_u.to_int64 x) < (Int64_u.to_int64 y)) a b
  in
  #(q,r)
[%%expect_asm X86_64{|
repeated_select_repeated:
  cmpq  %rbx, %rax
  setl  %al
  movzbq %al, %rax
  leaq  1(%rax,%rax), %rax
  movq  %rax, %r8
  movq  %rsi, %rax
  cmpq  $1, %r8
  cmovne %rdi, %rax
  movq  %rcx, %rbx
  cmovne %rdx, %rbx
  ret
|}]


(* CR ttebbi: select blocks automatic unboxing. *)
let unboxing_through_select b x y =
  Builtins.select b (Int64_u.to_int64 x) (Int64_u.to_int64 y) |> Int64_u.of_int64
[%%expect_asm X86_64{|
unboxing_through_select:
  subq  $8, %rsp
  movq  64(%r14), %rcx
  movq  64(%r14), %rsi
  subq  $48, %rsi
  movq  %rsi, 64(%r14)
  cmpq  80(%r14), %rsi
  jl    <hidden GC jump pad>
.L0:
  addq  72(%r14), %rsi
  addq  $8, %rsi
  addq  $24, %rsi
  movq  $3071, -8(%rsi)
  movq  caml_int64_ops@GOTPCREL(%rip), %rdx
  movq  %rdx, (%rsi)
  movq  %rdi, 8(%rsi)
  leaq  -24(%rsi), %rdi
  movq  $3071, -8(%rdi)
  movq  %rdx, (%rdi)
  movq  %rbx, 8(%rdi)
  cmpq  $1, %rax
  cmovne %rdi, %rsi
  movq  8(%rsi), %rax
  movq  %rcx, 64(%r14)
  addq  $8, %rsp
  ret
|}]

(* Both arms are the same constant, so no csel is needed. *)
let select_same_constant x = Builtins.select x 0 0
[%%expect_asm X86_64{|
select_same_constant:
  movl  $1, %eax
  ret
|}]

(* Both arms are the same value, so no csel is needed. *)
let select_same_arg x y = Builtins.select x y y
[%%expect_asm X86_64{|
select_same_arg:
  movq  %rbx, %rax
  ret
|}]

(* When the condition holds the two arms are equal, so this is the identity
   on [y]. *)
let select_equal (x : int) (y : int) = Builtins.select (x = y) x y
[%%expect_asm X86_64{|
select_equal:
  movq  %rbx, %rdi
  movq  %rax, %rsi
  cmpq  %rdi, %rsi
  cmove %rax, %rbx
  movq  %rbx, %rax
  ret
|}]

(* CR ttebbi: Having both the test/cmov and cmp/jump is unnecessary. Ideally,
   the jump is eliminated and the cmov selects between [g] and [h] *)
let select_and_match x g h =
  match Builtins.select (Int64_u.equal x #0L) true false with
  | true -> g #()
  | false -> h #()
[%%expect_asm X86_64{|
select_and_match:
  movq  %rax, %rsi
  movq  %rbx, %rax
  movl  $1, %ebx
  movl  $3, %edx
  testq %rsi, %rsi
  cmove %rdx, %rbx
  cmpq  $1, %rbx
  jne   .L0
  movq  (%rdi), %rbx
  movq  %rdi, %rax
  jmp   *%rbx
.L0:
  movq  (%rax), %rbx
  jmp   *%rbx
|}]

(* CR ttebbi: Having both the test/cmov and cmp/jump is unnecessary. Ideally,
   the jump is eliminated and the cmov selects between [g] and [h] *)
let select_and_if x g h =
  if Builtins.select (Int64_u.equal x #0L) true false then g #() else h #()
[%%expect_asm X86_64{|
select_and_if:
  movq  %rax, %rsi
  movq  %rbx, %rax
  movl  $1, %ebx
  movl  $3, %edx
  testq %rsi, %rsi
  cmove %rdx, %rbx
  cmpq  $1, %rbx
  jne   .L0
  movq  (%rdi), %rbx
  movq  %rdi, %rax
  jmp   *%rbx
.L0:
  movq  (%rax), %rbx
  jmp   *%rbx
|}]

(* The inlined [min] and [max] have distinct DWARF ranges, but the peephole
   optimizer should still remove the redundant comparison. *)
let min_max (x : int) y =
  let[@inline always] min x y = Builtins.select (x <= y) x y in
  let[@inline always] max x y = Builtins.select (x >= y) x y in
  #(min x y, max x y)
[%%expect_asm X86_64{|
min_max:
  movq  %rbx, %rsi
  movq  %rax, %rdx
  movq  %rbx, %rdi
  cmpq  %rsi, %rdx
  cmovge %rax, %rdi
  cmovle %rax, %rbx
  movq  %rbx, %rax
  movq  %rdi, %rbx
  ret
|}]
