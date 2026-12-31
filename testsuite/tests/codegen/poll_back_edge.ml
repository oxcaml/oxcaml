(* TEST
 only-default-codegen;
 no-stack-checks;
 no-frame_pointers;
 no-address-sanitizer;
 flags += " -O3 -enable-poll-insertion";
 expect.opt;
*)

(* Regression test for polling loop back-edge codegen (#8485 / #8177):
   when a poll is immediately followed by an unconditional jump (such as a loop
   back edge), the emitter should branch conditionally to the loop header on
   the fast path and jump to the out-of-line GC stub on the cold path, avoiding
   an extra unconditional jump on every iteration. *)

let[@inline never] sum (a : int array) n =
  let acc = ref 0 in
  for i = 0 to n - 1 do
    acc := !acc + Array.unsafe_get a i
  done;
  !acc
[%%expect_asm_full X86_64{|
sum:
  addq  $-2, %rbx
  cmpq  $1, %rbx
  jl    .L2
  subq  $8, %rsp
  sarq  $1, %rbx
  movl  $1, %esi
  xorl  %edi, %edi
.L0:
  movq  (%rax,%rdi,8), %rdx
  leaq  -1(%rsi,%rdx), %rsi
  incq  %rdi
  cmpq  %rbx, %rdi
  jg    .L1
  cmpq  (%r14), %r15
  jae   .L0
  jmp   .L3
.L1:
  movq  %rsi, %rax
  addq  $8, %rsp
  ret
.L2:
  movl  $1, %eax
  ret
.L3:
  call  .Lcaml_call_gc_
.L4:
  jmp   .L0
|}]

let[@inline never] spin_until (r : bool ref) =
  while not !r do
    ()
  done
[%%expect_asm_full X86_64{|
spin_until:
  subq  $8, %rsp
.L0:
  movq  (%rax), %rbx
  xorq  $2, %rbx
  cmpq  $1, %rbx
  je    .L1
  cmpq  (%r14), %r15
  jae   .L0
  jmp   .L2
.L1:
  movl  $1, %eax
  addq  $8, %rsp
  ret
.L2:
  call  .Lcaml_call_gc_
.L3:
  jmp   .L0
|}]
