(* TEST
 flags += " -cfg-block-layout -dcfg-invariants";
 only-default-codegen;
 flags += " -g -gdwarf-inlined-frames";
 expect.opt;
*)

(* The bounds-check failure path of [a.(i)] is a cold continuation
   ([Cmm.is_cold]), so [Cfg_block_layout] sinks its block to the end of the
   function, after the hot loop-exit and empty-array return paths. *)

let sum_loop (a : int array) =
  let acc = ref 0 in
  for i = 0 to Array.length a - 1 do
    acc := !acc + a.(i)
  done;
  !acc
[%%expect_asm X86_64{|
sum_loop:
  movq  -8(%rax), %rbx
  salq  $8, %rbx
  shrq  $17, %rbx
  orq   $1, %rbx
  movq  %rbx, %rdi
  addq  $-2, %rdi
  cmpq  $1, %rdi
  jl    .L1
  subq  $8, %rsp
  sarq  $1, %rdi
  movl  $1, %edx
  xorl  %esi, %esi
.L0:
  leaq  1(%rsi,%rsi), %rcx
  movq  %rbx, %r8
  cmpq  %r8, %rcx
  jae   .L2
  movq  -4(%rax,%rcx,4), %rcx
  leaq  -1(%rdx,%rcx), %rdx
  incq  %rsi
  cmpq  %rdi, %rsi
  jle   .L0
  movq  %rdx, %rax
  addq  $8, %rsp
  ret
.L1:
  movl  $1, %eax
  ret
.L2:
  leaq  <hidden PC-relative offset>(%rip), %rax
  movq  $0, 272(%r14)
  call  caml_raise_exn@PLT
.L3:
|}]

(* Same property for a straight-line function: the cold bounds-check failure
   block is sunk after the hot return path. *)

let get_mid (a : int array) i =
  let v = a.(i) in
  (v * 2) + 1
[%%expect_asm X86_64{|
get_mid:
  movq  -8(%rax), %rdi
  salq  $8, %rdi
  shrq  $17, %rdi
  cmpq  %rdi, %rbx
  jae   .L0
  movq  -4(%rax,%rbx,4), %rax
  leaq  1(%rax,%rax), %rax
  ret
.L0:
  subq  $8, %rsp
  leaq  <hidden PC-relative offset>(%rip), %rax
  movq  $0, 272(%r14)
  call  caml_raise_exn@PLT
.L1:
|}]
