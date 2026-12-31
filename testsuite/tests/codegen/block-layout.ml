(* TEST
 flags += " -cfg-block-layout -dcfg-invariants";
 only-default-codegen;
 flags += " -g -gdwarf-inlined-frames";
 flags += " -dcmm-check-machtypes";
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
  movq  -8(%rax), %rdi
  salq  $8, %rdi
  shrq  $17, %rdi
  orq   $1, %rdi
  leaq  -2(%rdi), %rsi
  cmpq  $1, %rsi
  jl    .L1
  subq  $8, %rsp
  sarq  $1, %rsi
  movl  $1, %ebx
  xorl  %edx, %edx
.L0:
  leaq  1(%rdx,%rdx), %rcx
  cmpq  %rdi, %rcx
  jae   .L2
  movq  -4(%rax,%rcx,4), %rcx
  leaq  -1(%rbx,%rcx), %rbx
  incq  %rdx
  cmpq  %rsi, %rdx
  jle   .L0
  movq  %rbx, %rax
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

(* The successors that stay in the loop are the fallthroughs, so that the body
   of the loop is contiguous and both exits are after it. *)

let rec mem (x : int) (l : int list) =
  match l with
  | [] -> false
  | y :: l -> if x = y then true else mem x l
[%%expect_asm X86_64{|
mem:
  testb $1, %bl
  jne   .L1
.L0:
  movq  (%rbx), %rdi
  cmpq  %rdi, %rax
  je    .L2
  movq  8(%rbx), %rbx
  testb $1, %bl
  je    .L0
.L1:
  movl  $1, %eax
  ret
.L2:
  movl  $3, %eax
  ret
|}]

(* The exit is also moved out of a loop whose body contains a call. *)

let rec iter_down f n =
  if n = 0
  then ()
  else (
    f n;
    iter_down f (n - 1))
[%%expect_asm X86_64{|
iter_down:
  subq  $24, %rsp
  movq  %rax, %rdi
  movq  %rdi, (%rsp)
  movq  %rbx, %rax
  cmpq  $1, %rax
  je    .L2
.L0:
  movq  (%rdi), %rsi
  movq  %rax, 8(%rsp)
  movq  %rdi, %rbx
  call  *%rsi
.L1:
  movq  8(%rsp), %rax
  addq  $-2, %rax
  movq  (%rsp), %rdi
  cmpq  $1, %rax
  jne   .L0
.L2:
  movl  $1, %eax
  addq  $24, %rsp
  ret
|}]

(* Both outcomes of [a > b] stay in the loop, so loop depth does not order them
   and the original order is used. Only the exit is moved. *)

let rec gcd (a : int) (b : int) =
  if a = b then a else if a > b then gcd (a - b) b else gcd a (b - a)
[%%expect_asm X86_64{|
gcd:
  cmpq  %rbx, %rax
  je    .L1
.L0:
  cmpq  %rbx, %rax
  jle   .L2
  subq  %rbx, %rax
  incq  %rax
  cmpq  %rbx, %rax
  jne   .L0
.L1:
  ret
.L2:
  subq  %rax, %rbx
  incq  %rbx
  cmpq  %rbx, %rax
  jne   .L0
  jmp   .L1
|}]

(* Without a loop, loop depth has no effect: the original order is used. *)

let clamp (x : int) lo hi =
  if x < lo then lo else if x > hi then hi else x
[%%expect_asm X86_64{|
clamp:
  cmpq  %rbx, %rax
  jge   .L0
  movq  %rbx, %rax
  ret
.L0:
  cmpq  %rdi, %rax
  jle   .L1
  movq  %rdi, %rax
  ret
.L1:
  ret
|}]

(* A cold block is placed last even if it is in a loop. Here it is after the
   exit, and the rest of the loop is contiguous. *)

let rec cold_step x =
  let[@cold] slow x = x + 1 in
  if x > 100
  then x
  else if x = 50
  then cold_step (slow x)
  else cold_step (x + x)
[%%expect_asm X86_64{|
cold_step:
  subq  $8, %rsp
.L0:
  cmpq  $201, %rax
  jg    .L2
.L1:
  cmpq  $101, %rax
  je    .L3
  leaq  -1(%rax,%rax), %rax
  cmpq  $201, %rax
  jle   .L1
.L2:
  addq  $8, %rsp
  ret
.L3:
  call  .LcamlTOP7__slow_7_15_code
.L4:
  jmp   .L0

cold_step.slow:
  addq  $2, %rax
  ret
|}]

(* The only successor that stays in this loop is cold, so the exit is the
   fallthrough. *)

let rec cold_body x =
  let[@cold] slow x = x + 1 in
  if x > 100 then x else cold_body (slow x)
[%%expect_asm X86_64{|
cold_body:
  subq  $8, %rsp
.L0:
  cmpq  $201, %rax
  jle   .L1
  addq  $8, %rsp
  ret
.L1:
  call  .LcamlTOP8__slow_9_19_code
.L2:
  jmp   .L0

cold_body.slow:
  addq  $2, %rax
  ret
|}]

(* In the outer loop, the successor that enters the inner loop is preferred to
   the one that skips it. The inner loop is therefore nested inside the outer
   one in the layout too. *)

[@@@ocaml.flambda_o3]

let rec sum_rows (rows : int list list) acc =
  match rows with
  | [] -> acc
  | row :: rows ->
    let rec sum (l : int list) acc =
      match l with [] -> acc | x :: l -> sum l (acc + x)
    in
    sum_rows rows (sum row acc)
[%%expect_asm X86_64{|
sum_rows:
  movq  %rax, %rdi
  movq  %rbx, %rax
  testb $1, %dil
  jne   .L3
.L0:
  movq  (%rdi), %rbx
  testb $1, %bl
  jne   .L2
.L1:
  movq  (%rbx), %rsi
  leaq  -1(%rax,%rsi), %rax
  movq  8(%rbx), %rbx
  testb $1, %bl
  je    .L1
.L2:
  movq  8(%rdi), %rdi
  testb $1, %dil
  je    .L0
.L3:
  ret
|}]
