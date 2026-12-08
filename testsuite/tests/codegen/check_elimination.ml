(* TEST
 flags += " -O3";
 flags += " -experimental-optimizations";
 only-default-codegen;
 flags += " -g -gdwarf-inlined-frames";
 expect.opt;
*)


(* CR ttebbi: The second check is is duplicated but not folded away. *)
let unwrap_twice o = Option.value ~default:7 o + Option.value ~default:7 o
[%%expect_asm X86_64{|
unwrap_twice:
  movq  %rax, %rbx
  testb $1, %bl
  je    .L0
  movl  $15, %ebx
  jmp   .L1
.L0:
  movq  (%rax), %rbx
.L1:
  movq  %rax, %rdi
  testb $1, %dil
  je    .L2
  movl  $15, %eax
  jmp   .L3
.L2:
  movq  (%rax), %rax
.L3:
  leaq  -1(%rax,%rbx), %rax
  ret
|}]


(* CR ttebbi: Array bounds checks are not eliminated. *)
let arr_sum arr =
  let sum = ref 0 in
  for i = 0 to Array.length arr - 1 do
    sum := !sum + arr.(i)
  done;
  !sum
;;
[%%expect_asm X86_64{|
arr_sum:
  movq  -8(%rax), %rbx
  salq  $8, %rbx
  shrq  $17, %rbx
  orq   $1, %rbx
  movq  %rbx, %rcx
  movq  %rcx, %rbx
  addq  $-2, %rbx
  cmpq  $1, %rbx
  jl    .L3
  subq  $8, %rsp
  sarq  $1, %rbx
  movl  $1, %esi
  xorl  %edi, %edi
.L0:
  leaq  1(%rdi,%rdi), %rdx
  movq  %rcx, %r8
  cmpq  %r8, %rdx
  jae   .L1
  movq  -4(%rax,%rdx,4), %rdx
  leaq  -1(%rsi,%rdx), %rsi
  incq  %rdi
  cmpq  %rbx, %rdi
  jle   .L0
  movq  %rsi, %rax
  addq  $8, %rsp
  ret
.L1:
  movq  <hidden PC-relative offset>(%rip), %rax
  movq  $0, 272(%r14)
  call  caml_raise_exn@PLT
.L2:
.L3:
  movl  $1, %eax
  ret
|}]

(* CR ttebbi: The generated control flow branches two times on
   should_continue. Additionally, we materialise the should_continue bit. *)
let search ~target (start : int list) =
  let node = ref start in
  while
    match !node with
    | [] -> false
    | x :: xs ->
      let should_continue = target < x in
      if should_continue then node := xs;
      should_continue
  do () done;
  !node
;;
[%%expect_asm X86_64{|
search:
  movq  %rax, %rsi
.L0:
  movq  %rbx, %rax
  testb $1, %al
  je    .L1
  xorl  %edi, %edi
  movl  $1, %eax
  jmp   .L4
.L1:
  movq  (%rbx), %rax
  movq  %rax, %rdx
  movq  %rsi, %rcx
  xorl  %edi, %edi
  cmpq  %rdx, %rcx
  setl  %dil
  jge   .L2
  movq  8(%rbx), %rax
  testq %rdi, %rdi
  jne   .L3
  jmp   .L4
.L2:
  movq  %rbx, %rax
  testq %rdi, %rdi
  je    .L4
.L3:
  movq  %rax, %rbx
  jmp   .L0
.L4:
  ret
|}]

(* CR ttebbi: The second branch is always true. *)
let redundant_compare (x: int) = if x > 0 && x > 5 then 100 else 200
[%%expect_asm X86_64{|
redundant_compare:
  cmpq  $1, %rax
  jle   .L0
  cmpq  $11, %rax
  jle   .L0
  movl  $201, %eax
  ret
.L0:
  movl  $401, %eax
  ret
|}]

(* CR ttebbi: We don't learn that x is 3 in the first case. *)
let learn_from_branch (x : int) : int =
  match x with
  | 3 -> x * 2
  | _ -> 100
[%%expect_asm X86_64{|
learn_from_branch:
  cmpq  $7, %rax
  je    .L0
  movl  $201, %eax
  ret
.L0:
  leaq  -1(%rax,%rax), %rax
  ret
|}]


(* CR ttebbi: We shouldn't materialize the boolean and some branches are
   imposssible to take. *)
let complex_branching_on_two_comparisons (x: int) (y: int) c1 c2 c3 =
 match x = 2, y = 2 with
 | true, true -> c1 ()
 | _, false -> c2 ()
 | false, _ -> c3 ()
[%%expect_asm X86_64{|
complex_branching_on_two_comparisons:
  movq  %rbx, %rcx
  movq  %rsi, %rbx
  movq  %rcx, %rsi
  cmpq  $5, %rax
  jne   .L0
  cmpq  $5, %rsi
  jne   .L0
  movl  $1, %eax
  movq  (%rdi), %rsi
  movq  %rdi, %rbx
  jmp   *%rsi
.L0:
  cmpq  $5, %rsi
  jne   .L1
  movl  $1, %eax
  movq  (%rdx), %rdi
  movq  %rdx, %rbx
  jmp   *%rdi
.L1:
  movl  $1, %eax
  movq  (%rbx), %rdi
  jmp   *%rdi
|}]
