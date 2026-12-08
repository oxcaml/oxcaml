(* TEST
 only-default-codegen;
 flags = " -O3";
 flags += " -experimental-optimizations";
 flags += " -flambda2-simplify-stubs";
 flags += " -g -gdwarf-inlined-frames";
 expect.opt;
*)

let immutable_load l = (List.hd l) + (List.hd l)
[%%expect_asm X86_64{|
immutable_load:
  movq  %rax, %rbx
  testb $1, %bl
  je    .L1
  subq  $8, %rsp
  movq  camlStdlib__List__Pmakeblock2543_19@GOTPCREL(%rip), %rax
  call  caml_reraise_exn@PLT
.L0:
.L1:
  movq  (%rax), %rax
  leaq  -1(%rax,%rax), %rax
  ret
|}]


let mutable_load r = !r + !r
[%%expect_asm X86_64{|
mutable_load:
  movq  (%rax), %rax
  leaq  -1(%rax,%rax), %rax
  ret
|}]

(* CR ttebbi: There is no need to load the stored value. *)
let write_then_read r = r := 5; !r
[%%expect_asm X86_64{|
write_then_read:
  movl  $11, %ebx
  movq  %rbx, (%rax)
  movq  (%rax), %rax
  ret
|}]

let mutable_load_branch r b =
  let x = !r in
  x + if b then !r else 7
[%%expect_asm X86_64{|
mutable_load_branch:
  movq  (%rax), %rdi
  movq  %rbx, %rax
  cmpq  $1, %rax
  jne   .L0
  movl  $15, %eax
  jmp   .L1
.L0:
  movq  %rdi, %rax
.L1:
  movq  %rdi, %rbx
  leaq  -1(%rbx,%rax), %rax
  ret
|}]

type t = {a: int; b: string}
let immutable_load_loop (t: t) =
  let rec foo i acc =
    if i == 0
    then acc
    else foo (i - 1) (acc + t.a)
  in
  foo 10 (t.a)
[%%expect_asm X86_64{|
immutable_load_loop:
  movq  (%rax), %rdi
  movl  $21, %ebx
  movq  %rdi, %rax
.L0:
  movq  %rbx, %rsi
  cmpq  $1, %rsi
  jne   .L1
  ret
.L1:
  movq  %rdi, %rsi
  leaq  -1(%rax,%rsi), %rax
  addq  $-2, %rbx
  jmp   .L0
|}]

(* CR ttebbi: Load elimination inside the loop is not working. *)
let mutable_load_loop r =
  let rec foo i acc = if i == 0 then acc else foo (i - 1) (acc + !r) in
  foo 10 !r
[%%expect_asm X86_64{|
mutable_load_loop:
  movq  %rax, %rdi
  movq  (%rdi), %rax
  movl  $21, %ebx
.L0:
  movq  %rbx, %rsi
  cmpq  $1, %rsi
  jne   .L1
  ret
.L1:
  movq  (%rdi), %rsi
  leaq  -1(%rax,%rsi), %rax
  addq  $-2, %rbx
  jmp   .L0
|}]

(* CR ttebbi: We should figure out that the store and the load cannot alias. *)
let reload_after_nonaliasing_store r out =
  let load r = out := true; !r in
  load r + load r
[%%expect_asm X86_64{|
reload_after_nonaliasing_store:
  movl  $3, %edi
  movq  %rdi, (%rbx)
  movq  (%rax), %rdi
  movl  $3, %esi
  movq  %rsi, (%rbx)
  movq  %rdi, %rbx
  movq  (%rax), %rax
  leaq  -1(%rax,%rbx), %rax
  ret
|}]
