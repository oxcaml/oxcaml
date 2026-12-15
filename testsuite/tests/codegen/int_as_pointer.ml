(* TEST
 only-default-codegen;
 flags = " -O3";
 flags += " -test-optimizations";
 flags += " -g -gdwarf-inlined-frames";
 flags += " -dcmm-check-machtypes";
 expect.opt;
*)

(* The result of [%int_as_pointer] is a pointer outside the heap, which the GC
   ignores. An access to one of its fields is a single instruction: the pointer
   needs no register of its own. *)

external int_as_pointer : int -> 'a = "%int_as_pointer"

let load (p : int) : int =
  let r : int ref = int_as_pointer p in
  !r
[%%expect_asm X86_64{|
load:
  movq  -1(%rax), %rax
  ret
|}]

let load_second_field (p : int) : int =
  let r : int * int = int_as_pointer p in
  snd r
[%%expect_asm X86_64{|
load_second_field:
  movq  7(%rax), %rax
  ret
|}]

let store (p : int) (x : int) =
  let r : int ref = int_as_pointer p in
  r := x
[%%expect_asm X86_64{|
store:
  movq  %rbx, -1(%rax)
  movl  $1, %eax
  ret
|}]
