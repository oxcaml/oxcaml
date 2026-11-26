(* TEST
 flambda2;
 flags += " -flambda2-inline-small-function-size 0";
 flags += " -flambda2-inline-large-function-size 0";
 flags += " -O3";
 flags += " -x86-peephole-optimize";
 flags += " -regalloc irc";
 flags += " -cfg-merge-blocks";
 only-default-codegen;
 expect.opt with dump-simplify;
*)

(* Exercise the [simplify_switch_expr] single-arg-to-same-destination
   optimisation for each supported value kind. The expected assembly must
   load the per-arm constant from a static lookup table (of the appropriate
   element kind), so a regression in [simplify_switch_expr.ml] that drops the
   optimisation for a kind will be caught when the [%%expect_asm] blocks are
   regenerated. Empty blocks below are to be filled on an x86_64 machine. *)

type t = A | B | C | D

let match_tagged_immediate (t : t) : int =
  match t with
  | A -> 5
  | B -> 10
  | C -> 2
  | D -> 7
[%%expect_asm X86_64{|
match_tagged_immediate:
  leaq  <hidden PC-relative offset>(%rip), %rbx
  movq  -4(%rbx,%rax,4), %rax
  ret
|}]
[%%expect_fexpr Simplify{|
<<<<<<< HEAD
<<<<<<< HEAD
let code match_tagged_immediate_0 deleted in
let $switch_block_3 = Value_array [|5; 10; 2; 7|] in
||||||| parent of e9ea169fd4 (rework lifted constants)
let code match_tagged_immediate_0 deleted in
let $camlTOP2__switch_block_3 = Value_array [|5; 10; 2; 7|] in
=======
let $camlTOP2__switch_block_3 = Value_array [|5; 10; 2; 7|] in
||||||| parent of eeedf095 (update tests)
let $camlTOP2__switch_block_3 = Value_array [|5; 10; 2; 7|] in
=======
>>>>>>> eeedf095 (update tests)
let code match_tagged_immediate_0 deleted in
<<<<<<< HEAD
>>>>>>> e9ea169fd4 (rework lifted constants)
||||||| parent of eeedf095 (update tests)
=======
let $camlTOP2__switch_block_3 = Value_array [|5; 10; 2; 7|] in
>>>>>>> eeedf095 (update tests)
let code loopify(never) size(2) newer_version_of(match_tagged_immediate_0)
      match_tagged_immediate_0_1 (t : imm tagged)
        my_closure &my_alloc_region my_depth
        : imm tagged =
  let arg = %array_load.`imm` ($switch_block_3, t) in
  goto ret (arg)
in
let $match_tagged_immediate_2 =
  closure match_tagged_immediate_0_1 @match_tagged_immediate &toplevel
in
let $. = Block 0 ($match_tagged_immediate_2) in
goto ret ($.)
|}]

external untag_int : int -> int# = "%untag_int"

let match_naked_immediate (t : t) : int# =
  match t with
  | A -> untag_int 5
  | B -> untag_int 10
  | C -> untag_int 2
  | D -> untag_int 7
[%%expect_asm X86_64{|
match_naked_immediate:
  leaq  <hidden PC-relative offset>(%rip), %rbx
  movq  -4(%rbx,%rax,4), %rax
  ret
|}]
[%%expect_fexpr Simplify{|
<<<<<<< HEAD
<<<<<<< HEAD
let code match_naked_immediate_1 deleted in
let $switch_block_8 = Int_array [|5; 10; 2; 7|] in
||||||| parent of e9ea169fd4 (rework lifted constants)
let code match_naked_immediate_1 deleted in
let $camlTOP4__switch_block_8 = Int_array [|5; 10; 2; 7|] in
=======
let $camlTOP4__switch_block_8 = Int_array [|5; 10; 2; 7|] in
||||||| parent of eeedf095 (update tests)
let $camlTOP4__switch_block_8 = Int_array [|5; 10; 2; 7|] in
=======
>>>>>>> eeedf095 (update tests)
let code match_naked_immediate_1 deleted in
<<<<<<< HEAD
>>>>>>> e9ea169fd4 (rework lifted constants)
||||||| parent of eeedf095 (update tests)
=======
let $camlTOP4__switch_block_8 = Int_array [|5; 10; 2; 7|] in
>>>>>>> eeedf095 (update tests)
let code loopify(never) size(2) newer_version_of(match_naked_immediate_1)
      match_naked_immediate_1_1 (t : imm tagged)
        my_closure &my_alloc_region my_depth
        : imm =
  let arg = %array_load.`int` ($switch_block_8, t) in
  goto ret (arg)
in
let $match_naked_immediate_7 =
  closure match_naked_immediate_1_1 @match_naked_immediate &toplevel
in
let $. = Block 0 ($match_naked_immediate_7) in
goto ret ($.)
|}]

let match_naked_float (t : t) : float# =
  match t with
  | A -> #5.0
  | B -> #10.0
  | C -> #2.0
  | D -> #7.0
[%%expect_asm X86_64{|
match_naked_float:
  leaq  <hidden PC-relative offset>(%rip), %rbx
  vmovsd -4(%rbx,%rax,4), %xmm0
  ret
|}]
[%%expect_fexpr Simplify{|
<<<<<<< HEAD
<<<<<<< HEAD
let code match_naked_float_2 deleted in
let $switch_block_12 = Float_array [|0x1.4p+2; 0x1.4p+3; 0x1p+1; 0x1.cp+2|]
||||||| parent of e9ea169fd4 (rework lifted constants)
||||||| parent of eeedf095 (update tests)
=======
>>>>>>> eeedf095 (update tests)
let code match_naked_float_2 deleted in
let $camlTOP5__switch_block_12 =
  Float_array [|0x1.4p+2;
  0x1.4p+3;
  0x1p+1;
  0x1.cp+2|]
=======
let $camlTOP5__switch_block_12 =
  Float_array [|0x1.4p+2;
  0x1.4p+3;
  0x1p+1;
  0x1.cp+2|]
>>>>>>> e9ea169fd4 (rework lifted constants)
in
let code loopify(never) size(2) newer_version_of(match_naked_float_2)
      match_naked_float_2_1 (t : imm tagged)
        my_closure &my_alloc_region my_depth
        : float =
  let arg = %array_load.`float` ($switch_block_12, t) in
  goto ret (arg)
in
let $match_naked_float_11 =
  closure match_naked_float_2_1 @match_naked_float &toplevel
in
let $. = Block 0 ($match_naked_float_11) in
goto ret ($.)
|}]

let match_naked_float32 (t : t) : float32_u =
  match t with
  | A -> #5.0s
  | B -> #10.0s
  | C -> #2.0s
  | D -> #7.0s
[%%expect_asm X86_64{|
match_naked_float32:
  leaq  <hidden PC-relative offset>(%rip), %rbx
  vmovss -2(%rbx,%rax,2), %xmm0
  ret
|}]
[%%expect_fexpr Simplify{|
<<<<<<< HEAD
<<<<<<< HEAD
let code match_naked_float32_3 deleted in
let $switch_block_16 =
||||||| parent of e9ea169fd4 (rework lifted constants)
||||||| parent of eeedf095 (update tests)
=======
>>>>>>> eeedf095 (update tests)
let code match_naked_float32_3 deleted in
let $camlTOP6__switch_block_16 =
=======
let $camlTOP6__switch_block_16 =
>>>>>>> e9ea169fd4 (rework lifted constants)
  Float32_array [|0x1.4p+2s;
  0x1.4p+3s;
  0x1p+1s;
  0x1.cp+2s|]
in
let code loopify(never) size(3) newer_version_of(match_naked_float32_3)
      match_naked_float32_3_1 (t : imm tagged)
        my_closure &my_alloc_region my_depth
        : float32 =
  let arg = %array_load.`float32` ($switch_block_16, t) in
  goto ret (arg)
in
let $match_naked_float32_15 =
  closure match_naked_float32_3_1 @match_naked_float32 &toplevel
in
let $. = Block 0 ($match_naked_float32_15) in
goto ret ($.)
|}]

let match_naked_int32 (t : t) : int32_u =
  match t with
  | A -> #5l
  | B -> #10l
  | C -> #2l
  | D -> #7l
[%%expect_asm X86_64{|
match_naked_int32:
  leaq  <hidden PC-relative offset>(%rip), %rbx
  movslq -2(%rbx,%rax,2), %rax
  ret
|}]
[%%expect_fexpr Simplify{|
<<<<<<< HEAD
<<<<<<< HEAD
let code match_naked_int32_4 deleted in
let $switch_block_20 = Int32_array [|5l; 10l; 2l; 7l|] in
||||||| parent of e9ea169fd4 (rework lifted constants)
let code match_naked_int32_4 deleted in
let $camlTOP7__switch_block_20 = Int32_array [|5l; 10l; 2l; 7l|] in
=======
let $camlTOP7__switch_block_20 = Int32_array [|5l; 10l; 2l; 7l|] in
||||||| parent of eeedf095 (update tests)
let $camlTOP7__switch_block_20 = Int32_array [|5l; 10l; 2l; 7l|] in
=======
>>>>>>> eeedf095 (update tests)
let code match_naked_int32_4 deleted in
<<<<<<< HEAD
>>>>>>> e9ea169fd4 (rework lifted constants)
||||||| parent of eeedf095 (update tests)
=======
let $camlTOP7__switch_block_20 = Int32_array [|5l; 10l; 2l; 7l|] in
>>>>>>> eeedf095 (update tests)
let code loopify(never) size(3) newer_version_of(match_naked_int32_4)
      match_naked_int32_4_1 (t : imm tagged)
        my_closure &my_alloc_region my_depth
        : int32 =
  let arg = %array_load.`int32` ($switch_block_20, t) in
  goto ret (arg)
in
let $match_naked_int32_19 =
  closure match_naked_int32_4_1 @match_naked_int32 &toplevel
in
let $. = Block 0 ($match_naked_int32_19) in
goto ret ($.)
|}]

let match_naked_int64 (t : t) : int64_u =
  match t with
  | A -> #5L
  | B -> #10L
  | C -> #2L
  | D -> #7L
[%%expect_asm X86_64{|
match_naked_int64:
  leaq  <hidden PC-relative offset>(%rip), %rbx
  movq  -4(%rbx,%rax,4), %rax
  ret
|}]
[%%expect_fexpr Simplify{|
<<<<<<< HEAD
<<<<<<< HEAD
let code match_naked_int64_5 deleted in
let $switch_block_24 = Int64_array [|5L; 10L; 2L; 7L|] in
||||||| parent of e9ea169fd4 (rework lifted constants)
let code match_naked_int64_5 deleted in
let $camlTOP8__switch_block_24 = Int64_array [|5L; 10L; 2L; 7L|] in
=======
let $camlTOP8__switch_block_24 = Int64_array [|5L; 10L; 2L; 7L|] in
||||||| parent of eeedf095 (update tests)
let $camlTOP8__switch_block_24 = Int64_array [|5L; 10L; 2L; 7L|] in
=======
>>>>>>> eeedf095 (update tests)
let code match_naked_int64_5 deleted in
<<<<<<< HEAD
>>>>>>> e9ea169fd4 (rework lifted constants)
||||||| parent of eeedf095 (update tests)
=======
let $camlTOP8__switch_block_24 = Int64_array [|5L; 10L; 2L; 7L|] in
>>>>>>> eeedf095 (update tests)
let code loopify(never) size(2) newer_version_of(match_naked_int64_5)
      match_naked_int64_5_1 (t : imm tagged)
        my_closure &my_alloc_region my_depth
        : int64 =
  let arg = %array_load.`int64` ($switch_block_24, t) in
  goto ret (arg)
in
let $match_naked_int64_23 =
  closure match_naked_int64_5_1 @match_naked_int64 &toplevel
in
let $. = Block 0 ($match_naked_int64_23) in
goto ret ($.)
|}]

let match_naked_nativeint (t : t) : nativeint_u =
  match t with
  | A -> #5n
  | B -> #10n
  | C -> #2n
  | D -> #7n
[%%expect_asm X86_64{|
match_naked_nativeint:
  leaq  <hidden PC-relative offset>(%rip), %rbx
  movq  -4(%rbx,%rax,4), %rax
  ret
|}]
[%%expect_fexpr Simplify{|
<<<<<<< HEAD
<<<<<<< HEAD
let code match_naked_nativeint_6 deleted in
let $switch_block_28 = Nativeint_array [|5n; 10n; 2n; 7n|] in
||||||| parent of e9ea169fd4 (rework lifted constants)
let code match_naked_nativeint_6 deleted in
let $camlTOP9__switch_block_28 = Nativeint_array [|5n; 10n; 2n; 7n|] in
=======
let $camlTOP9__switch_block_28 = Nativeint_array [|5n; 10n; 2n; 7n|] in
||||||| parent of eeedf095 (update tests)
let $camlTOP9__switch_block_28 = Nativeint_array [|5n; 10n; 2n; 7n|] in
=======
>>>>>>> eeedf095 (update tests)
let code match_naked_nativeint_6 deleted in
<<<<<<< HEAD
>>>>>>> e9ea169fd4 (rework lifted constants)
||||||| parent of eeedf095 (update tests)
=======
let $camlTOP9__switch_block_28 = Nativeint_array [|5n; 10n; 2n; 7n|] in
>>>>>>> eeedf095 (update tests)
let code loopify(never) size(2) newer_version_of(match_naked_nativeint_6)
      match_naked_nativeint_6_1 (t : imm tagged)
        my_closure &my_alloc_region my_depth
        : nativeint =
  let arg = %array_load.`nativeint` ($switch_block_28, t) in
  goto ret (arg)
in
let $match_naked_nativeint_27 =
  closure match_naked_nativeint_6_1 @match_naked_nativeint &toplevel
in
let $. = Block 0 ($match_naked_nativeint_27) in
goto ret ($.)
|}]

let match_naked_int8 (t : t) : int8# =
  match t with
  | A -> #5s
  | B -> #10s
  | C -> #2s
  | D -> #7s
[%%expect_asm X86_64{|
match_naked_int8:
  sarq  $1, %rax
  leaq  <hidden PC-relative offset>(%rip), %rbx
  movsbq (%rbx,%rax), %rax
  ret
|}]
[%%expect_fexpr Simplify{|
<<<<<<< HEAD
<<<<<<< HEAD
let code match_naked_int8_7 deleted in
let $switch_block_32 = Int8_array [|5s; 10s; 2s; 7s|] in
||||||| parent of e9ea169fd4 (rework lifted constants)
let code match_naked_int8_7 deleted in
let $camlTOP10__switch_block_32 = Int8_array [|5s; 10s; 2s; 7s|] in
=======
let $camlTOP10__switch_block_32 = Int8_array [|5s; 10s; 2s; 7s|] in
||||||| parent of eeedf095 (update tests)
let $camlTOP10__switch_block_32 = Int8_array [|5s; 10s; 2s; 7s|] in
=======
>>>>>>> eeedf095 (update tests)
let code match_naked_int8_7 deleted in
<<<<<<< HEAD
>>>>>>> e9ea169fd4 (rework lifted constants)
||||||| parent of eeedf095 (update tests)
=======
let $camlTOP10__switch_block_32 = Int8_array [|5s; 10s; 2s; 7s|] in
>>>>>>> eeedf095 (update tests)
let code loopify(never) size(3) newer_version_of(match_naked_int8_7)
      match_naked_int8_7_1 (t : imm tagged)
        my_closure &my_alloc_region my_depth
        : int8 =
  let arg = %array_load.`int8` ($switch_block_32, t) in
  goto ret (arg)
in
let $match_naked_int8_31 =
  closure match_naked_int8_7_1 @match_naked_int8 &toplevel
in
let $. = Block 0 ($match_naked_int8_31) in
goto ret ($.)
|}]

let match_naked_int16 (t : t) : int16# =
  match t with
  | A -> #5S
  | B -> #10S
  | C -> #2S
  | D -> #7S
[%%expect_asm X86_64{|
match_naked_int16:
  leaq  <hidden PC-relative offset>(%rip), %rbx
  movswq -1(%rbx,%rax), %rax
  ret
|}]
[%%expect_fexpr Simplify{|
<<<<<<< HEAD
<<<<<<< HEAD
let code match_naked_int16_8 deleted in
let $switch_block_36 = Int16_array [|5S; 10S; 2S; 7S|] in
||||||| parent of e9ea169fd4 (rework lifted constants)
let code match_naked_int16_8 deleted in
let $camlTOP11__switch_block_36 = Int16_array [|5S; 10S; 2S; 7S|] in
=======
let $camlTOP11__switch_block_36 = Int16_array [|5S; 10S; 2S; 7S|] in
||||||| parent of eeedf095 (update tests)
let $camlTOP11__switch_block_36 = Int16_array [|5S; 10S; 2S; 7S|] in
=======
>>>>>>> eeedf095 (update tests)
let code match_naked_int16_8 deleted in
<<<<<<< HEAD
>>>>>>> e9ea169fd4 (rework lifted constants)
||||||| parent of eeedf095 (update tests)
=======
let $camlTOP11__switch_block_36 = Int16_array [|5S; 10S; 2S; 7S|] in
>>>>>>> eeedf095 (update tests)
let code loopify(never) size(3) newer_version_of(match_naked_int16_8)
      match_naked_int16_8_1 (t : imm tagged)
        my_closure &my_alloc_region my_depth
        : int16 =
  let arg = %array_load.`int16` ($switch_block_36, t) in
  goto ret (arg)
in
let $match_naked_int16_35 =
  closure match_naked_int16_8_1 @match_naked_int16 &toplevel
in
let $. = Block 0 ($match_naked_int16_35) in
goto ret ($.)
|}]

let match_symbol (t : t) : string =
  match t with
  | A -> "alpha"
  | B -> "beta"
  | C -> "gamma"
  | D -> "delta"
[%%expect_asm X86_64{|
match_symbol:
  leaq  <hidden PC-relative offset>(%rip), %rbx
  movq  -4(%rbx,%rax,4), %rax
  ret
|}]
[%%expect_fexpr Simplify{|
<<<<<<< HEAD
<<<<<<< HEAD
let $immstring_38 = "alpha" in
let $immstring_39 = "beta" in
let $immstring_40 = "gamma" in
let $immstring_41 = "delta" in
let code match_symbol_9 deleted in
let $switch_block_43 =
  Value_array [|$immstring_38;
  $immstring_39;
  $immstring_40;
  $immstring_41|]
||||||| parent of e9ea169fd4 (rework lifted constants)
let $camlTOP12__immstring_38 = "alpha" in
let $camlTOP12__immstring_39 = "beta" in
let $camlTOP12__immstring_40 = "gamma" in
let $camlTOP12__immstring_41 = "delta" in
let code match_symbol_9 deleted in
let $camlTOP12__switch_block_43 =
  Value_array [|$camlTOP12__immstring_38;
  $camlTOP12__immstring_39;
  $camlTOP12__immstring_40;
  $camlTOP12__immstring_41|]
=======
let $camlTOP12__immstring_41 = "delta" in
let $camlTOP12__immstring_40 = "gamma" in
let $camlTOP12__immstring_39 = "beta" in
||||||| parent of eeedf095 (update tests)
let $camlTOP12__immstring_41 = "delta" in
let $camlTOP12__immstring_40 = "gamma" in
let $camlTOP12__immstring_39 = "beta" in
=======
>>>>>>> eeedf095 (update tests)
let $camlTOP12__immstring_38 = "alpha" in
let $camlTOP12__immstring_39 = "beta" in
let $camlTOP12__immstring_40 = "gamma" in
let $camlTOP12__immstring_41 = "delta" in
let code match_symbol_9 deleted in
let $camlTOP12__switch_block_43 =
  Value_array [|$camlTOP12__immstring_38;
  $camlTOP12__immstring_39;
  $camlTOP12__immstring_40;
  $camlTOP12__immstring_41|]
>>>>>>> e9ea169fd4 (rework lifted constants)
in
let code loopify(never) size(2) newer_version_of(match_symbol_9)
      match_symbol_9_1 (t : imm tagged)
        my_closure &my_alloc_region my_depth
        : val =
  let arg = %array_load ($switch_block_43, t) in
  goto ret (arg)
in
let $match_symbol_42 = closure match_symbol_9_1 @match_symbol &toplevel in
let $. = Block 0 ($match_symbol_42) in
goto ret ($.)
|}]

(* Mixed symbol and tagged-immediate arms. Both are of kind [value], so the
   simplifier can put them in a single value-kind lookup table (see
   [Symbols_or_tagged_immediates] in [simplify_switch_expr.ml]). *)

type foo = P | Q | R1 of int | R2 of string

let match_symbol_or_tagged_immediate (t : t) : foo =
  match t with
  | A -> R2 "foo"
  | B -> Q
  | C -> R1 42
  | D -> P
[%%expect_asm X86_64{|
match_symbol_or_tagged_immediate:
  leaq  <hidden PC-relative offset>(%rip), %rbx
  movq  -4(%rbx,%rax,4), %rax
  ret
|}]
[%%expect_fexpr Simplify{|
<<<<<<< HEAD
<<<<<<< HEAD
let $immstring_46 = "foo" in
let $const_block_47 = Block 1 ($immstring_46) in
let $const_block_48 = Block 0 (42) in
let code match_symbol_or_tagged_immediate_10 deleted in
let $switch_block_50 = Value_array [|$const_block_47; 1; $const_block_48; 0|]
||||||| parent of e9ea169fd4 (rework lifted constants)
let $camlTOP14__immstring_46 = "foo" in
let $camlTOP14__const_block_47 = Block 1 ($camlTOP14__immstring_46) in
let $camlTOP14__const_block_48 = Block 0 (42) in
let code match_symbol_or_tagged_immediate_10 deleted in
let $camlTOP14__switch_block_50 =
  Value_array [|$camlTOP14__const_block_47;
  1;
  $camlTOP14__const_block_48;
  0|]
=======
let $camlTOP14__const_block_48 = Block 0 (42) in
||||||| parent of eeedf095 (update tests)
let $camlTOP14__const_block_48 = Block 0 (42) in
=======
>>>>>>> eeedf095 (update tests)
let $camlTOP14__immstring_46 = "foo" in
let $camlTOP14__const_block_47 = Block 1 ($camlTOP14__immstring_46) in
let $camlTOP14__const_block_48 = Block 0 (42) in
let code match_symbol_or_tagged_immediate_10 deleted in
let $camlTOP14__switch_block_50 =
  Value_array [|$camlTOP14__const_block_47;
  1;
  $camlTOP14__const_block_48;
  0|]
>>>>>>> e9ea169fd4 (rework lifted constants)
in
let code loopify(never) size(2) newer_version_of(match_symbol_or_tagged_immediate_10)
      match_symbol_or_tagged_immediate_10_1 (t : imm tagged)
        my_closure &my_alloc_region my_depth
        : [ 0 |1 | 0 of imm tagged |1 of val ] =
  let arg = %array_load ($switch_block_50, t) in
  goto ret (arg)
in
let $match_symbol_or_tagged_immediate_49 =
  closure match_symbol_or_tagged_immediate_10_1
    @match_symbol_or_tagged_immediate &toplevel
in
let $. = Block 0 ($match_symbol_or_tagged_immediate_49) in
goto ret ($.)
|}]

(* As above, but additionally including a [Null] arm. The [Null] constant is
   of kind [value], so it can sit in the same value-kind lookup table as the
   symbol and tagged-immediate arms. *)

let match_symbol_tagged_or_null (t : t) : foo or_null =
  match t with
  | A -> This (R2 "foo")
  | B -> Null
  | C -> This (R1 42)
  | D -> This P
[%%expect_asm X86_64{|
match_symbol_tagged_or_null:
  leaq  <hidden PC-relative offset>(%rip), %rbx
  movq  -4(%rbx,%rax,4), %rax
  ret
|}]
[%%expect_fexpr Simplify{|
<<<<<<< HEAD
<<<<<<< HEAD
let $immstring_52 = "foo" in
let $const_block_53 = Block 1 ($immstring_52) in
let $const_block_54 = Block 0 (42) in
let code match_symbol_tagged_or_null_11 deleted in
let $switch_block_56 =
  Value_array [|$const_block_53;
||||||| parent of e9ea169fd4 (rework lifted constants)
let $camlTOP15__immstring_52 = "foo" in
let $camlTOP15__const_block_53 = Block 1 ($camlTOP15__immstring_52) in
let $camlTOP15__const_block_54 = Block 0 (42) in
let code match_symbol_tagged_or_null_11 deleted in
let $camlTOP15__switch_block_56 =
  Value_array [|$camlTOP15__const_block_53;
=======
let $camlTOP15__const_block_54 = Block 0 (42) in
||||||| parent of eeedf095 (update tests)
let $camlTOP15__const_block_54 = Block 0 (42) in
=======
>>>>>>> eeedf095 (update tests)
let $camlTOP15__immstring_52 = "foo" in
let $camlTOP15__const_block_53 = Block 1 ($camlTOP15__immstring_52) in
let $camlTOP15__const_block_54 = Block 0 (42) in
let code match_symbol_tagged_or_null_11 deleted in
let $camlTOP15__switch_block_56 =
  Value_array [|$camlTOP15__const_block_53;
>>>>>>> e9ea169fd4 (rework lifted constants)
  null;
  $const_block_54;
  0|]
in
let code loopify(never) size(2) newer_version_of(match_symbol_tagged_or_null_11)
      match_symbol_tagged_or_null_11_1 (t : imm tagged)
        my_closure &my_alloc_region my_depth =
  let arg = %array_load ($switch_block_56, t) in
  goto ret (arg)
in
let $match_symbol_tagged_or_null_55 =
  closure match_symbol_tagged_or_null_11_1 @match_symbol_tagged_or_null
    &toplevel
in
let $. = Block 0 ($match_symbol_tagged_or_null_55) in
goto ret ($.)
|}]
