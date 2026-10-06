(* TEST
   flambda2;
   expect.opt with dump-simplify;
 *)

[@@@flambda_o3]

type t = A | B | C | D

let all_boolean_simplifications x = function
  (* identity, not, invariant *)
  | true -> #(true, false, x)
  | false -> #(false, true, x)
[%%expect_fexpr Simplify{|
let code all_boolean_simplifications_0 deleted in
let code loopify(never) size(2) newer_version_of(all_boolean_simplifications_0)
      all_boolean_simplifications_0_1 (x, param : imm tagged)
        my_closure &my_alloc_region my_depth
        : val * val * val =
  let not_scrutinee = %boolean_not (param) in
  goto ret (param, not_scrutinee, x)
in
let $all_boolean_simplifications_3 =
  closure all_boolean_simplifications_0_1 @all_boolean_simplifications
    &toplevel
in
let $. = Block 0 ($all_boolean_simplifications_3) in
goto ret ($.)
|}]

let all_large_simplifications x = function
  (* identity, invariant, affine, lookup table *)
  | A -> #(0, x, 1, None)
  | B -> #(1, x, 2, None)
  | C -> #(2, x, 3, Some 0)
  | D -> #(3, x, 4, Some 0)
[%%expect_fexpr Simplify{|
let $const_block_5 = Block 0 (0) in
let code all_large_simplifications_1 deleted in
let $switch_block_7 = Value_array [|0; 0; $const_block_5; $const_block_5|] in
let code loopify(never) size(4) newer_version_of(all_large_simplifications_1)
      all_large_simplifications_1_1 (x, param : imm tagged)
        my_closure &my_alloc_region my_depth
        : val * val * val * val =
  let final_arg = %int_barith.add (1, param) in
  let arg = %array_load ($switch_block_7, param) in
  goto ret (param, x, final_arg, arg)
in
let $all_large_simplifications_6 =
  closure all_large_simplifications_1_1 @all_large_simplifications &toplevel
in
let $. = Block 0 ($all_large_simplifications_6) in
goto ret ($.)
|}]

let shared_affine_functions = function
  (* x -> 2x, 2x + 1 *)
  | A -> #(0, 1)
  | B -> #(2, 3)
  | C -> #(4, 5)
  | D -> #(6, 7)
[%%expect_fexpr Simplify{|
let code shared_affine_functions_2 deleted in
let code loopify(never) size(7) newer_version_of(shared_affine_functions_2)
      shared_affine_functions_2_1 (param : imm tagged)
        my_closure &my_alloc_region my_depth
        : val * val =
  let scaled_arg = %int_barith.mul (param, 2) in
  let final_arg = %int_barith.add (1, scaled_arg) in
  goto ret (scaled_arg, final_arg)
in
let $shared_affine_functions_10 =
  closure shared_affine_functions_2_1 @shared_affine_functions &toplevel
in
let $. = Block 0 ($shared_affine_functions_10) in
goto ret ($.)
|}]

let shared_lookup_table = function
  (* First arg to prevent simplif from messing with us. *)
  | A -> #(0, None, None)
  | B -> #(1, None, None)
  | C -> #(2, Some 0, Some 0)
  | D -> #(3, Some 0, Some 0)
[%%expect_fexpr Simplify{|
let $const_block_12 = Block 0 (0) in
let code shared_lookup_table_3 deleted in
let $switch_block_14 = Value_array [|0; 0; $const_block_12; $const_block_12|]
in
let code loopify(never) size(2) newer_version_of(shared_lookup_table_3)
      shared_lookup_table_3_1 (param : imm tagged)
        my_closure &my_alloc_region my_depth
        : val * val * val =
  let arg = %array_load ($switch_block_14, param) in
  goto ret (param, arg, arg)
in
let $shared_lookup_table_13 =
  closure shared_lookup_table_3_1 @shared_lookup_table &toplevel
in
let $. = Block 0 ($shared_lookup_table_13) in
goto ret ($.)
|}]

(* CR-someday bclement: this should be a single unboxed product array *)
let multiple_lookup_tables = function
  | A -> #(0, 1)
  | B -> #(1, 1)
  | C -> #(0, 0)
  | D -> #(1, 0)
[%%expect_fexpr Simplify{|
let code multiple_lookup_tables_4 deleted in
<<<<<<< HEAD
let $switch_block_19 = Value_array [|1; 1; 0; 0|] in
let $switch_block_18 = Value_array [|0; 1; 0; 1|] in
||||||| parent of e9ea169fd4 (rework lifted constants)
let $camlTOP7__switch_block_19 = Value_array [|1; 1; 0; 0|] in
let $camlTOP7__switch_block_18 = Value_array [|0; 1; 0; 1|] in
=======
let $camlTOP7__switch_block_18 = Value_array [|0; 1; 0; 1|] in
let $camlTOP7__switch_block_19 = Value_array [|1; 1; 0; 0|] in
>>>>>>> e9ea169fd4 (rework lifted constants)
let code loopify(never) size(3) newer_version_of(multiple_lookup_tables_4)
      multiple_lookup_tables_4_1 (param : imm tagged)
        my_closure &my_alloc_region my_depth
        : val * val =
  let arg = %array_load.`imm` ($switch_block_18, param) in
  let arg_1 = %array_load.`imm` ($switch_block_19, param) in
  goto ret (arg, arg_1)
in
let $multiple_lookup_tables_17 =
  closure multiple_lookup_tables_4_1 @multiple_lookup_tables &toplevel
in
let $. = Block 0 ($multiple_lookup_tables_17) in
goto ret ($.)
|}]

let offset_lookup_table i =
  let t =
    (* Never [A], and simplify knows it. *)
    match i with
    | 0 -> B
    | 1 -> C
    | _ -> D
  in
  match t with
  | A -> assert false
  | B -> 0
  | C -> 2
  | D -> 1
[%%expect_fexpr Simplify{|
let code offset_lookup_table_5 deleted in
let $switch_block_25 = Value_array [|0; 2; 1|] in
let code loopify(never) size(30) newer_version_of(offset_lookup_table_5)
      offset_lookup_table_5_1 (i : imm tagged)
        my_closure &my_alloc_region my_depth
        : imm tagged =
  (let prim = %int_comp.ne (i, 0) in
   switch prim
     | 0 -> k (1i)
     | 1 -> k1
     where k1 =
       let prim_1 = %int_comp.ne (i, 1) in
       switch prim_1
         | 0 -> k (2i)
         | 1 -> k (3i))
    where k (naked_immediate : imm) =
      let tagged_scrutinee = %tag_imm (naked_immediate) in
      let offset_scrutinee = %int_barith.add (tagged_scrutinee, -1) in
      let arg = %array_load.`imm` ($switch_block_25, offset_scrutinee) in
      goto ret (arg)
in
let $offset_lookup_table_24 =
  closure offset_lookup_table_5_1 @offset_lookup_table &toplevel
in
let $. = Block 0 ($offset_lookup_table_24) in
goto ret ($.)
|}]

(* The test below ensures that we don't introduce a %boolean_not primitive that
   could legitimately be evaluated with an argument not in the {0, 1} set. *)

type x = X0 | X1 | X2

type u = Absent | Box_A of t

let poison_prevents_boolean_not b =
  let t =
    (* After variant unboxing, this becomes:

       switch b with
       | 0 -> goto k (0i, 1)
       | 1 -> goto k (1i, 0)
       | 2 -> goto k (1i, <poison>)

       The first arg is a lookup table, and the second is a boolean-not
       operation but only when restricted to its non-poison arms.

       It would be incorrect to transform the whole switch into:

       let arg0 = %array_load (lookup_table, b) in
       let arg1 = %boolean_not b in
       goto k (arg0, arg1)

     *)
    match b with
    | X0 -> Box_A B
    | X1 -> Box_A A
    | X2 -> Absent
  in
  match t with
  | Absent -> A
  | Box_A t -> t
[%%expect_fexpr Simplify{|
let code poison_prevents_boolean_not_6 deleted in
let $switch_block_32 = Int_array [|0; 0; 1|] in
let code loopify(never) size(14) newer_version_of(poison_prevents_boolean_not_6)
      poison_prevents_boolean_not_6_1 (b : imm tagged)
        my_closure &my_alloc_region my_depth
        : imm tagged =
  (let arg = %array_load.`int` ($switch_block_32, b) in
   let final_arg = %int_barith.sub (1, b) in
   goto k (arg, final_arg))
    where k (is_int : imm, unboxed_field_0_0) =
      switch is_int
        | 0 -> ret (unboxed_field_0_0)
        | 1 -> ret (0)
in
let $poison_prevents_boolean_not_31 =
  closure poison_prevents_boolean_not_6_1 @poison_prevents_boolean_not
    &toplevel
in
let $. = Block 0 ($poison_prevents_boolean_not_31) in
goto ret ($.)
|}]
