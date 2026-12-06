(* TEST
 readonly_files = "block_checks.ml";
 setup-ocamlopt.opt-build-env;
 module = "block_checks.ml";
 ocamlopt.opt;
 module = "array_element_size_in_bytes.ml";
 compile_only = "true";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* From testsuite/tests/typing-layouts-arrays/array_element_size_in_bytes.ml:
   the items of it that reach code in typing/ that no other coverage test
   reaches, compiled with ocamlopt.opt. *)

(* Unboxed arrays now use normal blocks instead of custom blocks *)

(* We only compile for 64 bits. *)
let bytes_per_word = 8

(* Tag definitions from Cmm_helpers.Unboxed_or_untagged_array_tags *)
let unboxed_product_array_tag = 0
let unboxed_int32_array_zero_tag = 2
let unboxed_int32_array_one_tag = 3
let unboxed_float32_array_zero_tag = 4
let unboxed_float32_array_one_tag = 5
let unboxed_nativeint_array_tag = 9
let untagged_int_array_tag = 10
let untagged_int16_array_zero_tag = 12
let untagged_int16_array_three_tag = 13
let untagged_int16_array_two_tag = 14
let untagged_int16_array_one_tag = 15
let untagged_int8_array_zero_tag = 16
let untagged_int8_array_seven_tag = 17
let untagged_int8_array_six_tag = 18
let untagged_int8_array_five_tag = 19
let untagged_int8_array_four_tag = 20
let untagged_int8_array_three_tag = 21
let untagged_int8_array_two_tag = 22
let untagged_int8_array_one_tag = 23

external[@layout_poly] size_in_bytes : ('a : any mod separable). 'a array -> int
  = "%array_element_size_in_bytes"

external[@layout_poly] makearray_dynamic :
  ('a : any mod separable). int -> 'a -> 'a array = "%makearray_dynamic"

let array_sizes_to_check = [0; 1; 2; 25]

(* unboxed nativeints *)
let check_nativeintu ~(init : nativeint_u) ~element_size =
  let check_one n =
    let x = makearray_dynamic n init in
    assert ((element_size * n / bytes_per_word) = (Obj.size (Obj.repr x)));
    if n = 0 then
      Block_checks.check_empty_array_is_uniform ~array_type:"nativeint_u" (Obj.repr x)
    else begin
      (* Non-empty arrays have specific tags and are mixed blocks *)
      let tag = Obj.tag (Obj.repr x) in
      let expected_tag =
        match Sys.backend_type with
        | Native -> unboxed_nativeint_array_tag
        | Bytecode | Other _ -> 0
      in
      assert (tag = expected_tag);
      (* Check mixed block has zero scannable fields *)
      match Sys.backend_type with
      | Native -> Block_checks.check_mixed_block_scannable_size ~array_type:"nativeint_u" (Obj.repr x) 0
      | Bytecode | Other _ -> ()
    end
  in
  List.iter check_one array_sizes_to_check

(* unboxed float32s *)
let check_float32u ~(init : float32_u) ~element_size =
  let check_one n =
    let x = makearray_dynamic n init in
    (* These arrays are packed in native code *)
    let padded_n =
      match Sys.backend_type with
      | Native -> if n mod 2 = 0 then n else n + 1
      | Bytecode -> n
      | Other _ -> failwith "Don't know what to do"
    in
    assert ((element_size * padded_n / bytes_per_word) = (Obj.size (Obj.repr x)));
    if n = 0 then
      Block_checks.check_empty_array_is_uniform ~array_type:"float32_u" (Obj.repr x)
    else begin
      (* Check tag based on actual array length (n) not padded length *)
      let tag = Obj.tag (Obj.repr x) in
      match Sys.backend_type with
      | Native ->
        (* Tag is based on original element count, not padded count *)
        let expected_tag =
          if n mod 2 = 0 then unboxed_float32_array_zero_tag
          else unboxed_float32_array_one_tag in
        assert (tag = expected_tag);
        (* Check mixed block has zero scannable fields *)
        Block_checks.check_mixed_block_scannable_size ~array_type:"float32_u" (Obj.repr x) 0
      | Bytecode | Other _ -> ()
    end
  in
  List.iter check_one array_sizes_to_check

(* unboxed int32s *)
let check_int32u ~(init : int32_u) ~element_size =
  let check_one n =
    let x = makearray_dynamic n init in
    (* These arrays are packed in native code *)
    let padded_n =
      match Sys.backend_type with
      | Native -> if n mod 2 = 0 then n else n + 1
      | Bytecode -> n
      | Other _ -> failwith "Don't know what to do"
    in
    assert ((element_size * padded_n / bytes_per_word) = (Obj.size (Obj.repr x)));
    if n = 0 then
      Block_checks.check_empty_array_is_uniform ~array_type:"int32_u" (Obj.repr x)
    else begin
      (* Check tag based on actual array length (n) not padded length *)
      let tag = Obj.tag (Obj.repr x) in
      match Sys.backend_type with
      | Native ->
        (* Tag is based on original element count, not padded count *)
        let expected_tag =
          if n mod 2 = 0 then unboxed_int32_array_zero_tag
          else unboxed_int32_array_one_tag in
        assert (tag = expected_tag);
        (* Check mixed block has zero scannable fields *)
        Block_checks.check_mixed_block_scannable_size ~array_type:"int32_u" (Obj.repr x) 0
      | Bytecode | Other _ -> ()
    end
  in
  List.iter check_one array_sizes_to_check

(* untagged int16s *)
let check_int16u ~(init : int16#) ~element_size =
  let check_one n =
    let x = makearray_dynamic n init in
    (* These arrays are packed in native code *)
    let padded_n =
      match Sys.backend_type with
      | Native -> (n + 3) / 4 * 4
      | Bytecode -> n
      | Other _ -> failwith "Don't know what to do"
    in
    assert
      ((element_size * padded_n / bytes_per_word) = (Obj.size (Obj.repr x)));
    if n = 0 then
      Block_checks.check_empty_array_is_uniform
        ~array_type:"int16#" (Obj.repr x)
    else begin
      (* Check tag based on actual array length (n) not padded length *)
      let tag = Obj.tag (Obj.repr x) in
      match Sys.backend_type with
      | Native ->
        (* Tag is based on original element count, not padded count *)
        let expected_tag =
          match n mod 4 with
          | 0 -> untagged_int16_array_zero_tag
          | 1 -> untagged_int16_array_one_tag
          | 2 -> untagged_int16_array_two_tag
          | 3 -> untagged_int16_array_three_tag
          | _ -> assert false
        in
        assert (tag = expected_tag);
        (* Check mixed block has zero scannable fields *)
        Block_checks.check_mixed_block_scannable_size
          ~array_type:"int16#" (Obj.repr x) 0
      | Bytecode | Other _ -> ()
    end
  in
  List.iter check_one array_sizes_to_check

(* untagged int8s *)
let check_int8u ~(init : int8#) ~element_size =
  let check_one n =
    let x = makearray_dynamic n init in
    (* These arrays are packed in native code *)
    let padded_n =
      match Sys.backend_type with
      | Native -> (n + 7) / 8 * 8
      | Bytecode -> n
      | Other _ -> failwith "Don't know what to do"
    in
    assert
      ((element_size * padded_n / bytes_per_word) = (Obj.size (Obj.repr x)));
    if n = 0 then
      Block_checks.check_empty_array_is_uniform
        ~array_type:"int8#" (Obj.repr x)
    else begin
      (* Check tag based on actual array length (n) not padded length *)
      let tag = Obj.tag (Obj.repr x) in
      match Sys.backend_type with
      | Native ->
        (* Tag is based on original element count, not padded count *)
        let expected_tag =
          match n mod 8 with
          | 0 -> untagged_int8_array_zero_tag
          | 1 -> untagged_int8_array_one_tag
          | 2 -> untagged_int8_array_two_tag
          | 3 -> untagged_int8_array_three_tag
          | 4 -> untagged_int8_array_four_tag
          | 5 -> untagged_int8_array_five_tag
          | 6 -> untagged_int8_array_six_tag
          | 7 -> untagged_int8_array_seven_tag
          | _ -> assert false
        in
        assert (tag = expected_tag);
        (* Check mixed block has zero scannable fields *)
        Block_checks.check_mixed_block_scannable_size
          ~array_type:"int8#" (Obj.repr x) 0
      | Bytecode | Other _ -> ()
    end
  in
  List.iter check_one array_sizes_to_check

(* untagged ints *)
let check_intu ~(init : int#) ~element_size =
  let check_one n =
    let x = makearray_dynamic n init in
    assert
      ((element_size * n / bytes_per_word) = (Obj.size (Obj.repr x)));
    if n = 0 then
      Block_checks.check_empty_array_is_uniform
        ~array_type:"int#" (Obj.repr x)
    else begin
      let tag = Obj.tag (Obj.repr x) in
      match Sys.backend_type with
      | Native ->
        let expected_tag = untagged_int_array_tag in
        assert (tag = expected_tag);
        (* Check mixed block has zero scannable fields *)
        Block_checks.check_mixed_block_scannable_size
          ~array_type:"int#" (Obj.repr x) 0
      | Bytecode | Other _ -> ()
    end
  in
  List.iter check_one array_sizes_to_check

(* complex scannable products *)
type t_scan = #{ x : int; y : #(float * string); z: int option }

let check_scannable_product2 ~(init : #(int * t_scan * string * t_scan))
      ~element_size =
  let check_one n =
    let x = makearray_dynamic n init in
    assert ((element_size * n / bytes_per_word) = (Obj.size (Obj.repr x)));
    let tag = Obj.tag (Obj.repr x) in
    (* All unboxed product arrays use tag 0, which matches empty array tag *)
    assert (tag = unboxed_product_array_tag);
    (* Scannable product arrays are always uniform blocks, never mixed *)
    match Sys.backend_type with
    | Native ->
      let mixed_info = Obj.Uniform_or_mixed.of_block (Obj.repr x) in
      begin match Obj.Uniform_or_mixed.repr mixed_info with
      | Uniform -> ()  (* Scannable products are uniform blocks - expected *)
      | Mixed _ -> assert false  (* Should not be mixed *)
      end
    | Bytecode | Other _ -> ()
  in
  List.iter check_one array_sizes_to_check

(* simple ignorable products *)
let check_ignorable_product1 ~(init : #(int * float32_u * int * int64_u))
      ~element_size =
  let check_one n =
    let x = makearray_dynamic n init in
    assert ((element_size * n / bytes_per_word) = (Obj.size (Obj.repr x)));
    let tag = Obj.tag (Obj.repr x) in
    (* All unboxed product arrays use tag 0, which matches empty array tag *)
    assert (tag = unboxed_product_array_tag);
    if n = 0 then
      Block_checks.check_empty_array_is_uniform ~array_type:"ignorable_product1" (Obj.repr x)
    else begin
      (* Non-empty ignorable products are mixed blocks with no scannable fields *)
      match Sys.backend_type with
      | Native ->
        (* This product has mixed fields but is allocated as fully non-scannable *)
        Block_checks.check_mixed_block_scannable_size ~array_type:"ignorable_product1" (Obj.repr x) 0
      | Bytecode | Other _ -> ()
    end
  in
  List.iter check_one array_sizes_to_check

(* complex ignorable products *)
type t_ignore = #{ x : int; y : #(float# * int32_u); z: int32_u }

(* check lack of int16# packing in unboxed product arrays *)
let check_int16u_pair ~(init : #(int16# * int16#)) ~element_size =
  let check_one n =
    let x = makearray_dynamic n init in
    (* 2 because there are two components in the unboxed product *)
    match Sys.backend_type with
    | Native -> assert (n * 2 = (Obj.size (Obj.repr x)))
    | Bytecode | Other _ -> assert (n = Obj.size (Obj.repr x));
    let tag = Obj.tag (Obj.repr x) in
    (* All unboxed product arrays use tag 0, which matches empty array tag *)
    assert (tag = unboxed_product_array_tag);
    (* This product has no scannable fields (only check non-empty arrays) *)
    if n > 0
    then Block_checks.check_mixed_block_scannable_size
           ~array_type:"int16#_pair" (Obj.repr x) 0
  in
  List.iter check_one array_sizes_to_check

let int16u_pair_array_element_size =
  size_in_bytes ([||] : #(int * t_ignore * bool * t_ignore) array)
