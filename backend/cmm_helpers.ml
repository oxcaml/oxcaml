(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*             Xavier Leroy, projet Cristal, INRIA Rocquencourt           *)
(*                                                                        *)
(*   Copyright 1996 Institut National de Recherche en Informatique et     *)
(*     en Automatique.                                                    *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

[@@@ocaml.warning "+a-4-9-40-41-42-44-45"]

(* CR-soon xclerc for xclerc: try to add open!
   Int_replace_polymorphic_compare *)
module V = Backend_var
module VP = Backend_var.With_provenance
module P = Cmm_peephole_engine
open P.Syntax
open Cmm
open Arch

(* Tags for unboxed arrays using mixed block headers with scannable_prefix =
   0 *)
module Unboxed_or_untagged_array_tags = struct
  let _unboxed_product_array_tag = 0

  let unboxed_int64_array_tag = 1

  let unboxed_int32_array_zero_tag = 2

  let unboxed_int32_array_one_tag = 3

  let unboxed_float32_array_zero_tag = 4

  let unboxed_float32_array_one_tag = 5

  let unboxed_vec128_array_tag = 6

  let unboxed_vec256_array_tag = 7

  let unboxed_vec512_array_tag = 8

  let unboxed_nativeint_array_tag = 9

  let untagged_int_array_tag = 10

  let unboxed_mask_array_tag = 11

  (* int8 and int16 array tags are aligned such that the lowest bits contain the
     padding size. *)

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

  let untagged_int8_array_tag n =
    match n mod 8 with
    | 0 -> untagged_int8_array_zero_tag
    | r -> untagged_int8_array_one_tag - (r - 1)

  let untagged_int16_array_tag n =
    match n mod 4 with
    | 0 -> untagged_int16_array_zero_tag
    | r -> untagged_int16_array_one_tag - (r - 1)

  let unboxed_int32_array_tag n =
    match n mod 2 with
    | 0 -> unboxed_int32_array_zero_tag
    | _ -> unboxed_int32_array_one_tag

  let unboxed_float32_array_tag n =
    match n mod 2 with
    | 0 -> unboxed_float32_array_zero_tag
    | _ -> unboxed_float32_array_one_tag
end

(* The non-engine implementations of the helpers checked by [check_equal_*]
   below do not handle [Cphantom_let] or [Cname_for_debugger], whereas the
   [Cmm_peephole_engine] versions skip over such constructs, re-placing them
   around any rewritten result. In the presence of these constructs the results
   of the two implementations may therefore differ legitimately, in which case
   the engine's result is used without checking. *)
let check_equal_1 name f ~engine arg1 =
  let r = f arg1 in
  let r_engine = engine arg1 in
  if P.Cmm_comparator.equivalent r r_engine
  then r
  else if
    contains_debug_only_constructs r || contains_debug_only_constructs r_engine
  then r_engine
  else
    Misc.fatal_errorf "Mismatch on %s:@ %a@ vs@ %a" name Printcmm.expression r
      Printcmm.expression r_engine

let check_equal_3 name f ~engine arg1 arg2 arg3 =
  let r = f arg1 arg2 arg3 in
  let r_engine = engine arg1 arg2 arg3 in
  if P.Cmm_comparator.equivalent r r_engine
  then r
  else if
    contains_debug_only_constructs r || contains_debug_only_constructs r_engine
  then r_engine
  else
    Misc.fatal_errorf "Mismatch on %s:@ %a@ vs@ %a" name Printcmm.expression r
      Printcmm.expression r_engine

let check_equal_int_1 name f ~engine arg1 =
  let r : int = f arg1 in
  let r_engine = engine arg1 in
  if r = r_engine
  then r
  else if contains_debug_only_constructs arg1
  then r_engine
  else
    Misc.fatal_errorf "Mismatch on %s:@ %d@ vs@ %d@ Arg is %a" name r r_engine
      Printcmm.expression arg1

let arch_bits = Arch.size_int * 8

type arity =
  { function_kind : Lambda.function_kind;
    params_layout : Lambda.layout list;
    return_layout : Lambda.layout
  }

(* Local binding of complex expressions *)

(* Whether an expression can be duplicated instead of being bound to a variable.
   A [Cword_cast] generates at most a move between registers, so a cast of such
   an expression is one too. *)
let rec is_variable_or_constant = function
  | Cvar _ | Cconst_int _ | Cconst_natint _ | Cconst_tagged_int _
  | Cconst_symbol _ ->
    true
  | Cop (Cword_cast _, [arg], _) -> is_variable_or_constant arg
  | _ -> false

let bind name arg fn =
  if is_variable_or_constant arg
  then fn arg
  else
    let id = V.create_local name in
    Clet (VP.create id, arg, fn (Cvar id))

let bind_with_annotations name arg fn =
  if is_variable_or_constant arg
  then fn arg
  else
    let id = V.create_local name in
    let body, dbg, annots = fn (Cvar id) in
    Clet (VP.create id, arg, body), dbg, annots

let bind_list name args fn =
  let rec aux bound_args = function
    | [] -> fn bound_args
    | arg :: args ->
      bind name arg (fun bound_arg -> aux (bound_arg :: bound_args) args)
  in
  aux [] (List.rev args)

let caml_black = Nativeint.shift_left (Nativeint.of_int 3) 8

let caml_local = Nativeint.shift_left (Nativeint.of_int 3) 8

(* cf. runtime/caml/gc.h *)

(* Loads *)

let mk_load_immut memory_chunk =
  Cload { memory_chunk; mutability = Immutable; is_atomic = false }

let mk_load_mut memory_chunk =
  Cload { memory_chunk; mutability = Mutable; is_atomic = false }

let mk_load_atomic memory_chunk =
  Cload { memory_chunk; mutability = Mutable; is_atomic = true }

(* Block headers. Meaning of the tag field: see stdlib/obj.ml *)

let floatarray_tag dbg = Cconst_int (Obj.double_array_tag, dbg)

type t =
  | Regular_block
  (* Regular blocks, including closures (with unboxed fields). Closures do *not*
     need to be mixed block because they can make use of the startenv to skip
     the unboxed part of the environment. *)
  | Mixed_block of { scannable_prefix : int }
(* Mixed blocks, that need special header to specify the length of the scannable
   prefix. *)

module Mixed_block_support : sig
  val assert_mixed_block_support : unit -> unit

  val make_header : Nativeint.t -> scannable_prefix:int -> Nativeint.t

  (* The inverse of [make_header]. The scannable prefix is [None] if the header
     is not that of a mixed block. *)
  val split_header : Nativeint.t -> Nativeint.t * int option
end = struct
  (* CR mixed blocks v1: This "8" is duplicated in [typedecl.ml]. We should fix
     up this duplication when we make the "8" configurable. *)
  let required_reserved_header_bits = 8

  let required_addr_size_bits = 64

  (* Many of these checks are duplicated *)

  (* CR mixed blocks v1: This is also duplicated in [typedecl.ml]. *)
  (* Why 2? We'd subtract 1 if the mixed block encoding could use all 8 bits of
     the prefix. But the all-0 prefix means "not a mixed block", so we can't use
     the all-0 pattern, and we must subtract 2 instead. *)
  let max_scannable_prefix = (1 lsl required_reserved_header_bits) - 2

  let max_header =
    (1 lsl (required_addr_size_bits - required_reserved_header_bits)) - 1
    |> Nativeint.of_int

  let assert_mixed_block_support =
    lazy
      (if not Config.native_compiler
       then Misc.fatal_error "Mixed blocks are only supported in native code";
       let reserved_header_bits = Config.reserved_header_bits in
       let addr_size_bits = Arch.size_addr * 8 in
       match
         ( reserved_header_bits = required_reserved_header_bits,
           addr_size_bits = required_addr_size_bits )
       with
       | true, true -> ()
       | false, true ->
         Misc.fatal_errorf
           "Need %d reserved header bits for mixed blocks; got %d"
           required_reserved_header_bits reserved_header_bits
       | _, false ->
         Misc.fatal_errorf
           "Mixed blocks only supported on %d bit platforms; got %d"
           required_addr_size_bits addr_size_bits)

  let assert_mixed_block_support () = Lazy.force assert_mixed_block_support

  let make_header header ~scannable_prefix =
    assert_mixed_block_support ();
    if scannable_prefix > max_scannable_prefix
    then
      Misc.fatal_errorf "Scannable prefix too big (%d > %d)" scannable_prefix
        max_scannable_prefix;
    (* This means we crash the compiler if someone tries to write a mixed record
       with too many fields, but you effectively can't: you'd need something
       like 2^46 fields. *)
    if header > max_header
    then
      Misc.fatal_errorf
        "Header too big for the mixed block encoding to be added (%nd > %nd)"
        header max_header;
    Nativeint.add
      (Nativeint.shift_left
         (Nativeint.of_int (scannable_prefix + 1))
         (required_addr_size_bits - required_reserved_header_bits))
      header

  let split_header header =
    if Config.reserved_header_bits <> required_reserved_header_bits
    then header, None
    else
      let scannable_prefix_plus_one =
        Nativeint.shift_right_logical header
          (required_addr_size_bits - required_reserved_header_bits)
        |> Nativeint.to_int
      in
      ( Nativeint.logand header max_header,
        if scannable_prefix_plus_one > 0
        then Some (scannable_prefix_plus_one - 1)
        else None )
end

(* CR mshinwell: update to use NOT_MARKABLE terminology *)
let block_header ?(block_kind = Regular_block) tag sz =
  let hdr =
    Nativeint.add
      (Nativeint.shift_left (Nativeint.of_int sz) 10)
      (Nativeint.of_int tag)
  in
  match block_kind with
  | Regular_block -> hdr
  | Mixed_block { scannable_prefix } ->
    Mixed_block_support.make_header hdr ~scannable_prefix

type decoded_block_header =
  { tag : int;
    wosize : int;
    scannable_prefix : int option
  }

let decode_block_header header =
  let header, scannable_prefix = Mixed_block_support.split_header header in
  { tag = Nativeint.to_int (Nativeint.logand header 0xffn);
    wosize = Nativeint.to_int (Nativeint.shift_right_logical header 10);
    scannable_prefix
  }

(* Static data corresponding to "value"s must be marked black in case we are in
   no-naked-pointers mode. See [caml_darken] and the code below that emits
   structured constants and static module definitions. *)
let black_block_header tag sz = Nativeint.logor (block_header tag sz) caml_black

(* Generic mixed block header creation *)
let mixed_block_header tag sz ~scannable_prefix_len ~color =
  let header =
    block_header tag sz
      ~block_kind:(Mixed_block { scannable_prefix = scannable_prefix_len })
  in
  Nativeint.logor header color

let black_mixed_block_header tag sz ~scannable_prefix_len =
  mixed_block_header tag sz ~scannable_prefix_len ~color:caml_black

let local_block_header ?block_kind tag sz =
  Nativeint.logor (block_header ?block_kind tag sz) caml_local

let white_closure_header sz = block_header Obj.closure_tag sz

let black_closure_header sz = black_block_header Obj.closure_tag sz

let local_closure_header sz = local_block_header Obj.closure_tag sz

let infix_header ofs = block_header Obj.infix_tag ofs

let boxedfloat32_header = block_header Obj.custom_tag 2

let boxedfloat32_local_header = local_block_header Obj.custom_tag 2

let float_header = block_header Obj.double_tag (size_float / size_addr)

let float_local_header =
  local_block_header Obj.double_tag (size_float / size_addr)

let boxedvec128_header =
  block_header 0 (size_vec128 / size_addr)
    ~block_kind:(Mixed_block { scannable_prefix = 0 })

let boxedvec256_header =
  block_header 0 (size_vec256 / size_addr)
    ~block_kind:(Mixed_block { scannable_prefix = 0 })

let boxedvec512_header =
  block_header 0 (size_vec512 / size_addr)
    ~block_kind:(Mixed_block { scannable_prefix = 0 })

let boxedmask_header =
  block_header 0 1 ~block_kind:(Mixed_block { scannable_prefix = 0 })

let boxedvec128_local_header =
  local_block_header 0 (size_vec128 / size_addr)
    ~block_kind:(Mixed_block { scannable_prefix = 0 })

let boxedvec256_local_header =
  local_block_header 0 (size_vec256 / size_addr)
    ~block_kind:(Mixed_block { scannable_prefix = 0 })

let boxedvec512_local_header =
  local_block_header 0 (size_vec512 / size_addr)
    ~block_kind:(Mixed_block { scannable_prefix = 0 })

let boxedmask_local_header =
  local_block_header 0 1 ~block_kind:(Mixed_block { scannable_prefix = 0 })

let floatarray_header len =
  (* Zero-sized float arrays have tag zero for consistency with
     [caml_alloc_float_array]. *)
  assert (len >= 0);
  if len = 0
  then block_header 0 0
  else block_header Obj.double_array_tag (len * size_float / size_addr)

let string_header len =
  block_header Obj.string_tag ((len + size_addr) / size_addr)

let boxedint32_header = block_header Obj.custom_tag 2

let boxedint64_header = block_header Obj.custom_tag (1 + (8 / size_addr))

let boxedintnat_header = block_header Obj.custom_tag 2

let boxedint32_local_header = local_block_header Obj.custom_tag 2

let boxedint64_local_header =
  local_block_header Obj.custom_tag (1 + (8 / size_addr))

let boxedintnat_local_header = local_block_header Obj.custom_tag 2

let black_custom_header ~size = black_block_header Obj.custom_tag size

let caml_float32_ops = "caml_float32_ops"

let caml_nativeint_ops = "caml_nativeint_ops"

let caml_int32_ops = "caml_int32_ops"

let caml_int64_ops = "caml_int64_ops"

let pos_arity_in_closinfo = (8 * size_addr) - 8
(* arity = the top 8 bits of the closinfo word *)

let pack_closure_info ~arity ~startenv ~is_last =
  assert (-128 <= arity && arity <= 127);
  assert (0 <= startenv && startenv < 1 lsl (pos_arity_in_closinfo - 2));
  Nativeint.(
    add
      (shift_left (of_int arity) pos_arity_in_closinfo)
      (add
         (shift_left
            (Bool.to_int is_last |> Nativeint.of_int)
            (pos_arity_in_closinfo - 1))
         (add (shift_left (of_int startenv) 1) 1n)))

let closure_info' ~arity ~startenv ~is_last =
  let arity =
    match arity with
    | Lambda.Tupled, l -> -List.length l
    | Lambda.Curried _, l -> List.length l
  in
  pack_closure_info ~arity ~startenv ~is_last

let closure_info ~(arity : arity) ~startenv ~is_last =
  closure_info'
    ~arity:(arity.function_kind, arity.params_layout)
    ~startenv ~is_last

let alloc_boxedfloat32_header (mode : Cmm.Alloc_mode.t) dbg =
  match mode with
  | Heap -> Cconst_natint (boxedfloat32_header, dbg)
  | Local -> Cconst_natint (boxedfloat32_local_header, dbg)

let alloc_float_header (mode : Cmm.Alloc_mode.t) dbg =
  match mode with
  | Heap -> Cconst_natint (float_header, dbg)
  | Local -> Cconst_natint (float_local_header, dbg)

let alloc_boxedvec128_header (mode : Cmm.Alloc_mode.t) dbg =
  match mode with
  | Heap -> Cconst_natint (boxedvec128_header, dbg)
  | Local -> Cconst_natint (boxedvec128_local_header, dbg)

let alloc_boxedvec256_header (mode : Cmm.Alloc_mode.t) dbg =
  match mode with
  | Heap -> Cconst_natint (boxedvec256_header, dbg)
  | Local -> Cconst_natint (boxedvec256_local_header, dbg)

let alloc_boxedvec512_header (mode : Cmm.Alloc_mode.t) dbg =
  match mode with
  | Heap -> Cconst_natint (boxedvec512_header, dbg)
  | Local -> Cconst_natint (boxedvec512_local_header, dbg)

let alloc_boxedmask_header (mode : Cmm.Alloc_mode.t) dbg =
  match mode with
  | Heap -> Cconst_natint (boxedmask_header, dbg)
  | Local -> Cconst_natint (boxedmask_local_header, dbg)

let alloc_floatarray_header len dbg = Cconst_natint (floatarray_header len, dbg)

let alloc_closure_header ~(mode : Cmm.Alloc_mode.t) sz dbg =
  match mode with
  | Heap -> Cconst_natint (white_closure_header sz, dbg)
  | Local -> Cconst_natint (local_closure_header sz, dbg)

let alloc_infix_header ofs dbg = Cconst_natint (infix_header ofs, dbg)

let alloc_boxedint32_header (mode : Cmm.Alloc_mode.t) dbg =
  match mode with
  | Heap -> Cconst_natint (boxedint32_header, dbg)
  | Local -> Cconst_natint (boxedint32_local_header, dbg)

let alloc_boxedint64_header (mode : Cmm.Alloc_mode.t) dbg =
  match mode with
  | Heap -> Cconst_natint (boxedint64_header, dbg)
  | Local -> Cconst_natint (boxedint64_local_header, dbg)

let alloc_boxedintnat_header (mode : Cmm.Alloc_mode.t) dbg =
  match mode with
  | Heap -> Cconst_natint (boxedintnat_header, dbg)
  | Local -> Cconst_natint (boxedintnat_local_header, dbg)

(* Integers *)

let int_const dbg n = Cconst_tagged_int (n, dbg)

let natint_const_untagged dbg n =
  if n > Nativeint.of_int max_int || n < Nativeint.of_int min_int
  then Cconst_natint (n, dbg)
  else Cconst_int (Nativeint.to_int n, dbg)

let cint_const n = Cint (encode_tagged_int n)

let add_no_overflow n x c dbg =
  let d = n + x in
  if d = 0 then c else Cop (Caddi, [c; Cconst_int (d, dbg)], dbg)

let is_defined_shift n = 0 <= n && n < arch_bits

let is_defined_shift' n env = is_defined_shift env#.n

(** returns true only if [e + n] is definitely the same as [e | n] *)
let[@inline] can_interchange_add_with_or e n =
  match e with
  | Cop (Clsl, [_; Cconst_int (x, _)], _) -> is_defined_shift x && n asr x = 0
  | _ -> false

let[@inline] prefer_add = function
  | Cop (Cor, [e; (Cconst_int (n, _) as n')], dbg)
    when can_interchange_add_with_or e n ->
    Cop (Caddi, [e; n'], dbg)
  | e -> e

let[@inline] prefer_or = function
  | Cop (Caddi, [e; (Cconst_int (n, _) as n')], dbg)
    when can_interchange_add_with_or e n ->
    Cop (Cor, [e; n'], dbg)
  | e -> e

let rec map_tail1 e ~f =
  match e with
  | Clet (id, exp, body) -> Clet (id, exp, map_tail1 body ~f)
  | Cphantom_let (id, exp, body) -> Cphantom_let (id, exp, map_tail1 body ~f)
  | Cname_for_debugger (var, body) -> Cname_for_debugger (var, map_tail1 body ~f)
  | Csequence (e1, e2) -> Csequence (e1, map_tail1 e2 ~f)
  | Cconst_int _ | Cconst_natint _ | Cconst_tagged_int _ | Cconst_float32 _
  | Cconst_float _ | Cconst_vec128 _ | Cconst_vec256 _ | Cconst_vec512 _
  | Cconst_mask _ | Cconst_symbol _ | Cvar _ | Ctuple _ | Cop _ | Cifthenelse _
  | Cexit _ | Ccatch _ | Cswitch _ | Cinvalid _ ->
    f e

let map_tail2 x y ~f = map_tail1 y ~f:(fun y -> map_tail1 x ~f:(fun x -> f x y))

(* Casts between the types of words: see [Cmm.Cword_cast]. They are placed in
   tail position, where the helpers below look for the expressions they
   simplify. *)

let as_naked_int ~dbg arg =
  map_tail1 arg ~f:(function
    | Cconst_tagged_int (n, _) ->
      natint_const_untagged dbg (encode_tagged_int n)
    | Cop
        (Cword_cast (Val _ | Out_of_heap_data_pointer | Code_pointer), [arg], _)
      ->
      (* Only a [Naked_int] can be cast to these types. *)
      arg
    | ( Cconst_int _ | Cconst_natint _
      | Cop
          ( ( Cword_cast Naked_int
            | Caddi | Csubi | Cmuli | Cmulhi _ | Cdivi _ | Cmodi _ | Cand | Cor
            | Cxor | Cnot | Clsl | Clsr | Casr | Cclz | Cctz | Cpopcnt
            | Cbswap _ | Ccmpi _ ),
            _,
            _ ) ) as arg ->
      (* The result of integer arithmetic is a [Naked_int] already. A cast would
         hide it from the helpers that simplify arithmetic. *)
      arg
    | arg -> Cop (Cword_cast Naked_int, [arg], dbg))

(* An even constant is not a tagged integer, but unreachable code can cast one
   to a tagged integer: for example the sum of a tagged integer and a null
   pointer, in the arm of a match that is only taken if neither is null. Such a
   constant is cast like any other expression. *)
let naked_int_as_val ~dbg cls arg =
  if not (Scannable.Class.is_gc_ignorable cls)
  then
    Misc.fatal_errorf
      "Cmm_helpers.naked_int_as_val: no cast gives a value of the class %a, \
       which may be a heap block"
      Scannable.Class.print cls;
  map_tail1 arg ~f:(fun arg ->
      match arg with
      | Cconst_int (n, _) when Scannable.Class.is_tagged_int cls && n land 1 = 1
        ->
        Cconst_tagged_int (n asr 1, dbg)
      | Cconst_natint (n, _)
        when Scannable.Class.is_tagged_int cls
             && Nativeint.equal (Nativeint.logand n 1n) 1n ->
        Cconst_tagged_int (Nativeint.to_int (Nativeint.shift_right n 1), dbg)
      | _ -> Cop (Cword_cast (Val cls), [arg], dbg))

let naked_int_as_tagged_int ~dbg arg =
  naked_int_as_val ~dbg tagged_int_class arg

let naked_int_as_out_of_heap_data_pointer ~dbg arg =
  map_tail1 arg ~f:(fun arg ->
      Cop (Cword_cast Out_of_heap_data_pointer, [arg], dbg))

let[@inline] is_constant = function
  | Cconst_int _ | Cconst_natint _ -> true
  | _ -> false

let rec add_const c n dbg =
  let c = prefer_add c in
  if n = 0
  then c
  else
    map_tail1 c ~f:(fun c ->
        match prefer_add c with
        | Cconst_int (x, _) when Misc.no_overflow_add x n ->
          Cconst_int (x + n, dbg)
        | Cop (Caddi, [Cconst_int (x, _); c], _) when Misc.no_overflow_add n x
          ->
          add_no_overflow n x c dbg
        | Cop (Caddi, [c; Cconst_int (x, _)], _) when Misc.no_overflow_add n x
          ->
          add_no_overflow n x c dbg
        | Cop (Csubi, [Cconst_int (x, _); c], _) when Misc.no_overflow_add n x
          ->
          Cop (Csubi, [Cconst_int (n + x, dbg); c], dbg)
        | Cop (Csubi, [c; Cconst_int (x, _)], _) when Misc.no_overflow_sub n x
          ->
          add_const c (n - x) dbg
        | c -> Cop (Caddi, [c; Cconst_int (n, dbg)], dbg))

let rec add_const' arg const dbg =
  let open P.Default_variables in
  map_tail1 arg ~f:(fun arg ->
      let res = Cop (Caddi, [prefer_add arg; Cconst_int (const, dbg)], dbg) in
      let x = P.create_var Int "x" in
      P.run res
        [ (Binop (Add, Any c, Const_int_fixed 0) => fun env -> env#.c);
          ( Guarded
              { pat = Binop (Add, Const_int x, Const_int n);
                guard = (fun env -> Misc.no_overflow_add env#.n env#.x)
              }
          => fun env -> Cconst_int (env#.x + env#.n, dbg) );
          ( Guarded
              { pat = Binop (Add, Binop (Add, Const_int x, Any c), Const_int n);
                guard = (fun env -> Misc.no_overflow_add env#.n env#.x)
              }
          => fun env -> add_no_overflow env#.n env#.x env#.c dbg );
          ( Guarded
              { pat = Binop (Add, Binop (Add, Any c, Const_int x), Const_int n);
                guard = (fun env -> Misc.no_overflow_add env#.n env#.x)
              }
          => fun env -> add_no_overflow env#.n env#.x env#.c dbg );
          ( Guarded
              { pat = Binop (Add, Binop (Sub, Const_int x, Any c), Const_int n);
                guard = (fun env -> Misc.no_overflow_add env#.n env#.x)
              }
          => fun env ->
            Cop (Csubi, [Cconst_int (env#.n + env#.x, dbg); env#.c], dbg) );
          ( Guarded
              { pat = Binop (Add, Binop (Sub, Any c, Const_int x), Const_int n);
                guard = (fun env -> Misc.no_overflow_sub env#.n env#.x)
              }
          => fun env -> add_const' env#.c (env#.n - env#.x) dbg ) ])

let add_const = check_equal_3 "add_const" add_const ~engine:add_const'

let incr_int c dbg = add_const c 1 dbg

let decr_int c dbg = add_const c (-1) dbg

let rec add_int c1 c2 dbg =
  map_tail2 c1 c2 ~f:(fun c1 c2 ->
      match prefer_add c1, prefer_add c2 with
      | Cconst_int (n, _), c | c, Cconst_int (n, _) -> add_const c n dbg
      | Cop (Caddi, [c1; Cconst_int (n1, _)], _), c2 ->
        add_const (add_int c1 c2 dbg) n1 dbg
      | c1, Cop (Caddi, [c2; Cconst_int (n2, _)], _) ->
        add_const (add_int c1 c2 dbg) n2 dbg
      | c1, c2 -> Cop (Caddi, [c1; c2], dbg))

let rec add_int' arg1 arg2 dbg =
  let open P.Default_variables in
  map_tail2 arg1 arg2 ~f:(fun arg1 arg2 ->
      let res = Cop (Caddi, [prefer_add arg1; prefer_add arg2], dbg) in
      P.run res
        [ ( Binop (Add, Const_int n, Any c) => fun env ->
            add_const env#.c env#.n dbg );
          ( Binop (Add, Any c, Const_int n) => fun env ->
            add_const env#.c env#.n dbg );
          ( Binop (Add, Binop (Add, Any c1, Const_int n1), Any c2) => fun env ->
            add_const (add_int' env#.c1 env#.c2 dbg) env#.n1 dbg );
          ( Binop (Add, Any c1, Binop (Add, Any c2, Const_int n2)) => fun env ->
            add_const (add_int' env#.c1 env#.c2 dbg) env#.n2 dbg ) ])

let add_int = check_equal_3 "add_int" add_int ~engine:add_int'

let rec sub_int c1 c2 dbg =
  map_tail2 c1 c2 ~f:(fun c1 c2 ->
      match prefer_add c1, prefer_add c2 with
      | c1, Cconst_int (n2, _) when n2 <> min_int -> add_const c1 (-n2) dbg
      | c1, Cop (Caddi, [c2; Cconst_int (n2, _)], _) when n2 <> min_int ->
        add_const (sub_int c1 c2 dbg) (-n2) dbg
      | Cop (Caddi, [c1; Cconst_int (n1, _)], _), c2 ->
        add_const (sub_int c1 c2 dbg) n1 dbg
      | c1, c2 -> Cop (Csubi, [c1; c2], dbg))

let rec sub_int' arg1 arg2 dbg =
  let open P.Default_variables in
  map_tail2 arg1 arg2 ~f:(fun arg1 arg2 ->
      let res = Cop (Csubi, [prefer_add arg1; prefer_add arg2], dbg) in
      P.run res
        [ ( Guarded
              { pat = Binop (Sub, Any c1, Const_int n2);
                guard = (fun env -> env#.n2 <> min_int)
              }
          => fun env -> add_const env#.c1 (-env#.n2) dbg );
          ( Guarded
              { pat = Binop (Sub, Any c1, Binop (Add, Any c2, Const_int n2));
                guard = (fun env -> env#.n2 <> min_int)
              }
          => fun env -> add_const (sub_int' env#.c1 env#.c2 dbg) (-env#.n2) dbg
          );
          ( Binop (Sub, Binop (Add, Any c1, Const_int n1), Any c2) => fun env ->
            add_const (sub_int' env#.c1 env#.c2 dbg) env#.n1 dbg ) ])

let sub_int = check_equal_3 "sub_int" sub_int ~engine:sub_int'

let add_int_addr c1 c2 dbg = Cop (Cadda, [c1; c2], dbg)

let add_int_ptr ~ptr_out_of_heap c1 c2 dbg =
  (* It seems unlikely that the more complicated optimizations done for
     [add_int] will apply in the [add_int_addr] case.

     For out-of-heap accesses, we use [add_int], thus allowing more CSE. The
     pointer may be a naked integer. *)
  if ptr_out_of_heap
  then
    naked_int_as_out_of_heap_data_pointer ~dbg
      (add_int (as_naked_int ~dbg c1) c2 dbg)
  else
    match c1, c2 with
    | Cconst_int (0, _), c | c, Cconst_int (0, _) -> c
    | Cconst_natint (0n, _), c | c, Cconst_natint (0n, _) -> c
    | _, _ -> add_int_addr c1 c2 dbg

let neg_int c dbg = sub_int (Cconst_int (0, dbg)) c dbg

(** This function conservatively approximates the number of significant bits in
    its signed argument. That is, it computes the number of bits required to
    represent the absolute value of its argument. *)
let rec max_signed_bit_length e =
  match prefer_or e with
  | Cop ((Ccmpi _ | Ccmpf _), _, _) ->
    (* integer/float comparisons return either [1] or [0]. *)
    1
  | Cop (Cand, [_; Cconst_int (n, _)], _) when n > 0 -> 1 + Misc.log2 n
  | Cop (Clsl, [c; Cconst_int (n, _)], _) when is_defined_shift n ->
    Int.min arch_bits (max_signed_bit_length c + n)
  | Cop (Casr, [c; Cconst_int (n, _)], _) when is_defined_shift n ->
    Int.max 0 (max_signed_bit_length c - n)
  | Cop (Clsr, [c; Cconst_int (n, _)], _) when is_defined_shift n ->
    if n = 0 then max_signed_bit_length c else arch_bits - n
  | Cop ((Cand | Cor | Cxor), [x; y], _) ->
    Int.max (max_signed_bit_length x) (max_signed_bit_length y)
  | Cop (Cload { memory_chunk; _ }, _, _) -> loaded_bit_length memory_chunk
  | _ -> arch_bits

(* The number of significant bits of a value loaded from memory, per
   [max_signed_bit_length]. *)
and loaded_bit_length (memory_chunk : Cmm.memory_chunk) =
  match memory_chunk with
  | Byte_unsigned | Byte_signed -> 8
  | Sixteen_unsigned | Sixteen_signed -> 16
  | Thirtytwo_unsigned | Thirtytwo_signed -> 32
  | Word_int | Word_static_block | Word_code_pointer
  | Word_out_of_heap_data_pointer | Word_mask | Word_val | Single _ | Double
  | Onetwentyeight_unaligned | Onetwentyeight_aligned | Twofiftysix_unaligned
  | Twofiftysix_aligned | Fivetwelve_unaligned | Fivetwelve_aligned ->
    arch_bits

let rec max_signed_bit_length' e =
  let open P.Default_variables in
  P.run_default
    ~default:(function
      | Cop (Cload { memory_chunk; _ }, _, _) -> loaded_bit_length memory_chunk
      | _ -> arch_bits)
    (prefer_or e)
    [ (Binop (Comparison, Any c1, Any c2) => fun _env -> 1);
      ( Guarded
          { pat = Binop (And, Any c, Const_int n);
            guard = (fun env -> env#.n > 0)
          }
      => fun env -> 1 + Misc.log2 env#.n );
      ( Guarded
          { pat = Binop (Lsl, Any c, Const_int n); guard = is_defined_shift' n }
      => fun env -> Int.min arch_bits (max_signed_bit_length' env#.c + env#.n)
      );
      ( Guarded
          { pat = Binop (Asr, Any c, Const_int n); guard = is_defined_shift' n }
      => fun env -> Int.max 0 (max_signed_bit_length' env#.c - env#.n) );
      ( Guarded
          { pat = Binop (Lsr, Any c, Const_int n); guard = is_defined_shift' n }
      => fun env ->
        if env#.n = 0 then max_signed_bit_length' env#.c else arch_bits - env#.n
      );
      ( Binop (Bitwise_op, Any c1, Any c2) => fun env ->
        Int.max
          (max_signed_bit_length' env#.c1)
          (max_signed_bit_length' env#.c2) ) ]

let max_signed_bit_length =
  check_equal_int_1 "max_signed_bit_length" max_signed_bit_length
    ~engine:max_signed_bit_length'

let rec ignore_low_bit_int = function
  | Cop
      ( Caddi,
        [(Cop (Clsl, [_; Cconst_int (n, _)], _) as c); Cconst_int (1, _)],
        _ )
    when n > 0 && is_defined_shift n ->
    ignore_low_bit_int c
  | Cop (Cor, [c; Cconst_int (1, _)], _) -> ignore_low_bit_int c
  | Cop (Clsl, [Cop (Clsr, [c; Cconst_int (1, _)], _); Cconst_int (1, _)], _) ->
    ignore_low_bit_int c
  | Cop (Clsl, [Cop (Casr, [c; Cconst_int (1, _)], _); Cconst_int (1, _)], _) ->
    ignore_low_bit_int c
  | c -> c

let rec ignore_low_bit_int' arg =
  let open P.Default_variables in
  P.run arg
    [ ( Guarded
          { pat =
              Binop
                ( Add,
                  As (c, Binop (Lsl, Any c1, Const_int n)),
                  Const_int_fixed 1 );
            guard = (fun env -> env#.n > 0 && is_defined_shift env#.n)
          }
      => fun env -> ignore_low_bit_int' env#.c );
      ( Binop (Or, Any c, Const_int_fixed 1) => fun env ->
        ignore_low_bit_int' env#.c );
      ( Binop (Lsl, Binop (Lsr, Any c, Const_int_fixed 1), Const_int_fixed 1)
      => fun env -> ignore_low_bit_int' env#.c );
      ( Binop (Lsl, Binop (Asr, Any c, Const_int_fixed 1), Const_int_fixed 1)
      => fun env -> ignore_low_bit_int' env#.c ) ]

let ignore_low_bit_int =
  check_equal_1 "ignore_low_bit_int" ignore_low_bit_int
    ~engine:ignore_low_bit_int'

let[@inline] get_const = function
  | Cconst_int (i, _) -> Some (Nativeint.of_int i)
  | Cconst_natint (i, _) -> Some i
  | _ -> None

let[@inline] const_exn = function
  | Cconst_int (i, _) -> Nativeint.of_int i
  | Cconst_natint (i, _) -> i
  | _ -> Misc.fatal_error "const_exn: not a constant"

let replace x ~with_ =
  match x with
  | Ctuple [] -> with_
  | inner ->
    if is_variable_or_constant inner then with_ else Csequence (inner, with_)

let rec not_int arg dbg =
  map_tail1 arg ~f:(fun arg ->
      match get_const arg with
      | Some n -> natint_const_untagged dbg (Nativeint.lognot n)
      | None -> (
        match arg with
        | Cop (Cnot, [x], _) -> x
        | Cop (Cxor, [x; y], _) ->
          if is_constant x
          then xor_int y (not_int x dbg) dbg
          else xor_int x (not_int y dbg) dbg
        | _ -> Cop (Cnot, [arg], dbg)))

and xor_const e n dbg =
  match n with
  | 0n -> e
  | -1n -> not_int e dbg
  | n ->
    map_tail1 e ~f:(fun e ->
        match get_const e with
        | Some e -> natint_const_untagged dbg (Nativeint.logxor e n)
        | None -> (
          let[@local] default () =
            (* prefer putting constants on the right *)
            Cop (Cxor, [e; natint_const_untagged dbg n], dbg)
          in
          match e with
          | Cop (Cxor, [x; y], _) -> (
            match get_const y with
            | None -> default ()
            | Some y -> xor_const x (Nativeint.logxor y n) dbg)
          | Cop (Cnot, [x], _) -> xor_const x (Nativeint.lognot n) dbg
          | _ -> default ()))

and xor_int c1 c2 dbg =
  map_tail2 c1 c2 ~f:(fun c1 c2 ->
      match get_const c1, get_const c2 with
      | Some c1, Some c2 -> natint_const_untagged dbg (Nativeint.logxor c1 c2)
      | None, Some c2 -> xor_const c1 c2 dbg
      | Some c1, None -> xor_const c2 c1 dbg
      | None, None -> Cop (Cxor, [c1; c2], dbg))

let rec or_const e n dbg =
  match n with
  | 0n -> e
  | -1n -> replace e ~with_:(Cconst_int (-1, dbg))
  | n ->
    map_tail1 e ~f:(fun e ->
        let[@local] default () =
          let e =
            if Nativeint.logand n 1n = 1n then ignore_low_bit_int e else e
          in
          (* prefer putting constants on the right *)
          Cop (Cor, [e; natint_const_untagged dbg n], dbg)
        in
        match get_const e with
        | Some e -> natint_const_untagged dbg (Nativeint.logor e n)
        | None -> (
          match e with
          | Cop (Cor, [x; y], _) -> (
            match get_const y with
            | None -> default ()
            | Some y -> or_const x (Nativeint.logor y n) dbg)
          | _ -> default ()))

let or_int c1 c2 dbg =
  map_tail2 c1 c2 ~f:(fun c1 c2 ->
      match get_const c1, get_const c2 with
      | Some c1, Some c2 -> natint_const_untagged dbg (Nativeint.logor c1 c2)
      | None, Some c2 -> or_const c1 c2 dbg
      | Some c1, None -> or_const c2 c1 dbg
      | None, None -> Cop (Cor, [c1; c2], dbg))

let rec lsr_int c1 c2 dbg =
  map_tail2 c1 c2 ~f:(fun c1 c2 ->
      match c1, c2 with
      | c1, Cconst_int (0, _) -> c1
      | c1, Cconst_int (n, _) when is_defined_shift n -> (
        let c1 = ignore_low_bit_int c1 in
        match get_const c1 with
        | Some x ->
          natint_const_untagged dbg (Nativeint.shift_right_logical x n)
        | None -> (
          match prefer_or c1 with
          | Cop (Clsr, [inner; Cconst_int (n', _)], _) when is_defined_shift n'
            ->
            if is_defined_shift (n + n')
            then lsr_const inner (n + n') dbg
            else replace inner ~with_:(Cconst_int (0, dbg))
          | Cop ((Cor | Cxor), [x; ((Cconst_int _ | Cconst_natint _) as y)], _)
            when Nativeint.shift_right_logical (const_exn y) n = 0n ->
            lsr_int x c2 dbg
          | Cop (Cand, [x; ((Cconst_int _ | Cconst_natint _) as y)], _)
            when Nativeint.shift_right (const_exn y) n = 0n ->
            replace x ~with_:(Cconst_int (0, dbg))
          | _ -> Cop (Clsr, [c1; c2], dbg)))
      | Cop (Clsr, [x; (Cconst_int (n', _) as y)], dbg'), c2
        when is_defined_shift n' ->
        (* prefer putting the constant shift on the outside to help enable
           further peephole optimizations *)
        Cop (Clsr, [Cop (Clsr, [x; c2], dbg); y], dbg')
      | c1, c2 -> Cop (Clsr, [c1; c2], dbg))

and asr_int c1 c2 dbg =
  map_tail2 c1 c2 ~f:(fun c1 c2 ->
      match c1, c2 with
      | c1, Cconst_int (0, _) -> c1
      | c1, Cconst_int (n, _) when is_defined_shift n -> (
        let c1 = ignore_low_bit_int c1 in
        match get_const c1 with
        | Some x -> natint_const_untagged dbg (Nativeint.shift_right x n)
        | None -> (
          match prefer_or c1 with
          | Cop (Casr, [inner; Cconst_int (n', _)], _) when is_defined_shift n'
            ->
            (* saturating add, since the sign bit extends to the left. This is
               different from the logical shifts because arithmetic shifting
               [arch_bits] times or more is the same as shifting [arch_bits - 1]
               times *)
            asr_const inner (Int.min (n + n') (arch_bits - 1)) dbg
          | Cop (Clsr, [_; Cconst_int (n', _)], _)
            when n' > 0 && is_defined_shift n' ->
            (* If the argument is guaranteed non-negative, then we know the sign
               bit is 0 and we can weaken this operation to a logical shift *)
            lsr_const c1 n dbg
          | Cop (Clsl, [c; Cconst_int (x, _)], _)
            when is_defined_shift x && max_signed_bit_length c + x < arch_bits
            ->
            (* some operations always return small enough integers that it is
               safe and correct to combine [asr (lsl x y) z] into [asr x (z -
               y)]. *)
            if x > n then lsl_const c (x - n) dbg else asr_const c (n - x) dbg
          | Cop ((Cor | Cxor), [x; ((Cconst_int _ | Cconst_natint _) as y)], _)
            when Nativeint.shift_right (const_exn y) n = 0n ->
            asr_int x c2 dbg
          | Cop (Cor, [x; ((Cconst_int _ | Cconst_natint _) as y)], _)
            when Nativeint.shift_right (const_exn y) n = -1n ->
            replace x ~with_:(Cconst_int (-1, dbg))
          | Cop (Cand, [x; ((Cconst_int _ | Cconst_natint _) as y)], _)
            when Nativeint.shift_right (const_exn y) n = -1n ->
            asr_int x c2 dbg
          | Cop (Cand, [x; ((Cconst_int _ | Cconst_natint _) as y)], _)
            when Nativeint.shift_right (const_exn y) n = 0n ->
            replace x ~with_:(Cconst_int (0, dbg))
          | _ -> Cop (Casr, [c1; c2], dbg)))
      | Cop (Casr, [x; (Cconst_int (n', _) as y)], z), c2
        when is_defined_shift n' ->
        (* prefer putting the constant shift on the outside to help enable
           further peephole optimizations *)
        Cop (Casr, [Cop (Casr, [x; c2], dbg); y], z)
      | _ -> Cop (Casr, [c1; c2], dbg))

and lsl_int c1 c2 dbg =
  map_tail2 c1 c2 ~f:(fun c1 c2 ->
      match c1, c2 with
      | c1, Cconst_int (0, _) -> c1
      | c1, Cconst_int (n, _) when is_defined_shift n -> (
        match get_const c1 with
        | Some c1 -> natint_const_untagged dbg (Nativeint.shift_left c1 n)
        | None -> (
          match c1 with
          | Cop (Clsl, [inner; Cconst_int (n', _)], dbg)
            when is_defined_shift n' ->
            if is_defined_shift (n + n')
            then lsl_const inner (n + n') dbg
            else replace inner ~with_:(Cconst_int (0, dbg))
          | Cop (Caddi, [c1; Cconst_int (offset, _)], _)
            when Misc.no_overflow_lsl offset n ->
            add_const (lsl_int c1 c2 dbg) (offset lsl n) dbg
          | Cop ((Cor | Cxor), [x; ((Cconst_int _ | Cconst_natint _) as y)], _)
            when Nativeint.shift_left (const_exn y) n = 0n ->
            lsl_int x c2 dbg
          | Cop (Cand, [x; ((Cconst_int _ | Cconst_natint _) as y)], _)
            when Nativeint.shift_left (const_exn y) n = 0n ->
            replace x ~with_:(Cconst_int (0, dbg))
          | c1 -> Cop (Clsl, [c1; c2], dbg)))
      | Cop (Clsl, [x; (Cconst_int (n', _) as y)], dbg'), c2
        when is_defined_shift n' ->
        (* prefer putting the constant shift on the outside to help enable
           further peephole optimizations *)
        Cop (Clsl, [Cop (Clsl, [x; c2], dbg); y], dbg')
      | _, _ -> Cop (Clsl, [c1; c2], dbg))

and lsl_const c n dbg = lsl_int c (Cconst_int (n, dbg)) dbg

and asr_const c n dbg = asr_int c (Cconst_int (n, dbg)) dbg

and lsr_const c n dbg = lsr_int c (Cconst_int (n, dbg)) dbg

let lsl_const0 c n dbg = Cop (Clsl, [c; Cconst_int (n, dbg)], dbg)

let is_power2 n = n = 1 lsl Misc.log2 n

and mult_power2 c n dbg = lsl_int c (Cconst_int (Misc.log2 n, dbg)) dbg

let rec mul_int c1 c2 dbg =
  match c1, c2 with
  | c, Cconst_int (0, _) | Cconst_int (0, _), c ->
    Csequence (c, Cconst_int (0, dbg))
  | c, Cconst_int (1, _) | Cconst_int (1, _), c -> c
  | c, Cconst_int (-1, _) | Cconst_int (-1, _), c ->
    sub_int (Cconst_int (0, dbg)) c dbg
  | c, Cconst_int (n, _) when is_power2 n -> mult_power2 c n dbg
  | Cconst_int (n, _), c when is_power2 n -> mult_power2 c n dbg
  | Cop (Caddi, [c; Cconst_int (n, _)], _), Cconst_int (k, _)
  | Cconst_int (k, _), Cop (Caddi, [c; Cconst_int (n, _)], _)
    when Misc.no_overflow_mul n k ->
    add_const (mul_int c (Cconst_int (k, dbg)) dbg) (n * k) dbg
  | c1, c2 -> Cop (Cmuli, [c1; c2], dbg)

(** [get_const_bitmask x] returns [Some (y, mask)] if [x] is [y & mask] *)
let get_const_bitmask = function
  | Cop (Cand, ([x; Cconst_natint (mask, _)] | [Cconst_natint (mask, _); x]), _)
    ->
    Some (x, mask)
  | Cop (Cand, ([x; Cconst_int (mask, _)] | [Cconst_int (mask, _); x]), _) ->
    Some (x, Nativeint.of_int mask)
  | _ -> None

let rec and_const e n dbg =
  match n with
  | 0n -> replace e ~with_:(Cconst_int (0, dbg))
  | -1n -> e
  | n ->
    map_tail1 e ~f:(fun e ->
        match get_const e with
        | Some e -> natint_const_untagged dbg (Nativeint.logand e n)
        | None -> (
          let[@local] default () =
            let e =
              if Nativeint.logand n 1n = 0n then ignore_low_bit_int e else e
            in
            let e =
              low_bits
                ~bits:(arch_bits - Misc.count_leading_zeroes_nativeint n)
                ~dbg e
            in
            (* prefer putting constants on the right *)
            Cop (Cand, [e; natint_const_untagged dbg n], dbg)
          in
          match e with
          | Cop (Cand, [x; y], dbg) -> (
            match get_const y with
            | Some y -> and_const x (Nativeint.logand y n) dbg
            | None -> default ())
          | Cop
              ( (Caddi | Cor),
                [Cop (Clsl, [x; Cconst_int (1, _)], _); Cconst_int (1, _)],
                _ )
            when Nativeint.logand n 1n = 1n ->
            (* prefer [tag (x & n)] to [tag x & tag n] *)
            incr_int
              (Cop
                 ( Clsl,
                   [ and_const x (Nativeint.shift_right_logical n 1) dbg;
                     Cconst_int (1, dbg) ],
                   dbg ))
              dbg
          | Cop (Cload { memory_chunk; mutability; is_atomic }, args, dbg) -> (
            let[@local] load memory_chunk =
              Cop (Cload { memory_chunk; mutability; is_atomic }, args, dbg)
            in
            match memory_chunk, n with
            | (Byte_signed | Byte_unsigned), 0xffn -> load Byte_unsigned
            | (Sixteen_signed | Sixteen_unsigned), 0xffffn ->
              load Sixteen_unsigned
            | (Thirtytwo_signed | Thirtytwo_unsigned), 0xffff_ffffn ->
              load Thirtytwo_unsigned
            | _ -> default ())
          | _ -> default ()))

and and_int c1 c2 dbg =
  map_tail2 c1 c2 ~f:(fun c1 c2 ->
      match get_const c1, get_const c2 with
      | Some c1, Some c2 -> natint_const_untagged dbg (Nativeint.logand c1 c2)
      | None, Some c2 -> and_const c1 c2 dbg
      | Some c1, None -> and_const c2 c1 dbg
      | None, None -> Cop (Cand, [c1; c2], dbg))

(** [low_bits ~bits x] is a (potentially simplified) value which agrees with x
    on at least the low [bits] bits. E.g., [low_bits ~bits x & mask = x & mask],
    where [mask] is a bitmask of the low [bits] bits . *)
and low_bits ~bits ~dbg x =
  assert (bits > 0);
  if bits >= arch_bits
  then x
  else
    let unused_bits = arch_bits - bits in
    let does_mask_keep_low_bits mask =
      (* If the mask has all the low bits set, then the low bits are unchanged.
         This could happen from zero-extension. *)
      let low_bits = Nativeint.pred (Nativeint.shift_left 1n bits) in
      Nativeint.equal low_bits (Nativeint.logand mask low_bits)
    in
    map_tail
      (function
        | Cop
            ( (Casr | Clsr),
              [Cop (Clsl, [x; Cconst_int (left, _)], _); Cconst_int (right, _)],
              _ )
          when 0 <= left && 0 <= right && max left right <= unused_bits ->
          (* Replacing a first left then right shift pattern with a single shift
             leaves the highest `max left right` bits in a different state. It
             doesn't matter if we use a logical or arithmetic right shift in the
             end because the topmost bits are wrong anyway. *)
          if left >= right
          then low_bits ~bits (lsl_const0 x (left - right) dbg) ~dbg
          else low_bits ~bits ~dbg (asr_const x (right - left) dbg)
        | x -> (
          match get_const_bitmask x with
          | Some (x, bitmask) when does_mask_keep_low_bits bitmask ->
            low_bits ~bits x ~dbg
          | _ -> (
            match x with
            | Cop (((Cand | Cor | Cxor) as op), [x1; x2], dbg) -> (
              let x1 = low_bits ~bits ~dbg x1 in
              let x2 = low_bits ~bits ~dbg x2 in
              match op with
              | Cand -> and_int x1 x2 dbg
              | Cor -> or_int x1 x2 dbg
              | Cxor -> xor_int x1 x2 dbg
              | _ -> Misc.fatal_error "impossible")
            | Cop (Cnot, [x], dbg) ->
              let x = low_bits ~bits ~dbg x in
              not_int x dbg
            | _ -> x)))
      x

(** [store ~dbg memory_chunk init ~addr ~new_value] stores [new_value] at
    [addr]. Stores of integers narrower than a word only write the low bits of
    [new_value], so we use [low_bits] to drop any operations that only affect
    the high bits, e.g. sign extensions of small integers. *)
let store ~dbg memory_chunk init ~addr ~new_value =
  let new_value =
    match (memory_chunk : memory_chunk) with
    | Byte_unsigned | Byte_signed -> low_bits ~bits:8 ~dbg new_value
    | Sixteen_unsigned | Sixteen_signed -> low_bits ~bits:16 ~dbg new_value
    | Thirtytwo_unsigned | Thirtytwo_signed -> low_bits ~bits:32 ~dbg new_value
    | Word_int | Word_static_block | Word_code_pointer
    | Word_out_of_heap_data_pointer | Word_mask | Word_val | Single _ | Double
    | Onetwentyeight_unaligned | Onetwentyeight_aligned | Twofiftysix_unaligned
    | Twofiftysix_aligned | Fivetwelve_unaligned | Fivetwelve_aligned ->
      new_value
  in
  Cop (Cstore (memory_chunk, init), [addr; new_value], dbg)

let tag_int i dbg =
  match low_bits i ~bits:(arch_bits - 1) ~dbg with
  | Cconst_int (n, _) -> int_const dbg n
  | Cop (Casr, [e; Cconst_int (right, _)], dbg_op) when right > 0 ->
    naked_int_as_tagged_int ~dbg
      (or_const (asr_const e (right - 1) dbg_op) 1n dbg)
  | Cop (Clsr, [e; Cconst_int (right, _)], dbg_op) when right > 0 ->
    naked_int_as_tagged_int ~dbg
      (or_const (lsr_const e (right - 1) dbg_op) 1n dbg)
  | c -> naked_int_as_tagged_int ~dbg (incr_int (lsl_const c 1 dbg) dbg)

let untag_int i dbg =
  match as_naked_int ~dbg i with
  | Cconst_int (n, _) -> Cconst_int (n asr 1, dbg)
  | Cop (Cor, [Cop (Casr, [c; Cconst_int (n, _)], _); Cconst_int (1, _)], _)
    when n > 0 && is_defined_shift (n + 1) ->
    asr_const c (n + 1) dbg
  | Cop (Cor, [Cop (Clsr, [c; Cconst_int (n, _)], _); Cconst_int (1, _)], _)
    when n > 0 && is_defined_shift (n + 1) ->
    lsr_const c (n + 1) dbg
  | c -> asr_const c 1 dbg

let unsigned_untag_int i dbg = lsr_const (as_naked_int ~dbg i) 1 dbg

let mk_not dbg cmm =
  match as_naked_int ~dbg cmm with
  | Cop
      ( (Caddi | Cor),
        [Cop (Clsl, [c; Cconst_int (1, _)], _); Cconst_int (1, _)],
        dbg' ) -> (
    match c with
    | Cop (Ccmpi cmp, [c1; c2], dbg'') ->
      tag_int
        (Cop (Ccmpi (negate_integer_comparison cmp), [c1; c2], dbg''))
        dbg'
    | Cop (Ccmpf (w, cmp), [c1; c2], dbg'') ->
      tag_int
        (Cop (Ccmpf (w, negate_float_comparison cmp), [c1; c2], dbg''))
        dbg'
    | _ ->
      (* 0 -> 3, 1 -> 1 *)
      naked_int_as_tagged_int ~dbg
        (Cop
           ( Cxor,
             [Cconst_int (3, dbg); Cop (Clsl, [c; Cconst_int (1, dbg)], dbg)],
             dbg )))
  | Cconst_int (3, _) -> int_const dbg 0
  | Cconst_int (1, _) -> int_const dbg 1
  | c ->
    (* 1 -> 3, 3 -> 1 *)
    naked_int_as_tagged_int ~dbg (Cop (Cxor, [Cconst_int (2, dbg); c], dbg))

let mk_not_untagged dbg cmm =
  match cmm with
  | Cop (Ccmpi cmp, args, dbg') ->
    Cop (Ccmpi (negate_integer_comparison cmp), args, dbg')
  | Cop (Ccmpf (w, cmp), args, dbg') ->
    Cop (Ccmpf (w, negate_float_comparison cmp), args, dbg')
  | Cconst_int (0, _) -> Cconst_int (1, dbg)
  | Cconst_int (1, _) -> Cconst_int (0, dbg)
  | c ->
    (* 0 -> 1, 1 -> 0 *)
    Cop (Cxor, [c; Cconst_int (1, dbg)], dbg)

(** Whether two expressions are known to denote the same machine word. Only
    variables and constants are recognised, so that evaluating one of the two
    expressions instead of both is equivalent. *)
let rec same_simple_value (e1 : expression) (e2 : expression) =
  match e1, e2 with
  | Cop (Cword_cast _, [e1], _), e2 | e1, Cop (Cword_cast _, [e2], _) ->
    same_simple_value e1 e2
  | Cvar v1, Cvar v2 -> V.same v1 v2
  | Cconst_int (n1, _), Cconst_int (n2, _) -> Int.equal n1 n2
  | Cconst_natint (n1, _), Cconst_natint (n2, _) -> Nativeint.equal n1 n2
  | Cconst_tagged_int (n1, _), Cconst_tagged_int (n2, _) -> Int.equal n1 n2
  | Cconst_symbol (s1, _), Cconst_symbol (s2, _) -> equal_symbol s1 s2
  | _ -> false

(** Whether [cond] is an equality test between the two arms of a [csel], so that
    the arms hold the same word on the edge where the test succeeds. Float
    comparisons are excluded, since equal floats need not have the same
    representation. *)
let condition_equates_arms cond ~ifso ~ifnot =
  match cond with
  | Cop (Ccmpi (Ceq | Cne), [c1; c2], _) ->
    (same_simple_value c1 ifso && same_simple_value c2 ifnot)
    || (same_simple_value c1 ifnot && same_simple_value c2 ifso)
  | _ -> false

let csel ~dbg ty ~cond ~ifso ~ifnot =
  match cond with
  | Cconst_int (0, _) -> ifnot
  | Cconst_int (1, _) -> ifso
  | Cop (Ccmpi Ceq, _, _) when condition_equates_arms cond ~ifso ~ifnot -> ifnot
  | Cop (Ccmpi Cne, _, _) when condition_equates_arms cond ~ifso ~ifnot -> ifso
  | _ ->
    if same_simple_value ifso ifnot
    then
      (* [cond] is still evaluated for its effects; dead code elimination drops
         it when it has none. *)
      Csequence (cond, ifso)
    else Cop (Ccsel ty, [cond; ifso; ifnot], dbg)

let mk_compare_ints_untagged dbg a1 a2 =
  bind "int_cmp" a2 (fun a2 ->
      bind "int_cmp" a1 (fun a1 ->
          (* Three-way compare via csel(a1>=a2, a1>a2, -1):

             a1 < a2 => csel(0, _, -1) = -1

             a1 = a2 => csel(1, 0, _) = 0

             a1 > a2 => csel(1, 1, _) = 1

             Compared to (a1 > a2) - (a1 < a2), this encoding uses one fewer
             instruction and has good latency without resorting to tricks. *)
          let cond = Cop (Ccmpi Cge, [a1; a2], dbg) in
          let ifso = Cop (Ccmpi Cgt, [a1; a2], dbg) in
          let ifnot = Cconst_int (-1, dbg) in
          csel ~dbg typ_naked_int ~cond ~ifso ~ifnot))

let mk_unsigned_compare_ints_untagged dbg a1 a2 =
  bind "uint_cmp" a2 (fun a2 ->
      bind "uint_cmp" a1 (fun a1 ->
          (* Same encoding as [mk_compare_ints_untagged] but with unsigned
             comparisons. *)
          let cond = Cop (Ccmpi Cuge, [a1; a2], dbg) in
          let ifso = Cop (Ccmpi Cugt, [a1; a2], dbg) in
          let ifnot = Cconst_int (-1, dbg) in
          csel ~dbg typ_naked_int ~cond ~ifso ~ifnot))

let mk_compare_ints dbg a1 a2 =
  match as_naked_int ~dbg a1, as_naked_int ~dbg a2 with
  | Cconst_int (c1, _), Cconst_int (c2, _) -> int_const dbg (Int.compare c1 c2)
  | Cconst_natint (c1, _), Cconst_natint (c2, _) ->
    int_const dbg (Nativeint.compare c1 c2)
  | Cconst_int (c1, _), Cconst_natint (c2, _) ->
    int_const dbg Nativeint.(compare (of_int c1) c2)
  | Cconst_natint (c1, _), Cconst_int (c2, _) ->
    int_const dbg Nativeint.(compare c1 (of_int c2))
  | a1, a2 -> tag_int (mk_compare_ints_untagged dbg a1 a2) dbg

let mk_compare_floats_gen ~tag_result ~width dbg a1 a2 =
  bind "float_cmp" a2 (fun a2 ->
      bind "float_cmp" a1 (fun a1 ->
          let op1 = Cop (Ccmpf (width, CFgt), [a1; a2], dbg) in
          let op2 = Cop (Ccmpf (width, CFlt), [a1; a2], dbg) in
          let op3 = Cop (Ccmpf (width, CFeq), [a1; a1], dbg) in
          let op4 = Cop (Ccmpf (width, CFeq), [a2; a2], dbg) in
          (* If both operands a1 and a2 are not NaN, then op3 = op4 = 1, and the
             result is op1 - op2.

             If at least one of the operands is NaN, then op1 = op2 = 0, and the
             result is op3 - op4, which orders NaN before other values.

             To detect if the operand is NaN, we use the property:

             for all x, NaN is not equal to x, even if x is NaN.

             Therefore, op3 is 0 if and only if a1 is NaN, and op4 is 0 if and
             only if a2 is NaN. See also caml_float_compare_unboxed in
             runtime/floats.c *)
          let result =
            add_int (sub_int op1 op2 dbg) (sub_int op3 op4 dbg) dbg
          in
          if tag_result then tag_int result dbg else result))

let mk_compare_floats = mk_compare_floats_gen ~tag_result:true ~width:Float64

let mk_compare_floats_untagged =
  mk_compare_floats_gen ~tag_result:false ~width:Float64

let mk_compare_float32s_untagged =
  mk_compare_floats_gen ~tag_result:false ~width:Float32

(* Turning integer divisions into multiply-high then shift. The
   [division_parameters] function is used in module Emit for those target
   platforms that support this optimization. *)

let divimm_parameters d =
  (* Signed division and modulus at type nativeint. Algorithm: Hacker's Delight,
     2nd ed, Figure 10-1. *)
  let open Nativeint in
  let udivmod n d =
    let q = unsigned_div n d in
    q, sub n (mul q d)
  in
  let ad = abs d in
  assert (ad > 1n);
  let t = add min_int (shift_right_logical d (size - 1)) in
  let anc = sub (pred t) (unsigned_rem t ad) in
  let step (q, r) x =
    let q = shift_left q 1 and r = shift_left r 1 in
    if unsigned_compare r x >= 0 then succ q, sub r x else q, r
  in
  let rec loop p qr1 qr2 =
    let p = p + 1 in
    let q1, r1 = step qr1 anc in
    let q2, r2 = step qr2 ad in
    let delta = sub ad r2 in
    if unsigned_compare q1 delta < 0 || (q1 = delta && r1 = 0n)
    then loop p (q1, r1) (q2, r2)
    else
      let m = succ q2 in
      let m = if d < 0n then neg m else m in
      m, p - size
  in
  loop (size - 1) (udivmod min_int anc) (udivmod min_int ad)

(*= For d > 1, the result [(m, p)] of [divimm_parameters d] satisfies the following
   inequality:

   2^(wordsize + p) < m * d <= 2^(wordsize + p) + 2^(p + 1) (i)

   from which it follows that

   floor(n / d) = floor(n * m / 2^(wordsize+p)), if 0 <= n < 2^(wordsize-1)

   ceil(n / d) = floor(n * m / 2^(wordsize+p)) + 1, if -2^(wordsize-1) <= n < 0

   The correctness condition (i) above can be checked by the code below. It was
   exhaustively tested for values of d from 2 to 10^9 in the wordsize = 64
   case.

   let add2 (xh, xl) (yh, yl) =
     let zl = add xl yl and zh = add xh yh in
     (if unsigned_compare zl xl < 0 then succ zh else zh), zl

   let shl2 (xh, xl) n =
     assert (0 < n && n < size + size);
     if n < size
     then
       logor (shift_left xh n) (shift_right_logical xl (size - n)),
         shift_left xl n
     else shift_left xl (n - size), 0n

   let mul2 x y =
     let halfsize = size / 2 in
     let halfmask = pred (shift_left 1n halfsize) in
     let xl = logand x halfmask and xh = shift_right_logical x halfsize in
     let yl = logand y halfmask and yh = shift_right_logical y halfsize in
     add2
       (mul xh yh, 0n)
       (add2
          (shl2 (0n, mul xl yh) halfsize)
          (add2 (shl2 (0n, mul xh yl) halfsize) (0n, mul xl yl)))

   let unsigned_compare2 (xh, xl) (yh, yl) =
     let c = unsigned_compare xh yh in
     if c = 0 then unsigned_compare xl yl else c

   let validate d m p =
     let md = mul2 m d in
     let one2 = 0n, 1n in
     let twoszp = shl2 one2 (size + p) in
     let twop1 = shl2 one2 (p + 1) in
     unsigned_compare2 twoszp md < 0
     && unsigned_compare2 md (add2 twoszp twop1) <= 0
*)

let udivimm_parameters d =
  (* Unsigned division and modulus at type nativeint. Algorithm: Hacker's
     Delight, 2nd ed, Figure 10-2. *)
  let open Nativeint in
  let udivmod n d =
    let q = unsigned_div n d in
    q, sub n (mul q d)
  in
  let nc = sub (-1n) (unsigned_rem (neg d) d) in
  let rec loop ~p ~a (q1, r1) (q2, r2) =
    let p = p + 1 in
    let q1, r1 =
      let q1', r1' = shift_left q1 1, shift_left r1 1 in
      if unsigned_compare r1 (sub nc r1) >= 0
      then succ q1', sub r1' nc
      else q1', r1'
    in
    let a, q2, r2 =
      let q2', r2' = shift_left q2 1, shift_left r2 1 in
      if unsigned_compare (succ r2) (sub d r2) >= 0
      then
        let a = if unsigned_compare q2 max_int >= 0 then true else a in
        a, succ q2', sub (succ r2') d
      else
        let a = if unsigned_compare q2 min_int >= 0 then true else a in
        a, q2', succ r2'
    in
    let delta = sub (pred d) r2 in
    if
      p < 128
      && (unsigned_compare q1 delta < 0 || (equal q1 delta && equal r1 0n))
    then loop ~p ~a (q1, r1) (q2, r2)
    else succ q2, a, p - 64
  in
  loop ~p:63 ~a:false (udivmod min_int nc) (udivmod max_int d)

(*= The result [(m, a, p)] of [udivimm_parameters d] satisfies the following
    inequality for all 0 <= n < 2^wordsize:

    0 <= n * (M * d - 2^P) / 2^P < d - (n mod d) (i)

    where M = m + a * 2^wordsize and P = wordsize + p. It follows that:

    floor(n / d) = floor(n / d + n*(M*d-2^P) / (d*2^P)) = floor(n * M / 2^P)

    If we stipulate that M * d - 2^P < d, then if the correctness condition (i)
    is ever violated, it will be violated for the largest n < 2^wordsize where n
    mod d = d-1. These conditions are checked by the code below (see the comment
    below [divimm_parameters] for the helper functions). It was tested for d and
    (3^d mod 2^wordsize) where d ranges from 1 to 10^9, in the wordsize = 64
    case.

    let sub2 (xh, xl) (yh, yl) =
      let zl = sub xl yl and zh = sub xh yh in
      (if unsigned_compare xl yl < 0 then pred zh else zh), zl

    let validate d m a p =
      let one2 = 0n, 1n in
      let two_p () = shl2 one2 (size + p) in
      let n =
        let largest_multiple_of_d = mul (unsigned_div (-1n) d) d in
        let cand1 = pred largest_multiple_of_d in
        let cand2 = add d cand1 in
        if unsigned_compare cand1 cand2 < 0 then cand2 else cand1
      in
      let r_hi, r = (* calculate M*d - 2^P *)
        let md_minus_ad = mul2 m d in
        if not a then sub2 md_minus_ad (two_p ())
        else
          let md = add2 md_minus_ad (d, 0n) in
          if p = size
          then (
            (* 2^P can't fit in a 2wordsize-bit integer. We make sure M*d - 2^P
               doesn't underflow *)
            assert (unsigned_compare2 md md_minus_ad < 0);
            md)
          else (
            assert (unsigned_compare2 md_minus_ad md < 0);
            sub2 md (two_p ()))
      in
      unsigned_compare 0n r_hi = 0 && unsigned_compare r d < 0
                                                        (* 0 <= M*d - 2^P < d *)
      && (p = size || unsigned_compare2 (mul2 n r) (two_p ()) < 0)
                                                     (* n * (M*d - 2^P) < 2^P *)
 *)

let[@inline] get_const = function
  | Cconst_int (i, _) -> Some (Nativeint.of_int i)
  | Cconst_natint (i, _) -> Some i
  | _ -> None

(** Division or modulo on registers. The overflow case min_int / -1 can occur,
    in which case we force x / -1 = -x and x mod -1 = 0. (PR#5513). In typical
    cases, [operator] is used to compute the result.

    However, if division crashes on overflow, we will insert a runtime check for
    a divisor of -1, and fall back to [if_divisor_is_minus_one]. *)
let make_safe_divmod operator ~if_divisor_is_negative_one
    ?(dividend_cannot_be_min_int = false) c1 c2 ~dbg =
  if dividend_cannot_be_min_int || not Arch.division_crashes_on_overflow
  then Cop (operator, [c1; c2], dbg)
  else
    bind "divisor" c2 (fun c2 ->
        bind "dividend" c1 (fun c1 ->
            Cifthenelse
              ( Cop (Ccmpi Cne, [c2; Cconst_int (-1, dbg)], dbg),
                dbg,
                Branch_annotations.default,
                Cop (operator, [c1; c2], dbg),
                dbg,
                Branch_annotations.default,
                if_divisor_is_negative_one ~dividend:c1 ~dbg,
                dbg )))

let is_power_of_2_or_zero n = Nativeint.logand n (Nativeint.pred n) = 0n

let divide_by_zero_message = "Division by zero after check"

let divide_by_zero_message_symbol =
  global_symbol ~ty:typ_static_block "caml_divide_by_zero_uncaught"

let divide_by_zero dividend ~dbg:_ =
  bind "dividend" dividend (fun _ ->
      (* Unreachable code (since Flambda already introduces a check). *)
      Cinvalid
        { message = divide_by_zero_message;
          symbol = divide_by_zero_message_symbol
        })

let div_int ?dividend_cannot_be_min_int c1 c2 dbg =
  let if_divisor_is_negative_one ~dividend ~dbg = neg_int dividend dbg in
  match get_const c1, get_const c2 with
  | _, Some 0n -> divide_by_zero c1 ~dbg
  | _, Some 1n -> c1
  | Some n1, Some n2 -> natint_const_untagged dbg (Nativeint.div n1 n2)
  | _, Some -1n -> if_divisor_is_negative_one ~dividend:c1 ~dbg
  | _, Some divisor ->
    if divisor = Nativeint.min_int
    then
      (* integer division by min_int always returns 0 unless the dividend is
         also min_int, in which case it's 1. *)
      Cifthenelse
        ( Cop (Ccmpi Ceq, [c1; Cconst_natint (divisor, dbg)], dbg),
          dbg,
          Branch_annotations.default,
          Cconst_int (1, dbg),
          dbg,
          Branch_annotations.default,
          Cconst_int (0, dbg),
          dbg )
    else if is_power_of_2_or_zero divisor
    then
      (* [divisor] must be positive be here since we already handled zero and
         min_int (the only negative power of 2) *)
      let l = Misc.log2_nativeint divisor in
      (* Algorithm:

         t = shift-right-signed(c1, l - 1)

         t = shift-right(t, W - l)

         t = c1 + t

         res = shift-right-signed(c1 + t, l) *)
      asr_const
        (bind "dividend" c1 (fun c1 ->
             assert (l >= 1);
             let t = asr_const c1 (l - 1) dbg in
             let t = lsr_const t (Nativeint.size - l) dbg in
             add_int c1 t dbg))
        l dbg
    else
      bind "dividend" c1 (fun n ->
          (* Algorithm:

             q = smulhi n, M

             if m < 0 && d > 0: q += n

             if m > 0 && d < 0: q -= n

             q >>= s

             q += sign-bit(q) *)
          let m, s = divimm_parameters divisor in
          let q =
            Cop (Cmulhi { signed = true }, [n; natint_const_untagged dbg m], dbg)
          in
          let q =
            if m < 0n && divisor >= 0n
            then add_int q n dbg
            else if m >= 0n && divisor < 0n
            then sub_int q n dbg
            else q
          in
          let q = asr_const q s dbg in
          let sign_bit =
            (* we can use n instead of q when the divisor is non-negative. This
               makes the instruction dependency graph shallower. *)
            lsr_const (if divisor >= 0n then n else q) (Nativeint.size - 1) dbg
          in
          add_int q sign_bit dbg)
  | _, _ ->
    make_safe_divmod ?dividend_cannot_be_min_int ~if_divisor_is_negative_one
      (Cdivi { signed = true })
      c1 c2 ~dbg

let unsigned_div_int c1 c2 dbg =
  match get_const c1, get_const c2 with
  | _, Some 0n -> divide_by_zero c1 ~dbg
  | _, Some 1n -> c1
  | Some n1, Some n2 -> natint_const_untagged dbg (Nativeint.unsigned_div n1 n2)
  | _, Some -1n ->
    (* unsigned division by unsigned max_int always returns 0 unless the
       dividend is also max_int, in which case it's 1. *)
    Cifthenelse
      ( Cop (Ccmpi Ceq, [c1; Cconst_natint (-1n, dbg)], dbg),
        dbg,
        Branch_annotations.default,
        Cconst_int (1, dbg),
        dbg,
        Branch_annotations.default,
        Cconst_int (0, dbg),
        dbg )
  | _, Some divisor ->
    if is_power_of_2_or_zero divisor
    then
      if Nativeint.equal divisor Nativeint.min_int
      then
        (* special case for divisor = 1 << 63 since [log2_nativeint] assumes
           argument is signed *)
        lsr_const c1 63 dbg
      else
        let l = Misc.log2_nativeint divisor in
        lsr_const c1 l dbg
    else
      bind "dividend" c1 (fun n ->
          (* Algorithm:

             q = umulhi n, M

             if a then

             q = ((n-q)/2 + q) u>> (s-1)

             else

             q u>>= s *)
          let m, a, s = udivimm_parameters divisor in
          let q =
            Cop
              (Cmulhi { signed = false }, [n; natint_const_untagged dbg m], dbg)
          in
          if a
          then
            lsr_const
              (add_int (lsr_const (sub_int n q dbg) 1 dbg) q dbg)
              (s - 1) dbg
          else lsr_const q s dbg)
  | _, _ -> Cop (Cdivi { signed = false }, [c1; c2], dbg)

let mod_int ?dividend_cannot_be_min_int c1 c2 dbg =
  let if_divisor_is_positive_or_negative_one ~dividend ~dbg =
    bind "dividend" dividend (fun _ -> Cconst_int (0, dbg))
  in
  match get_const c1, get_const c2 with
  | _, Some 0n -> divide_by_zero c1 ~dbg
  | _, Some (1n | -1n) ->
    if_divisor_is_positive_or_negative_one ~dividend:c1 ~dbg
  | Some n1, Some n2 -> natint_const_untagged dbg (Nativeint.rem n1 n2)
  | _, Some n ->
    if n = Nativeint.min_int
    then
      (* Similarly to the division by min_int almost always being 0, modulo
         min_int is almost always the identity, the exception being when the
         divisor is min_int *)
      bind "dividend" c1 (fun c1 ->
          let min_int = Cconst_natint (Nativeint.min_int, dbg) in
          Cifthenelse
            ( Cop (Ccmpi Ceq, [c1; min_int], dbg),
              dbg,
              Branch_annotations.default,
              Cconst_int (0, dbg),
              dbg,
              Branch_annotations.default,
              c1,
              dbg ))
    else if is_power_of_2_or_zero n
    then
      (* [divisor] must be positive be here since we already handled zero and
         min_int (the only negative power of 2). *)
      let l = Misc.log2_nativeint n in
      (* Algorithm:

         t = shift-right-signed(c1, l - 1)

         t = shift-right(t, W - l)

         t = c1 + t

         t = bit-and(t, -n)

         res = c1 - t *)
      bind "dividend" c1 (fun c1 ->
          assert (l >= 1);
          let t = asr_int c1 (Cconst_int (l - 1, dbg)) dbg in
          let t = lsr_int t (Cconst_int (Nativeint.size - l, dbg)) dbg in
          let t = add_int c1 t dbg in
          let t = Cop (Cand, [t; Cconst_natint (Nativeint.neg n, dbg)], dbg) in
          sub_int c1 t dbg)
    else
      bind "dividend" c1 (fun c1 ->
          sub_int c1 (mul_int (div_int c1 c2 dbg) c2 dbg) dbg)
  | _, _ ->
    make_safe_divmod ?dividend_cannot_be_min_int
      ~if_divisor_is_negative_one:if_divisor_is_positive_or_negative_one
      (Cmodi { signed = true })
      c1 c2 ~dbg

let unsigned_mod_int c1 c2 dbg =
  match get_const c1, get_const c2 with
  | _, Some 0n -> divide_by_zero c1 ~dbg
  | _, Some 1n -> bind "dividend" c1 (fun _ -> Cconst_int (0, dbg))
  | Some n1, Some n2 -> natint_const_untagged dbg (Nativeint.unsigned_rem n1 n2)
  | _, Some -1n ->
    (* similarly, mod unsigned max_int is identity unless the dividend is
       max_int, in which case it is 0 *)
    bind "dividend" c1 (fun c1 ->
        Cifthenelse
          ( Cop (Ccmpi Ceq, [c1; Cconst_natint (-1n, dbg)], dbg),
            dbg,
            Branch_annotations.default,
            Cconst_int (0, dbg),
            dbg,
            Branch_annotations.default,
            c1,
            dbg ))
  | _, Some divisor ->
    if is_power_of_2_or_zero divisor
    then and_const c1 (Nativeint.pred divisor) dbg
    else
      bind "dividend" c1 (fun c1 ->
          sub_int c1 (mul_int (unsigned_div_int c1 c2 dbg) c2 dbg) dbg)
  | _, _ -> Cop (Cmodi { signed = false }, [c1; c2], dbg)

(* Bool *)

let test_bool dbg cmm =
  match as_naked_int ~dbg cmm with
  | Cop
      ( (Caddi | Cor),
        [Cop (Clsl, [c; Cconst_int (1, _)], _); Cconst_int (1, _)],
        _ ) ->
    c
  | Cconst_int (n, dbg) ->
    if n = 1 then Cconst_int (0, dbg) else Cconst_int (1, dbg)
  | c -> Cop (Ccmpi Cne, [c; Cconst_int (1, dbg)], dbg)

(* Float *)

let box_float32 dbg mode exp =
  Cop
    ( Calloc (mode, Alloc_block_kind_float32),
      [ alloc_boxedfloat32_header mode dbg;
        Cconst_symbol
          (global_symbol ~ty:typ_out_of_heap_data_pointer caml_float32_ops, dbg);
        exp ],
      dbg )

let unbox_float32 dbg =
  map_tail (function
    | Cop (Calloc _, [Cconst_natint (hdr, _); Cconst_symbol (sym, _); c], _)
      when (Nativeint.equal hdr boxedfloat32_header
           || Nativeint.equal hdr boxedfloat32_local_header)
           && String.equal sym.sym_name caml_float32_ops ->
      c
    | Cconst_symbol (s, _dbg) as cmm -> (
      match Cmmgen_state.structured_constant_of_sym s.sym_name with
      | Some (Const_float32 bits) ->
        Cconst_float32 (bits, dbg) (* or keep _dbg? *)
      | _ ->
        Cop
          ( mk_load_immut (Single { reg = Float32 }),
            [Cop (Cadda, [cmm; Cconst_int (size_addr, dbg)], dbg)],
            dbg ))
    | cmm ->
      Cop
        ( mk_load_immut (Single { reg = Float32 }),
          [Cop (Cadda, [cmm; Cconst_int (size_addr, dbg)], dbg)],
          dbg ))

let box_float dbg m c =
  Cop (Calloc (m, Alloc_block_kind_float), [alloc_float_header m dbg; c], dbg)

let unbox_float dbg =
  map_tail (function
    | Cop (Calloc _, [Cconst_natint (hdr, _); c], _)
      when Nativeint.equal hdr float_header
           || Nativeint.equal hdr float_local_header ->
      c
    | Cconst_symbol (s, _dbg) as cmm -> (
      match Cmmgen_state.structured_constant_of_sym s.sym_name with
      | Some (Const_float x) -> Cconst_float (x, dbg) (* or keep _dbg? *)
      | _ -> Cop (mk_load_immut Double, [cmm], dbg))
    | cmm -> Cop (mk_load_immut Double, [cmm], dbg))

(* Vectors *)

let box_vector ~alloc_kind ~header dbg m c =
  Cop (Calloc (m, alloc_kind), [header m dbg; c], dbg)

let unbox_vector ~header ~local_header ~chunk ~structured_constant_of_sym dbg =
  (* Boxed vectors are not aligned by the GC, so we use an unaligned load. *)
  map_tail (function
    | Cop (Calloc _, [Cconst_natint (hdr, _); c], _)
      when Nativeint.equal hdr header || Nativeint.equal hdr local_header ->
      c
    | Cconst_symbol (s, _dbg) as cmm -> (
      (* CR mshinwell: consider using [_dbg] *)
      match structured_constant_of_sym s.sym_name dbg with
      | Some const -> const
      | None -> Cop (mk_load_immut chunk, [cmm], dbg))
    | cmm -> Cop (mk_load_immut chunk, [cmm], dbg))

let box_vec128 =
  box_vector ~alloc_kind:Alloc_block_kind_vec128
    ~header:alloc_boxedvec128_header

let unbox_vec128 =
  unbox_vector ~header:boxedvec128_header ~local_header:boxedvec128_local_header
    ~chunk:Onetwentyeight_unaligned
    ~structured_constant_of_sym:(fun symbol dbg ->
      match Cmmgen_state.structured_constant_of_sym symbol with
      | Some (Const_vec128 { word0; word1 }) ->
        Some (Cconst_vec128 ({ word0; word1 }, dbg))
      | _ -> None)

let box_vec256 =
  box_vector ~alloc_kind:Alloc_block_kind_vec256
    ~header:alloc_boxedvec256_header

let unbox_vec256 =
  unbox_vector ~header:boxedvec256_header ~local_header:boxedvec256_local_header
    ~chunk:Twofiftysix_unaligned ~structured_constant_of_sym:(fun symbol dbg ->
      match Cmmgen_state.structured_constant_of_sym symbol with
      | Some (Const_vec256 { word0; word1; word2; word3 }) ->
        Some (Cconst_vec256 ({ word0; word1; word2; word3 }, dbg))
      | _ -> None)

let box_vec512 =
  box_vector ~alloc_kind:Alloc_block_kind_vec512
    ~header:alloc_boxedvec512_header

let unbox_vec512 =
  unbox_vector ~header:boxedvec512_header ~local_header:boxedvec512_local_header
    ~chunk:Fivetwelve_unaligned ~structured_constant_of_sym:(fun symbol dbg ->
      match Cmmgen_state.structured_constant_of_sym symbol with
      | Some
          (Const_vec512
             { word0; word1; word2; word3; word4; word5; word6; word7 }) ->
        Some
          (Cconst_vec512
             ({ word0; word1; word2; word3; word4; word5; word6; word7 }, dbg))
      | _ -> None)

let box_mask =
  box_vector ~alloc_kind:Alloc_block_kind_mask ~header:alloc_boxedmask_header

let unbox_mask =
  unbox_vector ~header:boxedmask_header ~local_header:boxedmask_local_header
    ~chunk:Word_mask ~structured_constant_of_sym:(fun symbol dbg ->
      match Cmmgen_state.structured_constant_of_sym symbol with
      | Some (Const_mask n) -> Some (Cconst_mask (n, dbg))
      | _ -> None)

(* Conversions for 16-bit floats *)

let float_of_float16 dbg c =
  Cop
    ( Cextcall
        { func = "caml_double_of_float16";
          ty = typ_float;
          alloc = false;
          builtin = false;
          returns = true;
          effects = No_effects;
          coeffects = No_coeffects;
          ty_args = [XInt64]
        },
      [c],
      dbg )

let float16_of_float dbg c =
  Cop
    ( Cextcall
        { func = "caml_float16_of_double";
          ty = typ_naked_int;
          alloc = false;
          builtin = false;
          returns = true;
          effects = No_effects;
          coeffects = No_coeffects;
          ty_args = [XFloat]
        },
      [c],
      dbg )

(* Complex *)

let box_complex dbg c_re c_im =
  Cop
    ( Calloc (Cmm.Alloc_mode.Heap, Alloc_block_kind_float_array),
      [alloc_floatarray_header 2 dbg; c_re; c_im],
      dbg )

let complex_re c dbg = Cop (mk_load_immut Double, [c], dbg)

let complex_im c dbg =
  Cop
    ( mk_load_immut Double,
      [Cop (Cadda, [c; Cconst_int (size_float, dbg)], dbg)],
      dbg )

(* Unit *)

let return_unit dbg c =
  match c with
  | Csequence (_, Cconst_tagged_int (0, _)) as c -> c
  | c -> Csequence (c, Cconst_tagged_int (0, dbg))

let memory_chunk_width_in_bytes : memory_chunk -> int = function
  | Byte_unsigned | Byte_signed -> 1
  | Sixteen_unsigned | Sixteen_signed -> 2
  | Thirtytwo_unsigned | Thirtytwo_signed -> 4
  | Single { reg = Float64 | Float32 } -> 4
  | Word_int | Word_static_block | Word_code_pointer
  | Word_out_of_heap_data_pointer ->
    size_int
  | Word_mask -> size_int
  | Word_val -> size_addr
  | Double -> size_float
  | Onetwentyeight_unaligned | Onetwentyeight_aligned -> size_vec128
  | Twofiftysix_unaligned | Twofiftysix_aligned -> size_vec256
  | Fivetwelve_unaligned | Fivetwelve_aligned -> size_vec512

let strided_field_address ptr ~index ~stride dbg =
  if index * stride = 0
  then ptr
  else Cop (Cadda, [ptr; Cconst_int (index * stride, dbg)], dbg)

let field_address ?(memory_chunk = Word_val) ptr n dbg =
  strided_field_address ptr dbg ~index:n
    ~stride:(memory_chunk_width_in_bytes memory_chunk)

let get_field_gen_given_memory_chunk memory_chunk mutability ptr n dbg =
  Cop
    ( Cload { memory_chunk; mutability; is_atomic = false },
      [field_address ptr n dbg],
      dbg )

let get_field_gen mut ptr n dbg =
  get_field_gen_given_memory_chunk Word_val mut ptr n dbg

let get_field_codepointer mut ptr n dbg =
  get_field_gen_given_memory_chunk Word_code_pointer mut ptr n dbg

let set_field ptr n newval init dbg =
  Cop (Cstore (Word_val, init), [field_address ptr n dbg; newval], dbg)

let get_header ptr dbg =
  (* Headers can be mutated when forcing a lazy value. However, for all purposes
     that the mutability tag currently serves in the compiler, header loads can
     be marked as [Immutable], since the runtime should ensure that there is no
     data race on headers. This saves performance with ThreadSanitizer
     instrumentation by avoiding to instrument header loads. *)
  Cop
    ( mk_load_mut Word_int,
      (* CR xclerc: consider whether that could be changed to mk_load_immut *)
      [Cop (Cadda, [ptr; Cconst_int (-size_int, dbg)], dbg)],
      dbg )

let get_header_masked ptr dbg =
  match Config.reserved_header_bits with
  | 0 -> get_header ptr dbg
  | bits -> lsr_const (lsl_const (get_header ptr dbg) bits dbg) bits dbg

let tag_offset = if big_endian then -1 else -size_int

let get_tag ptr dbg =
  (* Same comment as [get_header] above *)
  Cop
    ( mk_load_immut Byte_unsigned,
      [Cop (Cadda, [ptr; Cconst_int (tag_offset, dbg)], dbg)],
      dbg )

let get_size ptr dbg = lsr_const (get_header_masked ptr dbg) 10 dbg

(* Array indexing *)

let log2_size_addr = Misc.log2 size_addr

let log2_size_float = Misc.log2 size_float

let wordsize_shift = 9

let numfloat_shift = 9 + log2_size_float - log2_size_addr

let addr_array_length_shifted hdr dbg = lsr_const hdr wordsize_shift dbg

(* Produces a pointer to the element of the array [ptr] on the position [ofs]
   with the given element [log2size] log2 element size.

   [ofs] is given as a tagged int expression.

   The result is an [Addr]: a derived pointer, if [ptr] points into the heap. *)

let array_indexing log2size ptr ofs dbg =
  match as_naked_int ~dbg ofs with
  | Cconst_int (n, _) ->
    let i = n asr 1 in
    if i = 0
    then ptr
    else Cop (Cadda, [ptr; Cconst_int (i lsl log2size, dbg)], dbg)
  | Cop
      ( (Caddi | Cor),
        [Cop (Clsl, [c; Cconst_int (1, _)], _); Cconst_int (1, _)],
        dbg' ) ->
    (* [c] is not necessarily sign-extended to [arch_bits - 1] bits. When
       [log2size > 0], the left shift discards the top bit, so [c] can be used
       directly. When [log2size = 0], [c] must be sign-extended; [untag_int]
       takes care of this (and omits the extension when it can prove it
       unnecessary). *)
    if log2size = 0
    then Cop (Cadda, [ptr; untag_int ofs dbg], dbg')
    else Cop (Cadda, [ptr; lsl_const c log2size dbg], dbg')
  | Cop (Caddi, [c; Cconst_int (n, _)], dbg') when log2size = 0 ->
    Cop
      ( Cadda,
        [Cop (Cadda, [ptr; untag_int c dbg], dbg); Cconst_int (n asr 1, dbg)],
        dbg' )
  | Cop (Caddi, [c; Cconst_int (n, _)], _) ->
    Cop
      ( Cadda,
        [ Cop (Cadda, [ptr; lsl_const c (log2size - 1) dbg], dbg);
          Cconst_int ((n - 1) lsl (log2size - 1), dbg) ],
        dbg )
  | ofs when log2size = 0 -> Cop (Cadda, [ptr; untag_int ofs dbg], dbg)
  | ofs ->
    Cop
      ( Cadda,
        [ Cop (Cadda, [ptr; lsl_const ofs (log2size - 1) dbg], dbg);
          Cconst_int (-1 lsl (log2size - 1), dbg) ],
        dbg )

(* CR Gbury: this conversion int -> nativeint is potentially unsafe when
   cross-compiling for 64-bit on a 32-bit host *)
let int ~dbg i = natint_const_untagged dbg (Nativeint.of_int i)

let unboxed_or_untagged_packed_array_length ~mod_log2 arr dbg =
  bind "arr" arr (fun arr ->
      let size_in_words = get_size arr dbg in
      let tag = get_tag arr dbg in
      (* Calculate: (size_in_words << mod_log2) - (tag & ((1 << mod_log2) -
         1)) *)
      let total_slots = lsl_int size_in_words (int ~dbg mod_log2) dbg in
      let adjustment =
        Cop (Cand, [tag; int ~dbg ((1 lsl mod_log2) - 1)], dbg)
      in
      tag_int (sub_int total_slots adjustment dbg) dbg)

let untagged_int8_array_length =
  unboxed_or_untagged_packed_array_length ~mod_log2:3

let untagged_int16_array_length =
  unboxed_or_untagged_packed_array_length ~mod_log2:2

let unboxed_int32_array_length =
  unboxed_or_untagged_packed_array_length ~mod_log2:1

let unboxed_float32_array_length =
  unboxed_or_untagged_packed_array_length ~mod_log2:1

let unboxed_or_untagged_int_or_int64_or_nativeint_array_length arr dbg =
  bind "arr" arr (fun arr -> tag_int (get_size arr dbg) dbg)

let unboxed_mask_array_length =
  unboxed_or_untagged_int_or_int64_or_nativeint_array_length

let unboxed_vector_array_length ~log2_ints_per_vec arr dbg =
  bind "arr" arr (fun arr ->
      tag_int (lsr_int (get_size arr dbg) (int ~dbg log2_ints_per_vec) dbg) dbg)

let unboxed_vec128_array_length arr dbg =
  unboxed_vector_array_length ~log2_ints_per_vec:1 arr dbg

let unboxed_vec256_array_length arr dbg =
  unboxed_vector_array_length ~log2_ints_per_vec:2 arr dbg

let unboxed_vec512_array_length arr dbg =
  unboxed_vector_array_length ~log2_ints_per_vec:3 arr dbg

let field_address_computed ptr ofs dbg =
  array_indexing log2_size_addr ptr ofs dbg

let addr_array_ref arr ofs dbg =
  Cop (mk_load_mut Word_val, [array_indexing log2_size_addr arr ofs dbg], dbg)

let naked_int_array_ref arr ofs dbg =
  Cop (mk_load_mut Word_int, [array_indexing log2_size_addr arr ofs dbg], dbg)

let value_array_ref (cls : Scannable.Class.t) arr ofs dbg =
  if Scannable.Class.is_gc_ignorable cls
  then
    (* The element is loaded as a naked integer so that the result is in a
       register that the GC ignores. *)
    naked_int_as_val ~dbg cls (naked_int_array_ref arr ofs dbg)
  else addr_array_ref arr ofs dbg

let unboxed_mutable_float_array_ref arr ofs dbg =
  Cop (mk_load_mut Double, [array_indexing log2_size_float arr ofs dbg], dbg)

let unboxed_immutable_float_array_ref arr ofs dbg =
  Cop (mk_load_immut Double, [array_indexing log2_size_float arr ofs dbg], dbg)

let unboxed_mutable_float32_unboxed_product_array_ref arr ~array_index dbg =
  bind "arr" arr (fun arr ->
      bind "index" array_index (fun index ->
          Cop
            ( mk_load_mut (Single { reg = Float32 }),
              [array_indexing log2_size_addr arr index dbg],
              dbg )))

(* CR mshinwell/mslater: if we're writing zeros to the top 32 bits of float32
   product fields, should we do the same for mixed block record fields? *)

let unboxed_mutable_float32_unboxed_product_array_set arr ~array_index
    ~new_value dbg =
  bind "arr" arr (fun arr ->
      bind "index" array_index (fun index ->
          bind "new_value" new_value (fun new_value ->
              Csequence
                ( Cop
                    ( Cstore (Word_int, Assignment),
                      [ array_indexing log2_size_addr arr index dbg;
                        Cconst_int (0, dbg) ],
                      dbg ),
                  Cop
                    ( Cstore (Single { reg = Float32 }, Assignment),
                      [array_indexing log2_size_addr arr index dbg; new_value],
                      dbg ) ))))

let unboxed_float_array_ref (mutability : Asttypes.mutable_flag) ~block:arr
    ~index:ofs dbg =
  match mutability with
  | Immutable -> unboxed_immutable_float_array_ref arr ofs dbg
  | Mutable -> unboxed_mutable_float_array_ref arr ofs dbg

let float_array_ref mode arr ofs dbg =
  box_float dbg mode (unboxed_mutable_float_array_ref arr ofs dbg)

let caml_modify ~dbg addr newval =
  Cop
    ( Cextcall
        { func = "caml_modify";
          ty = typ_void;
          alloc = false;
          builtin = false;
          returns = true;
          effects = Arbitrary_effects;
          coeffects = Has_coeffects;
          ty_args = []
        },
      [addr; newval],
      dbg )

let caml_modify_local ~dbg addr i newval =
  Cop
    ( Cextcall
        { func = "caml_modify_local";
          ty = typ_void;
          alloc = false;
          builtin = false;
          returns = true;
          effects = Arbitrary_effects;
          coeffects = Has_coeffects;
          ty_args = []
        },
      [addr; i; newval],
      dbg )

let addr_array_set_heap arr ofs newval dbg =
  caml_modify (array_indexing log2_size_addr arr ofs dbg) newval ~dbg

let addr_array_set_local arr ofs newval dbg =
  caml_modify_local arr (untag_int ofs dbg) newval ~dbg

let addr_array_set (mode : Lambda.modify_mode) arr ofs newval dbg =
  match mode with
  | Modify_heap -> addr_array_set_heap arr ofs newval dbg
  | Modify_maybe_stack -> addr_array_set_local arr ofs newval dbg

(* arrays below can be written to uniformly regardless of their mode *)

let int_array_set arr ofs newval dbg =
  Cop
    ( Cstore (Word_int, Assignment),
      [array_indexing log2_size_addr arr ofs dbg; as_naked_int ~dbg newval],
      dbg )

let float_array_set arr ofs newval dbg =
  Cop
    ( Cstore (Double, Assignment),
      [array_indexing log2_size_float arr ofs dbg; newval],
      dbg )

let addr_array_initialize arr ofs newval dbg =
  Cop
    ( Cextcall
        { func = "caml_initialize";
          builtin = false;
          returns = true;
          effects = Arbitrary_effects;
          coeffects = Has_coeffects;
          ty = typ_void;
          alloc = false;
          ty_args = []
        },
      [array_indexing log2_size_addr arr ofs dbg; newval],
      dbg )

(** [zero_extend ~bits dbg e] returns [e] with the most significant
    [arch_bits - bits] bits set to 0 *)
let zero_extend ~bits ~dbg e =
  assert (0 < bits && bits <= arch_bits);
  let mask = Nativeint.pred (Nativeint.shift_left 1n bits) in
  let zero_extend_via_mask e =
    Cop (Cand, [e; natint_const_untagged dbg mask], dbg)
  in
  if bits = arch_bits
  then e
  else
    map_tail
      (function
        | Cop (Cload { memory_chunk; mutability; is_atomic }, args, dbg) as e
          -> (
          let load memory_chunk =
            Cop (Cload { memory_chunk; mutability; is_atomic }, args, dbg)
          in
          match memory_chunk, bits with
          | (Byte_signed | Byte_unsigned), 8 -> load Byte_unsigned
          | (Sixteen_signed | Sixteen_unsigned), 16 -> load Sixteen_unsigned
          | (Thirtytwo_signed | Thirtytwo_unsigned), 32 ->
            load Thirtytwo_unsigned
          | _ -> zero_extend_via_mask e)
        | e -> zero_extend_via_mask e)
      (low_bits ~bits e ~dbg)

let rec sign_extend ~bits ~dbg e =
  assert (0 < bits && bits <= arch_bits);
  let unused_bits = arch_bits - bits in
  let sign_extend_via_shift e =
    asr_const (lsl_const0 e unused_bits dbg) unused_bits dbg
  in
  if bits = arch_bits
  then e
  else
    map_tail
      (fun e ->
        match prefer_or e with
        | (Cconst_int _ | Cconst_natint _) as e ->
          natint_const_untagged dbg
            (Nativeint.shift_right
               (Nativeint.shift_left (const_exn e) unused_bits)
               unused_bits)
        | Cop (Cand, [x; y], _) when is_constant y ->
          and_int (sign_extend ~bits x ~dbg) (sign_extend ~bits y ~dbg) dbg
        | Cop (Cor, [x; y], _) when is_constant y ->
          or_int (sign_extend ~bits x ~dbg) (sign_extend ~bits y ~dbg) dbg
        | Cop (Cxor, [x; y], _) when is_constant y ->
          xor_int (sign_extend ~bits x ~dbg) (sign_extend ~bits y ~dbg) dbg
        | Cop (Cnot, [x], _) -> not_int (sign_extend ~bits x ~dbg) dbg
        | Cop (((Casr | Clsr) as op), [inner; Cconst_int (n, _)], _) as e
          when is_defined_shift n ->
          (* see middle_end/flambda2/z3/sign_extension.py for proof *)
          if n = unused_bits
          then
            match op with
            | Casr -> e
            | Clsr -> asr_const inner unused_bits dbg
            | _ -> assert false
          else if n > unused_bits
          then
            (* sign-extension is a no-op since the top n bits already match *)
            e
          else
            let e = lsl_const0 inner (unused_bits - n) dbg in
            asr_const e unused_bits dbg
        | Cop (Cload { memory_chunk; mutability; is_atomic }, args, dbg) as e
          -> (
          let load memory_chunk =
            Cop (Cload { memory_chunk; mutability; is_atomic }, args, dbg)
          in
          match memory_chunk, bits with
          | (Byte_signed | Byte_unsigned), 8 -> load Byte_signed
          | (Sixteen_signed | Sixteen_unsigned), 16 -> load Sixteen_signed
          | (Thirtytwo_signed | Thirtytwo_unsigned), 32 -> load Thirtytwo_signed
          | _ -> sign_extend_via_shift e)
        | e -> sign_extend_via_shift e)
      (low_bits ~bits e ~dbg)

let unboxed_or_untagged_packed_array_ref arr index dbg ~log2_size_addr
    ~memory_chunk =
  (* N.B. The resulting value will be sign extended by the code generated for a
     [memory_chunk] load if it is an integer. *)
  bind "arr" arr (fun arr ->
      bind "index" index (fun index ->
          Cop
            ( mk_load_mut memory_chunk,
              [array_indexing log2_size_addr arr index dbg],
              dbg )))

let untagged_int8_array_ref =
  unboxed_or_untagged_packed_array_ref ~log2_size_addr:0
    ~memory_chunk:Byte_signed

let untagged_int16_array_ref =
  unboxed_or_untagged_packed_array_ref ~log2_size_addr:1
    ~memory_chunk:Sixteen_signed

let unboxed_int32_array_ref =
  unboxed_or_untagged_packed_array_ref ~log2_size_addr:2
    ~memory_chunk:Thirtytwo_signed

let unboxed_or_untagged_unboxed_product_array_ref ~memory_chunk arr ~array_index
    dbg =
  bind "arr" arr (fun arr ->
      bind "index" array_index (fun index ->
          Cop
            ( mk_load_mut memory_chunk,
              [array_indexing log2_size_addr arr index dbg],
              dbg )))

let untagged_mutable_int8_unboxed_product_array_ref arr ~array_index dbg =
  unboxed_or_untagged_unboxed_product_array_ref ~memory_chunk:Byte_signed arr
    ~array_index dbg

let untagged_mutable_int16_unboxed_product_array_ref arr ~array_index dbg =
  unboxed_or_untagged_unboxed_product_array_ref ~memory_chunk:Sixteen_signed arr
    ~array_index dbg

let unboxed_mutable_int32_unboxed_product_array_ref arr ~array_index dbg =
  unboxed_or_untagged_unboxed_product_array_ref ~memory_chunk:Thirtytwo_signed
    arr ~array_index dbg

let unboxed_or_untagged_mutable_unboxed_product_array_set ~bits arr ~array_index
    ~new_value dbg =
  bind "arr" arr (fun arr ->
      bind "index" array_index (fun index ->
          bind "new_value" new_value (fun new_value ->
              let new_value = sign_extend ~bits new_value ~dbg in
              Cop
                ( Cstore (Word_int, Assignment),
                  [array_indexing log2_size_addr arr index dbg; new_value],
                  dbg ))))

let untagged_mutable_int8_unboxed_product_array_set arr ~array_index ~new_value
    dbg =
  unboxed_or_untagged_mutable_unboxed_product_array_set ~bits:8 arr ~array_index
    ~new_value dbg

let untagged_mutable_int16_unboxed_product_array_set arr ~array_index ~new_value
    dbg =
  unboxed_or_untagged_mutable_unboxed_product_array_set ~bits:16 arr
    ~array_index ~new_value dbg

let unboxed_mutable_int32_unboxed_product_array_set arr ~array_index ~new_value
    dbg =
  unboxed_or_untagged_mutable_unboxed_product_array_set ~bits:32 arr
    ~array_index ~new_value dbg

let unboxed_float32_array_ref =
  unboxed_or_untagged_packed_array_ref ~log2_size_addr:2
    ~memory_chunk:(Single { reg = Float32 })

let unboxed_or_untagged_int_or_int64_or_nativeint_array_ref arr ~array_index dbg
    =
  bind "arr" arr (fun arr ->
      bind "index" array_index (fun index -> naked_int_array_ref arr index dbg))

let unboxed_mask_array_ref arr ~array_index dbg =
  bind "arr" arr (fun arr ->
      bind "index" array_index (fun index ->
          Cop
            ( mk_load_mut Word_mask,
              [array_indexing log2_size_addr arr index dbg],
              dbg )))

let unboxed_or_untagged_packed_array_set arr ~index ~new_value dbg
    ~log2_size_addr ~memory_chunk =
  bind "arr" arr (fun arr ->
      bind "index" index (fun index ->
          store ~dbg memory_chunk Assignment
            ~addr:(array_indexing log2_size_addr arr index dbg)
            ~new_value))

let untagged_int8_array_set =
  unboxed_or_untagged_packed_array_set ~log2_size_addr:0
    ~memory_chunk:Byte_signed

let untagged_int16_array_set =
  unboxed_or_untagged_packed_array_set ~log2_size_addr:1
    ~memory_chunk:Sixteen_signed

let unboxed_int32_array_set =
  unboxed_or_untagged_packed_array_set ~log2_size_addr:2
    ~memory_chunk:Thirtytwo_signed

let unboxed_float32_array_set =
  unboxed_or_untagged_packed_array_set ~log2_size_addr:2
    ~memory_chunk:(Single { reg = Float32 })

let unboxed_or_untagged_int_or_int64_or_nativeint_array_set arr ~index
    ~new_value dbg =
  bind "arr" arr (fun arr ->
      bind "index" index (fun index ->
          bind "new_value" new_value (fun new_value ->
              int_array_set arr index new_value dbg)))

let unboxed_mask_array_set arr ~index ~new_value dbg =
  bind "arr" arr (fun arr ->
      bind "index" index (fun index ->
          bind "new_value" new_value (fun new_value ->
              Cop
                ( Cstore (Word_mask, Assignment),
                  [array_indexing log2_size_addr arr index dbg; new_value],
                  dbg ))))

let get_field_unboxed ~dbg memory_chunk mutability block ~index_in_words =
  if Arch.big_endian && memory_chunk_width_in_bytes memory_chunk <> size_addr
  then
    (* CR layouts v5.1: Properly support big-endian. *)
    Misc.fatal_error
      "Unboxed non-word size integer fields are only supported on \
       little-endian architectures";
  (* CR layouts v5.1: We'll need to vary log2_size_addr among other things to
     efficiently pack small integers *)
  let field_address =
    assert (size_float = size_addr);
    array_indexing log2_size_addr block index_in_words dbg
  in
  Cop
    (Cload { memory_chunk; mutability; is_atomic = false }, [field_address], dbg)

let get_field_computed (imm_or_ptr : Lambda.immediate_or_pointer) mutability
    ~block ~index dbg =
  match imm_or_ptr with
  | Immediate | Gc_ignorable ->
    (* The field is loaded as a naked integer so that the result is in a
       register that the GC ignores. *)
    naked_int_as_val ~dbg
      (Lambda.scannable_class_of_immediate_or_pointer imm_or_ptr)
      (get_field_unboxed ~dbg Word_int mutability block ~index_in_words:index)
  | Pointer ->
    get_field_unboxed ~dbg Word_val mutability block ~index_in_words:index

let set_field_unboxed ~dbg memory_chunk block ~index_in_words newval =
  match memory_chunk with
  | Word_val ->
    Misc.fatal_error "Attempted to set a value via [setfield_unboxed]"
  | memory_chunk ->
    let size_in_bytes = memory_chunk_width_in_bytes memory_chunk in
    (* CR layouts v5.1: Properly support big-endian. *)
    if Arch.big_endian && size_in_bytes <> size_addr
    then
      Misc.fatal_error
        "Unboxed non-word-size fields are only supported on little-endian \
         architectures";
    (* CR layouts v5.1: We will need to vary log2_size_addr, among other things,
       when small fields are efficiently packed. *)
    let field_address =
      array_indexing log2_size_addr block index_in_words dbg
    in
    return_unit dbg
      (store ~dbg memory_chunk Assignment ~addr:field_address ~new_value:newval)

(* String length *)

(* Length of string block *)

let string_length exp dbg =
  bind "str" exp (fun str ->
      let tmp_var = V.create_local "tmp" in
      (* A string header never has reserved (mixed-block) bits set, so the size
         can be read from the unmasked header. *)
      let size = lsr_const (get_header str dbg) 10 dbg in
      Clet
        ( VP.create tmp_var,
          Cop
            ( Csubi,
              [ Cop (Clsl, [size; Cconst_int (log2_size_addr, dbg)], dbg);
                Cconst_int (1, dbg) ],
              dbg ),
          Cop
            ( Csubi,
              [ Cvar tmp_var;
                Cop
                  ( mk_load_mut Byte_unsigned,
                    [Cop (Cadda, [str; Cvar tmp_var], dbg)],
                    dbg ) ],
              dbg ) ))

let bigstring_get_alignment ba idx align dbg =
  bind "ba_data"
    (Cop
       (mk_load_mut Word_out_of_heap_data_pointer, [field_address ba 1 dbg], dbg))
    (fun ba_data ->
      Cop
        ( Cand,
          [ Cconst_int (align - 1, dbg);
            Cop
              ( Creinterpret_cast Int64_of_pointer,
                [Cop (Cadda, [ba_data; idx], dbg)],
                dbg ) ],
          dbg ))

(* Message sending *)

let lookup_tag obj tag dbg =
  bind "tag" tag (fun tag ->
      Cop
        ( Cextcall
            { func = "caml_get_public_method";
              ty = typ_val;
              builtin = false;
              returns = true;
              effects = Arbitrary_effects;
              coeffects = Has_coeffects;
              alloc = false;
              ty_args = []
            },
          [obj; tag],
          dbg ))

let lookup_label obj lab dbg =
  bind "lab" lab (fun lab ->
      let table = Cop (mk_load_mut Word_val, [obj], dbg) in
      addr_array_ref table lab dbg)

module Stub_type = struct
  type t = Cmx_format.Stub_type.t =
    | Val
    | Naked_int64
    | Float
    | Float32
    | Vec128
    | Vec256
    | Vec512
    | Mask

  let of_machtype_component (component : machtype_component) : t =
    match component with
    | Val _ -> Val
    | Naked_int -> Naked_int64
    | Float -> Float
    | Float32 -> Float32
    | Vec128 -> Vec128
    | Vec256 -> Vec256
    | Vec512 -> Vec512
    | Mask -> Mask
    | Out_of_heap_data_pointer | Addr | Code_pointer ->
      Misc.fatal_errorf
        "%s is forbidden in the arity and result of generic functions"
        (string_of_machtype_component component)

  let to_machtype_component (t : t) : machtype_component =
    match t with
    | Val -> Val any_value_class
    | Naked_int64 -> Naked_int
    | Float -> Float
    | Float32 -> Float32
    | Vec128 -> Vec128
    | Vec256 -> Vec256
    | Vec512 -> Vec512
    | Mask -> Mask

  let of_machtype ty = Array.map of_machtype_component ty

  let to_machtype t = Array.map to_machtype_component t

  let to_char (t : t) =
    match t with
    | Val -> 'V'
    | Naked_int64 -> 'I'
    | Float -> 'F'
    | Float32 -> 'S'
    | Vec128 -> 'X'
    | Vec256 -> 'Y'
    | Vec512 -> 'Z'
    | Mask -> 'K'

  let is_value (t : t array) = match t with [| Val |] -> true | _ -> false
end

let stub_type_identifier t =
  String.of_seq (Seq.map Stub_type.to_char (Array.to_seq t))

let unique_arity_identifier (arity : Stub_type.t array list) =
  if List.for_all Stub_type.is_value arity
  then Int.to_string (List.length arity)
  else String.concat "_" (List.map stub_type_identifier arity)

let result_layout_suffix result =
  if Stub_type.is_value result then "" else "_R" ^ stub_type_identifier result

let send_function_name arity result (mode : Cmx_format.return_mode) =
  let res = result_layout_suffix result in
  let suff =
    match mode with Not_alloc_stack -> "" | Maybe_alloc_stack -> "L"
  in
  global_symbol ~ty:typ_code_pointer
    ("caml_send" ^ unique_arity_identifier arity ^ res ^ suff)

let call_cached_method obj tag cache pos args args_type result (apos, mode)
    ~returns dbg =
  (* As for caml_apply, every value argument and result has the same
     [Stub_type.t], to avoid generating excessive numbers of caml_send
     functions. *)
  let stub_args_type = List.map Stub_type.of_machtype args_type in
  let stub_result = Stub_type.of_machtype result in
  Compilenv.need_send_fun stub_args_type stub_result mode;
  let sym = send_function_name stub_args_type stub_result mode in
  Cop
    ( Capply
        { result_type = result; region = apos; callees = Some [sym]; returns },
      Cconst_symbol (sym, dbg) :: obj :: tag :: cache :: pos :: args,
      dbg )

(* Allocation *)

(* CR layouts 5.1: When we pack int8/16/32s/float32s more efficiently, this code
   will need to change. *)
let memory_chunk_size_in_words_for_mixed_block = function
  | Byte_unsigned | Byte_signed | Sixteen_unsigned | Sixteen_signed
  | Thirtytwo_unsigned | Thirtytwo_signed ->
    (* small integers are currently stored using a whole word *)
    1
  | Single _ | Double ->
    (* Float32s are currently stored using a whole word *)
    if size_float <> size_addr
    then
      Misc.fatal_error
        "Unable to compile mixed blocks on a platform where a float is not the \
         same width as a value.";
    1
  | Word_int | Word_static_block | Word_code_pointer
  | Word_out_of_heap_data_pointer | Word_mask | Word_val ->
    1
  | Onetwentyeight_unaligned | Onetwentyeight_aligned -> 2
  | Twofiftysix_unaligned | Twofiftysix_aligned -> 4
  | Fivetwelve_unaligned | Fivetwelve_aligned -> 8

let alloc_generic_set_fn block ofs newval memory_chunk dbg =
  let generic_case () =
    let addr = array_indexing log2_size_addr block ofs dbg in
    store ~dbg memory_chunk Initialization ~addr ~new_value:newval
  in
  match (memory_chunk : Cmm.memory_chunk) with
  | Word_val ->
    (* Values must go through "caml_initialize" *)
    addr_array_initialize block ofs newval dbg
  | Word_int ->
    (* The field may be a value that the GC can ignore, which is stored as a
       naked integer. *)
    let addr = array_indexing log2_size_addr block ofs dbg in
    store ~dbg Word_int Initialization ~addr
      ~new_value:(as_naked_int ~dbg newval)
  | Word_static_block | Word_code_pointer | Word_out_of_heap_data_pointer
  | Word_mask ->
    generic_case ()
  (* Generic cases that may differ under big endian archs *)
  | Single _ | Double | Thirtytwo_unsigned | Thirtytwo_signed
  | Onetwentyeight_unaligned | Onetwentyeight_aligned | Twofiftysix_unaligned
  | Twofiftysix_aligned | Fivetwelve_unaligned | Fivetwelve_aligned ->
    if Arch.big_endian
    then
      Misc.fatal_errorf
        "Fields with memory_chunk %s are not supported on big-endian \
         architectures"
        (Printcmm.chunk memory_chunk);
    generic_case ()
  (* Forbidden cases *)
  | Byte_unsigned | Byte_signed | Sixteen_unsigned | Sixteen_signed ->
    Misc.fatal_errorf
      "Fields with memory_chunk %s are not supported in generic allocations"
      (Printcmm.chunk memory_chunk)

let make_alloc_generic ~strict_init ~block_kind ~mode ~alloc_block_kind dbg tag
    wordsize args args_memory_chunks =
  (* allocs of size 0 must be statically allocated else the Gc will bug *)
  assert (List.compare_length_with args 0 > 0);
  if Cmm.Alloc_mode.is_local mode || wordsize <= Config.max_young_wosize
  then
    let hdr =
      match (mode : Cmm.Alloc_mode.t) with
      | Local -> local_block_header ~block_kind tag wordsize
      | Heap -> block_header ~block_kind tag wordsize
    in
    Cop (Calloc (mode, alloc_block_kind), Cconst_natint (hdr, dbg) :: args, dbg)
  else begin
    (* Note on [strict_init]:

       If we're not in the strict case, we generate a call to [caml_alloc],
       which returns a GC-safe block that we can then initialize field by field,
       computing the field expressions right when needed. Assuming that the set
       of free variables of the field expressions is smaller than the number of
       fields (which is assumed to be the most common case for large
       allocations), this reduces the number of registers to keep live across
       the allocation function, improving compile times and even execution
       times.

       The strict case, however, is for allocations where it is not safe to
       expose the result to the GC before it has been initialized properly. So
       we need to use [caml_alloc_shr_check_gc], which will check for urgent GC
       before allocating the block instead of after, and we need to make sure
       that no GC can occur between the allocation and the initialization. This
       is done by binding the field expressions to variables if they're not
       simple enough, then allocating the block, then patching it using
       constructions that are never going to trigger a GC. *)
    let do_alloc args =
      let id = V.create_local "*alloc*" in
      let rec fill_fields acc idx args memory_chunks =
        match args, memory_chunks with
        | [], [] -> acc
        | e1 :: el, m1 :: ml ->
          let ofs = memory_chunk_size_in_words_for_mixed_block m1 in
          let acc =
            Csequence
              (alloc_generic_set_fn (Cvar id) (int_const dbg idx) e1 m1 dbg, acc)
          in
          fill_fields acc (idx + ofs) el ml
        | _ ->
          Misc.fatal_errorf
            "To_cmm_helpers.make_alloc_generic: mismatched list sizes between \
             fields and memory chunks"
      in
      let caml_alloc_func, caml_alloc_args =
        match block_kind with
        | Regular_block ->
          ( (if strict_init then "caml_alloc_shr_check_gc" else "caml_alloc"),
            [wordsize; tag] )
        | Mixed_block { scannable_prefix } ->
          Mixed_block_support.assert_mixed_block_support ();
          "caml_alloc_mixed_shr_check_gc", [wordsize; tag; scannable_prefix]
      in
      Clet
        ( VP.create id,
          Cop
            ( Cextcall
                { func = caml_alloc_func;
                  ty = typ_val;
                  alloc = true;
                  builtin = false;
                  returns = true;
                  effects = Arbitrary_effects;
                  coeffects = Has_coeffects;
                  ty_args = []
                },
              List.map (fun arg -> Cconst_int (arg, dbg)) caml_alloc_args,
              dbg ),
          fill_fields (Cvar id) 0 args args_memory_chunks )
    in
    let rec bind_args_then_alloc simple_args = function
      | [] -> do_alloc simple_args
      | arg :: args_rev ->
        bind "alloc_arg" arg (fun arg ->
            bind_args_then_alloc (arg :: simple_args) args_rev)
    in
    if strict_init
    then bind_args_then_alloc [] (List.rev args)
    else do_alloc args
  end

let make_alloc ~strict_init ~mode dbg ~tag args =
  make_alloc_generic ~strict_init ~block_kind:Regular_block ~mode dbg tag
    (List.length args) ~alloc_block_kind:Alloc_block_kind_other args
    (List.map (fun _ -> Word_val) args)

let make_float_alloc ~mode dbg ~tag args =
  make_alloc_generic ~strict_init:false ~block_kind:Regular_block ~mode dbg tag
    ~alloc_block_kind:Alloc_block_kind_float
    (List.length args * size_float / size_addr)
    args
    (List.map (fun _ -> Double) args)

let make_closure_alloc ~mode dbg ~tag args args_memory_chunks =
  let size =
    List.fold_left
      (fun acc memory_chunk ->
        acc + memory_chunk_size_in_words_for_mixed_block memory_chunk)
      0 args_memory_chunks
  in
  make_alloc_generic ~strict_init:true ~block_kind:Regular_block ~mode dbg tag
    size args ~alloc_block_kind:Alloc_block_kind_closure args_memory_chunks

let make_mixed_alloc ~strict_init ~mode dbg ~tag ~value_prefix_size args
    args_memory_chunks =
  let size =
    List.fold_left
      (fun ofs memory_chunk ->
        let ok () =
          ofs + memory_chunk_size_in_words_for_mixed_block memory_chunk
        in
        let error situation =
          Misc.fatal_errorf
            "Fields with memory chunk %s are not allowed in %s.@\n\
             value_prefix_size: %d@\n\
             args: @[<v>%a@]@\n\
             chunks: @[<v>%a@]@."
            (Printcmm.chunk memory_chunk)
            situation value_prefix_size
            (Format.pp_print_list Printcmm.expression)
            args
            (Format.pp_print_list Format.pp_print_string)
            (List.map Printcmm.chunk args_memory_chunks)
        in
        if ofs < value_prefix_size
        then
          (* regular scanned part of a block *)
          match memory_chunk with
          | Word_int | Word_static_block | Word_val -> ok ()
          | Byte_unsigned | Byte_signed | Sixteen_unsigned | Sixteen_signed
          | Thirtytwo_unsigned | Thirtytwo_signed | Single _ | Double
          | Onetwentyeight_unaligned | Onetwentyeight_aligned
          | Twofiftysix_unaligned | Twofiftysix_aligned | Fivetwelve_unaligned
          | Fivetwelve_aligned | Word_mask | Word_code_pointer
          | Word_out_of_heap_data_pointer ->
            error "the value prefix of a mixed block"
        else
          (* flat suffix part of the block *)
          match memory_chunk with
          | Word_int | Word_static_block | Word_code_pointer
          | Word_out_of_heap_data_pointer | Word_mask | Thirtytwo_unsigned
          | Thirtytwo_signed | Double | Onetwentyeight_unaligned
          | Onetwentyeight_aligned | Twofiftysix_unaligned | Twofiftysix_aligned
          | Fivetwelve_unaligned | Fivetwelve_aligned | Single _ | Byte_unsigned
          | Byte_signed | Sixteen_unsigned | Sixteen_signed ->
            ok ()
          | Word_val -> error "the flat suffix of a mixed block")
      0 args_memory_chunks
  in
  make_alloc_generic ~strict_init
    ~block_kind:(Mixed_block { scannable_prefix = value_prefix_size })
    ~alloc_block_kind:Alloc_block_kind_other ~mode dbg tag size args
    args_memory_chunks

(* Record application and currying functions *)

let apply_function_name arity result (mode : Cmx_format.return_mode) =
  let res = result_layout_suffix result in
  let suff =
    match mode with
    | Cmx_format.Not_alloc_stack -> ""
    | Cmx_format.Maybe_alloc_stack -> "L"
  in
  "caml_apply" ^ unique_arity_identifier arity ^ res ^ suff

let apply_function_sym arity result mode =
  let arity = List.map Stub_type.of_machtype arity in
  let result = Stub_type.of_machtype result in
  assert (List.length arity > 0);
  Compilenv.need_apply_fun arity result mode;
  global_symbol ~ty:typ_code_pointer (apply_function_name arity result mode)

let tuplify_function_name arity result =
  "caml_tuplify" ^ Int.to_string arity ^ result_layout_suffix result

let curry_function_sym_name function_kind (arity : Stub_type.t array list)
    (result : Stub_type.t array) =
  match function_kind with
  | Lambda.Curried { nlocal } ->
    Compilenv.need_curry_fun function_kind arity result;
    "caml_curry"
    ^ unique_arity_identifier arity
    ^ result_layout_suffix result
    ^ if nlocal > 0 then "L" ^ Int.to_string nlocal else ""
  | Lambda.Tupled ->
    if not (List.for_all Stub_type.is_value arity)
    then
      Misc.fatal_error
        "tuplify_function is currently unsupported if arity contains non-values";
    Compilenv.need_curry_fun function_kind arity result;
    tuplify_function_name (List.length arity) result

let curry_function_sym function_kind arity result =
  global_symbol ~ty:typ_code_pointer
    (curry_function_sym_name function_kind
       (List.map Stub_type.of_machtype arity)
       (Stub_type.of_machtype result))

let fail_if_called_indirectly_name = "caml_fail_if_called_indirectly"

let fail_if_called_indirectly_sym =
  global_symbol ~ty:typ_code_pointer fail_if_called_indirectly_name

(* Big arrays *)

let bigarray_elt_size_in_bytes : Lambda.bigarray_kind -> int = function
  | Pbigarray_unknown -> assert false
  | Pbigarray_float16 -> 2
  | Pbigarray_float32 -> 4
  | Pbigarray_float32_t -> 4
  | Pbigarray_float64 -> 8
  | Pbigarray_sint8 -> 1
  | Pbigarray_uint8 -> 1
  | Pbigarray_sint16 -> 2
  | Pbigarray_uint16 -> 2
  | Pbigarray_int32 -> 4
  | Pbigarray_int64 -> 8
  | Pbigarray_caml_int -> size_int
  | Pbigarray_native_int -> size_int
  | Pbigarray_complex32 -> 8
  | Pbigarray_complex64 -> 16

let bigarray_word_kind : Lambda.bigarray_kind -> memory_chunk = function
  | Pbigarray_unknown -> assert false
  | Pbigarray_float16 -> Sixteen_unsigned
  | Pbigarray_float32 -> Single { reg = Float64 }
  | Pbigarray_float32_t -> Single { reg = Float32 }
  | Pbigarray_float64 -> Double
  | Pbigarray_sint8 -> Byte_signed
  | Pbigarray_uint8 -> Byte_unsigned
  | Pbigarray_sint16 -> Sixteen_signed
  | Pbigarray_uint16 -> Sixteen_unsigned
  | Pbigarray_int32 -> Thirtytwo_signed
  | Pbigarray_int64 -> Word_int
  | Pbigarray_caml_int -> Word_int
  | Pbigarray_native_int -> Word_int
  | Pbigarray_complex32 -> Single { reg = Float64 }
  | Pbigarray_complex64 -> Double

(* Boxed integers *)

let operations_boxed_int (bi : Primitive.boxed_integer) =
  let sym_name =
    match bi with
    | Boxed_nativeint -> caml_nativeint_ops
    | Boxed_int32 -> caml_int32_ops
    | Boxed_int64 -> caml_int64_ops
  in
  global_symbol ~ty:typ_out_of_heap_data_pointer sym_name

let alloc_header_boxed_int (bi : Primitive.boxed_integer) mode dbg =
  match bi with
  | Boxed_nativeint -> alloc_boxedintnat_header mode dbg
  | Boxed_int32 -> alloc_boxedint32_header mode dbg
  | Boxed_int64 -> alloc_boxedint64_header mode dbg

let box_int_gen dbg (bi : Primitive.boxed_integer) mode arg =
  let arg' =
    if bi = Primitive.Boxed_int32
    then
      if big_endian then lsl_const arg 32 dbg else sign_extend ~bits:32 arg ~dbg
    else arg
  in
  Cop
    ( Calloc (mode, Alloc_block_kind_boxed_int bi),
      [ alloc_header_boxed_int bi mode dbg;
        Cconst_symbol (operations_boxed_int bi, dbg);
        arg' ],
      dbg )

let alloc_matches_boxed_int bi ~hdr ~ops =
  match (bi : Primitive.boxed_integer), hdr, ops with
  | Boxed_nativeint, Cconst_natint (hdr, _dbg), Cconst_symbol (sym, _) ->
    (Nativeint.equal hdr boxedintnat_header
    || Nativeint.equal hdr boxedintnat_local_header)
    && String.equal sym.sym_name caml_nativeint_ops
  | Boxed_int32, Cconst_natint (hdr, _dbg), Cconst_symbol (sym, _) ->
    (Nativeint.equal hdr boxedint32_header
    || Nativeint.equal hdr boxedint32_local_header)
    && String.equal sym.sym_name caml_int32_ops
  | Boxed_int64, Cconst_natint (hdr, _dbg), Cconst_symbol (sym, _) ->
    (Nativeint.equal hdr boxedint64_header
    || Nativeint.equal hdr boxedint64_local_header)
    && String.equal sym.sym_name caml_int64_ops
  | (Boxed_nativeint | Boxed_int32 | Boxed_int64), _, _ -> false

let unbox_int dbg bi =
  let default arg =
    let memory_chunk =
      if bi = Primitive.Boxed_int32 then Thirtytwo_signed else Word_int
    in
    Cop
      ( mk_load_immut memory_chunk,
        [Cop (Cadda, [arg; Cconst_int (size_addr, dbg)], dbg)],
        dbg )
  in
  map_tail (function
    | Cop
        ( Calloc _,
          [hdr; ops; Cop (Clsl, [contents; Cconst_int (32, _)], _dbg')],
          _dbg )
      when bi = Primitive.Boxed_int32 && big_endian
           && alloc_matches_boxed_int bi ~hdr ~ops ->
      (* Force sign-extension of low 32 bits *)
      sign_extend ~bits:32 contents ~dbg
    | Cop (Calloc _, [hdr; ops; contents], _dbg)
      when bi = Primitive.Boxed_int32 && (not big_endian)
           && alloc_matches_boxed_int bi ~hdr ~ops ->
      (* Force sign-extension of low 32 bits *)
      sign_extend ~bits:32 contents ~dbg
    | Cop (Calloc _, [hdr; ops; contents], _dbg)
      when alloc_matches_boxed_int bi ~hdr ~ops ->
      contents
    | Cconst_symbol (s, _dbg) as cmm -> (
      match Cmmgen_state.structured_constant_of_sym s.sym_name, bi with
      | Some (Const_nativeint n), Primitive.Boxed_nativeint ->
        natint_const_untagged dbg n
      | Some (Const_int32 n), Primitive.Boxed_int32 ->
        natint_const_untagged dbg (Nativeint.of_int32 n)
      | Some (Const_int64 n), Primitive.Boxed_int64 ->
        natint_const_untagged dbg (Int64.to_nativeint n)
      | _ -> default cmm)
    | cmm -> default cmm)

let bit_count (bi : Primitive.unboxed_or_untagged_integer) =
  match bi with
  | Untagged_int8 -> 8
  | Untagged_int16 -> 16
  | Unboxed_int32 -> 32
  | Unboxed_int64 -> 64
  | Unboxed_nativeint -> size_int * 8
  | Untagged_int -> (size_int * 8) - 1

let make_unsigned_int (bi : Primitive.unboxed_or_untagged_integer) arg dbg =
  zero_extend ~bits:(bit_count bi) arg ~dbg

let unaligned_load_16 ~ptr_out_of_heap ptr idx dbg =
  if Arch.allow_unaligned_access
  then
    Cop
      ( mk_load_mut Sixteen_unsigned,
        [add_int_ptr ~ptr_out_of_heap ptr idx dbg],
        dbg )
  else
    (* The arguments are used once per byte, so they are bound. *)
    bind "idx" idx (fun idx ->
        bind "ptr" ptr (fun ptr ->
            let cconst_int i = Cconst_int (i, dbg) in
            let v1 =
              Cop
                ( mk_load_mut Byte_unsigned,
                  [add_int_ptr ~ptr_out_of_heap ptr idx dbg],
                  dbg )
            in
            let v2 =
              Cop
                ( mk_load_mut Byte_unsigned,
                  (* CR mshinwell/gbury: Refactor this to compute [idx + 1]
                     using [add_int], then use [add_int_ptr] on that. *)
                  [ add_int_ptr ~ptr_out_of_heap
                      (add_int_ptr ~ptr_out_of_heap ptr idx dbg)
                      (cconst_int 1) dbg ],
                  dbg )
            in
            let b1, b2 = if Arch.big_endian then v1, v2 else v2, v1 in
            Cop (Cor, [lsl_int b1 (cconst_int 8) dbg; b2], dbg)))

let unaligned_set_16 ~ptr_out_of_heap ptr idx newval dbg =
  if Arch.allow_unaligned_access
  then
    store ~dbg Sixteen_unsigned Assignment
      ~addr:(add_int_ptr ~ptr_out_of_heap ptr idx dbg)
      ~new_value:newval
  else
    (* The arguments are used once per byte, so they are bound. *)
    bind "newval" newval (fun newval ->
        bind "idx" idx (fun idx ->
            bind "ptr" ptr (fun ptr ->
                let cconst_int i = Cconst_int (i, dbg) in
                let v1 =
                  Cop
                    ( Cand,
                      [Cop (Clsr, [newval; cconst_int 8], dbg); cconst_int 0xFF],
                      dbg )
                in
                let v2 = Cop (Cand, [newval; cconst_int 0xFF], dbg) in
                let b1, b2 = if Arch.big_endian then v1, v2 else v2, v1 in
                Csequence
                  ( store ~dbg Byte_unsigned Assignment
                      ~addr:(add_int_ptr ~ptr_out_of_heap ptr idx dbg)
                      ~new_value:b1,
                    store ~dbg Byte_unsigned Assignment
                      ~addr:
                        (add_int_ptr ~ptr_out_of_heap
                           (add_int_ptr ~ptr_out_of_heap ptr idx dbg)
                           (cconst_int 1) dbg)
                      ~new_value:b2 ))))

let unaligned_load_32 ~ptr_out_of_heap ptr idx dbg =
  if Arch.allow_unaligned_access
  then
    Cop
      ( mk_load_mut Thirtytwo_unsigned,
        [add_int_ptr ~ptr_out_of_heap ptr idx dbg],
        dbg )
  else
    (* The arguments are used once per byte, so they are bound. *)
    bind "idx" idx (fun idx ->
        bind "ptr" ptr (fun ptr ->
            let cconst_int i = Cconst_int (i, dbg) in
            let v1 =
              Cop
                ( mk_load_mut Byte_unsigned,
                  [add_int_ptr ~ptr_out_of_heap ptr idx dbg],
                  dbg )
            in
            let v2 =
              Cop
                ( mk_load_mut Byte_unsigned,
                  [ add_int_ptr ~ptr_out_of_heap
                      (add_int_ptr ~ptr_out_of_heap ptr idx dbg)
                      (cconst_int 1) dbg ],
                  dbg )
            in
            let v3 =
              Cop
                ( mk_load_mut Byte_unsigned,
                  [ add_int_ptr ~ptr_out_of_heap
                      (add_int_ptr ~ptr_out_of_heap ptr idx dbg)
                      (cconst_int 2) dbg ],
                  dbg )
            in
            let v4 =
              Cop
                ( mk_load_mut Byte_unsigned,
                  [ add_int_ptr ~ptr_out_of_heap
                      (add_int_ptr ~ptr_out_of_heap ptr idx dbg)
                      (cconst_int 3) dbg ],
                  dbg )
            in
            let b1, b2, b3, b4 =
              if Arch.big_endian then v1, v2, v3, v4 else v4, v3, v2, v1
            in
            Cop
              ( Cor,
                [ Cop
                    ( Cor,
                      [ lsl_int b1 (cconst_int 24) dbg;
                        lsl_int b2 (cconst_int 16) dbg ],
                      dbg );
                  Cop (Cor, [lsl_int b3 (cconst_int 8) dbg; b4], dbg) ],
                dbg )))

let unaligned_set_32 ~ptr_out_of_heap ptr idx newval dbg =
  if Arch.allow_unaligned_access
  then
    store ~dbg Thirtytwo_unsigned Assignment
      ~addr:(add_int_ptr ~ptr_out_of_heap ptr idx dbg)
      ~new_value:newval
  else
    (* The arguments are used once per byte, so they are bound. *)
    bind "newval" newval (fun newval ->
        bind "idx" idx (fun idx ->
            bind "ptr" ptr (fun ptr ->
                let cconst_int i = Cconst_int (i, dbg) in
                let v1 =
                  Cop
                    ( Cand,
                      [Cop (Clsr, [newval; cconst_int 24], dbg); cconst_int 0xFF],
                      dbg )
                in
                let v2 =
                  Cop
                    ( Cand,
                      [Cop (Clsr, [newval; cconst_int 16], dbg); cconst_int 0xFF],
                      dbg )
                in
                let v3 =
                  Cop
                    ( Cand,
                      [Cop (Clsr, [newval; cconst_int 8], dbg); cconst_int 0xFF],
                      dbg )
                in
                let v4 = Cop (Cand, [newval; cconst_int 0xFF], dbg) in
                let b1, b2, b3, b4 =
                  if Arch.big_endian then v1, v2, v3, v4 else v4, v3, v2, v1
                in
                Csequence
                  ( Csequence
                      ( Cop
                          ( Cstore (Byte_unsigned, Assignment),
                            [add_int_ptr ~ptr_out_of_heap ptr idx dbg; b1],
                            dbg ),
                        Cop
                          ( Cstore (Byte_unsigned, Assignment),
                            [ add_int_ptr ~ptr_out_of_heap
                                (add_int_ptr ~ptr_out_of_heap ptr idx dbg)
                                (cconst_int 1) dbg;
                              b2 ],
                            dbg ) ),
                    Csequence
                      ( Cop
                          ( Cstore (Byte_unsigned, Assignment),
                            [ add_int_ptr ~ptr_out_of_heap
                                (add_int_ptr ~ptr_out_of_heap ptr idx dbg)
                                (cconst_int 2) dbg;
                              b3 ],
                            dbg ),
                        Cop
                          ( Cstore (Byte_unsigned, Assignment),
                            [ add_int_ptr ~ptr_out_of_heap
                                (add_int_ptr ~ptr_out_of_heap ptr idx dbg)
                                (cconst_int 3) dbg;
                              b4 ],
                            dbg ) ) ))))

let unaligned_load_64 ~ptr_out_of_heap ptr idx dbg =
  if Arch.allow_unaligned_access
  then
    Cop (mk_load_mut Word_int, [add_int_ptr ~ptr_out_of_heap ptr idx dbg], dbg)
  else
    (* The arguments are used once per byte, so they are bound. *)
    bind "idx" idx (fun idx ->
        bind "ptr" ptr (fun ptr ->
            let cconst_int i = Cconst_int (i, dbg) in
            let v1 =
              Cop
                ( mk_load_mut Byte_unsigned,
                  [add_int_ptr ~ptr_out_of_heap ptr idx dbg],
                  dbg )
            in
            let v2 =
              Cop
                ( mk_load_mut Byte_unsigned,
                  [ add_int_ptr ~ptr_out_of_heap
                      (add_int_ptr ~ptr_out_of_heap ptr idx dbg)
                      (cconst_int 1) dbg ],
                  dbg )
            in
            let v3 =
              Cop
                ( mk_load_mut Byte_unsigned,
                  [ add_int_ptr ~ptr_out_of_heap
                      (add_int_ptr ~ptr_out_of_heap ptr idx dbg)
                      (cconst_int 2) dbg ],
                  dbg )
            in
            let v4 =
              Cop
                ( mk_load_mut Byte_unsigned,
                  [ add_int_ptr ~ptr_out_of_heap
                      (add_int_ptr ~ptr_out_of_heap ptr idx dbg)
                      (cconst_int 3) dbg ],
                  dbg )
            in
            let v5 =
              Cop
                ( mk_load_mut Byte_unsigned,
                  [ add_int_ptr ~ptr_out_of_heap
                      (add_int_ptr ~ptr_out_of_heap ptr idx dbg)
                      (cconst_int 4) dbg ],
                  dbg )
            in
            let v6 =
              Cop
                ( mk_load_mut Byte_unsigned,
                  [ add_int_ptr ~ptr_out_of_heap
                      (add_int_ptr ~ptr_out_of_heap ptr idx dbg)
                      (cconst_int 5) dbg ],
                  dbg )
            in
            let v7 =
              Cop
                ( mk_load_mut Byte_unsigned,
                  [ add_int_ptr ~ptr_out_of_heap
                      (add_int_ptr ~ptr_out_of_heap ptr idx dbg)
                      (cconst_int 6) dbg ],
                  dbg )
            in
            let v8 =
              Cop
                ( mk_load_mut Byte_unsigned,
                  [ add_int_ptr ~ptr_out_of_heap
                      (add_int_ptr ~ptr_out_of_heap ptr idx dbg)
                      (cconst_int 7) dbg ],
                  dbg )
            in
            let b1, b2, b3, b4, b5, b6, b7, b8 =
              if Arch.big_endian
              then v1, v2, v3, v4, v5, v6, v7, v8
              else v8, v7, v6, v5, v4, v3, v2, v1
            in
            Cop
              ( Cor,
                [ Cop
                    ( Cor,
                      [ Cop
                          ( Cor,
                            [ lsl_int b1 (cconst_int (8 * 7)) dbg;
                              lsl_int b2 (cconst_int (8 * 6)) dbg ],
                            dbg );
                        Cop
                          ( Cor,
                            [ lsl_int b3 (cconst_int (8 * 5)) dbg;
                              lsl_int b4 (cconst_int (8 * 4)) dbg ],
                            dbg ) ],
                      dbg );
                  Cop
                    ( Cor,
                      [ Cop
                          ( Cor,
                            [ lsl_int b5 (cconst_int (8 * 3)) dbg;
                              lsl_int b6 (cconst_int (8 * 2)) dbg ],
                            dbg );
                        Cop (Cor, [lsl_int b7 (cconst_int 8) dbg; b8], dbg) ],
                      dbg ) ],
                dbg )))

let unaligned_set_64 ~ptr_out_of_heap ptr idx newval dbg =
  if Arch.allow_unaligned_access
  then
    Cop
      ( Cstore (Word_int, Assignment),
        [add_int_ptr ~ptr_out_of_heap ptr idx dbg; newval],
        dbg )
  else
    (* The arguments are used once per byte, so they are bound. *)
    bind "newval" newval (fun newval ->
        bind "idx" idx (fun idx ->
            bind "ptr" ptr (fun ptr ->
                let cconst_int i = Cconst_int (i, dbg) in
                let v1 =
                  Cop
                    ( Cand,
                      [ Cop (Clsr, [newval; cconst_int (8 * 7)], dbg);
                        cconst_int 0xFF ],
                      dbg )
                in
                let v2 =
                  Cop
                    ( Cand,
                      [ Cop (Clsr, [newval; cconst_int (8 * 6)], dbg);
                        cconst_int 0xFF ],
                      dbg )
                in
                let v3 =
                  Cop
                    ( Cand,
                      [ Cop (Clsr, [newval; cconst_int (8 * 5)], dbg);
                        cconst_int 0xFF ],
                      dbg )
                in
                let v4 =
                  Cop
                    ( Cand,
                      [ Cop (Clsr, [newval; cconst_int (8 * 4)], dbg);
                        cconst_int 0xFF ],
                      dbg )
                in
                let v5 =
                  Cop
                    ( Cand,
                      [ Cop (Clsr, [newval; cconst_int (8 * 3)], dbg);
                        cconst_int 0xFF ],
                      dbg )
                in
                let v6 =
                  Cop
                    ( Cand,
                      [ Cop (Clsr, [newval; cconst_int (8 * 2)], dbg);
                        cconst_int 0xFF ],
                      dbg )
                in
                let v7 =
                  Cop
                    ( Cand,
                      [Cop (Clsr, [newval; cconst_int 8], dbg); cconst_int 0xFF],
                      dbg )
                in
                let v8 = Cop (Cand, [newval; cconst_int 0xFF], dbg) in
                let b1, b2, b3, b4, b5, b6, b7, b8 =
                  if Arch.big_endian
                  then v1, v2, v3, v4, v5, v6, v7, v8
                  else v8, v7, v6, v5, v4, v3, v2, v1
                in
                Csequence
                  ( Csequence
                      ( Csequence
                          ( Cop
                              ( Cstore (Byte_unsigned, Assignment),
                                [add_int_ptr ~ptr_out_of_heap ptr idx dbg; b1],
                                dbg ),
                            Cop
                              ( Cstore (Byte_unsigned, Assignment),
                                [ add_int_ptr ~ptr_out_of_heap
                                    (add_int_ptr ~ptr_out_of_heap ptr idx dbg)
                                    (cconst_int 1) dbg;
                                  b2 ],
                                dbg ) ),
                        Csequence
                          ( Cop
                              ( Cstore (Byte_unsigned, Assignment),
                                [ add_int_ptr ~ptr_out_of_heap
                                    (add_int_ptr ~ptr_out_of_heap ptr idx dbg)
                                    (cconst_int 2) dbg;
                                  b3 ],
                                dbg ),
                            Cop
                              ( Cstore (Byte_unsigned, Assignment),
                                [ add_int_ptr ~ptr_out_of_heap
                                    (add_int_ptr ~ptr_out_of_heap ptr idx dbg)
                                    (cconst_int 3) dbg;
                                  b4 ],
                                dbg ) ) ),
                    Csequence
                      ( Csequence
                          ( Cop
                              ( Cstore (Byte_unsigned, Assignment),
                                [ add_int_ptr ~ptr_out_of_heap
                                    (add_int_ptr ~ptr_out_of_heap ptr idx dbg)
                                    (cconst_int 4) dbg;
                                  b5 ],
                                dbg ),
                            Cop
                              ( Cstore (Byte_unsigned, Assignment),
                                [ add_int_ptr ~ptr_out_of_heap
                                    (add_int_ptr ~ptr_out_of_heap ptr idx dbg)
                                    (cconst_int 5) dbg;
                                  b6 ],
                                dbg ) ),
                        Csequence
                          ( Cop
                              ( Cstore (Byte_unsigned, Assignment),
                                [ add_int_ptr ~ptr_out_of_heap
                                    (add_int_ptr ~ptr_out_of_heap ptr idx dbg)
                                    (cconst_int 6) dbg;
                                  b7 ],
                                dbg ),
                            Cop
                              ( Cstore (Byte_unsigned, Assignment),
                                [ add_int_ptr ~ptr_out_of_heap
                                    (add_int_ptr ~ptr_out_of_heap ptr idx dbg)
                                    (cconst_int 7) dbg;
                                  b8 ],
                                dbg ) ) ) ))))

let load_chunk ~ptr_out_of_heap chunk ptr idx dbg =
  Cop (mk_load_mut chunk, [add_int_ptr ~ptr_out_of_heap ptr idx dbg], dbg)

let set_chunk ~ptr_out_of_heap chunk ptr idx newval dbg =
  store ~dbg chunk Assignment
    ~addr:(add_int_ptr ~ptr_out_of_heap ptr idx dbg)
    ~new_value:newval

let unaligned_load_f32 = load_chunk (Single { reg = Float32 })

let unaligned_set_f32 = set_chunk (Single { reg = Float32 })

let aligned_load_128 = load_chunk Onetwentyeight_aligned

let aligned_set_128 = set_chunk Onetwentyeight_aligned

let unaligned_load_128 = load_chunk Onetwentyeight_unaligned

let unaligned_set_128 = set_chunk Onetwentyeight_unaligned

let aligned_load_256 = load_chunk Twofiftysix_aligned

let aligned_set_256 = set_chunk Twofiftysix_aligned

let unaligned_load_256 = load_chunk Twofiftysix_unaligned

let unaligned_set_256 = set_chunk Twofiftysix_unaligned

let aligned_load_512 = load_chunk Fivetwelve_aligned

let aligned_set_512 = set_chunk Fivetwelve_aligned

let unaligned_load_512 = load_chunk Fivetwelve_unaligned

let unaligned_set_512 = set_chunk Fivetwelve_unaligned

let load_mask = load_chunk Word_mask

let set_mask = set_chunk Word_mask

let opaque ~ty e dbg = Cop (Copaque ty, [e], dbg)

(* Build an actual switch (ie jump table) *)

type switch_constant_type =
  | Switch_constant_value
  | Switch_constant_naked_int

let make_switch arg cases actions dbg =
  let extract_uconstant = function
    | Cconst_tagged_int (n, _) ->
      Some (Cint (encode_tagged_int n), Switch_constant_value)
    (* A table of naked integers only holds odd ones. *)
    (* CR-someday scannable-classes: Lift this restriction. A table of naked
       integers is loaded as naked integers, so its entries need not be
       values. More switches would then be compiled to tables. *)
    | Cconst_int (n, _) when n land 1 = 1 ->
      Some (Cint (Nativeint.of_int n), Switch_constant_naked_int)
    | Cconst_natint (n, _) when Nativeint.(to_int (logand n one) = 1) ->
      Some (Cint n, Switch_constant_naked_int)
    | Cconst_symbol (({ sym_type = [| Val _ |]; _ } as s), _) ->
      Some (Csymbol_address s, Switch_constant_value)
    | _ -> None
  in
  let extract_affine ~cases ~const_actions =
    let length = Array.length cases in
    if length >= 2
    then
      match const_actions.(cases.(0)), const_actions.(cases.(1)) with
      | Cint v0, Cint v1 ->
        let slope = Nativeint.sub v1 v0 in
        let check i = function
          | Cint v -> v = Nativeint.(add (mul (of_int i) slope) v0)
          | _ -> false
        in
        if
          Misc.Stdlib.Array.for_alli
            (fun i idx -> check i const_actions.(idx))
            cases
        then Some (v0, slope)
        else None
      | _, _ -> None
    else None
  in
  let make_table_lookup ~cases ~const_actions (ty : switch_constant_type) arg
      dbg =
    let table = Compilenv.new_const_symbol () in
    Cmmgen_state.add_constant table
      (Const_table
         ( Local,
           Array.to_list (Array.map (fun act -> const_actions.(act)) cases) ));
    let table_sym = local_symbol ~ty:typ_out_of_heap_data_pointer table in
    let array_ref =
      match ty with
      | Switch_constant_value -> addr_array_ref
      | Switch_constant_naked_int -> naked_int_array_ref
    in
    array_ref (Cconst_symbol (table_sym, dbg)) (tag_int arg dbg) dbg
  in
  let make_affine_computation ~offset ~slope arg dbg =
    (* In case the resulting integers are an affine function of the index, we
       don't emit a table, and just compute the result directly *)
    add_int
      (mul_int arg (natint_const_untagged dbg slope) dbg)
      (natint_const_untagged dbg offset)
      dbg
  in
  let module Classify = struct
    (* The constants of a switch are either all values or all naked integers. *)
    type elt =
      | Not_constant
      | Constant of Cmm.data_item * switch_constant_type
      | Jump of Cmm.exit_label * Cmm.data_item * switch_constant_type

    type array =
      | Init
      | Not_constant
      | Constant_rev of Cmm.data_item list * switch_constant_type
      | Jump_rev of Cmm.exit_label * Cmm.data_item list * switch_constant_type
  end in
  let classify (action, _dbg, _annots) : Classify.elt =
    match action with
    | Cexit (lbl, [arg], []) -> (
      match extract_uconstant arg with
      | None -> Not_constant
      | Some (uconst, ty) -> Jump (lbl, uconst, ty))
    | _ -> (
      match extract_uconstant action with
      | None -> Not_constant
      | Some (uconst, ty) -> Constant (uconst, ty))
  in
  let same_type (ty : switch_constant_type) (ty' : switch_constant_type) =
    match ty, ty' with
    | Switch_constant_value, Switch_constant_value
    | Switch_constant_naked_int, Switch_constant_naked_int ->
      true
    | Switch_constant_value, Switch_constant_naked_int
    | Switch_constant_naked_int, Switch_constant_value ->
      false
  in
  let join (prev : Classify.array) (elt : Classify.elt) : Classify.array =
    match prev, elt with
    | Init, Not_constant -> Not_constant
    | Init, Constant (item, ty) -> Constant_rev ([item], ty)
    | Init, Jump (lbl, item, ty) -> Jump_rev (lbl, [item], ty)
    | Not_constant, _ | _, Not_constant -> Not_constant
    | Constant_rev (items, ty), Constant (item, ty') ->
      if same_type ty ty'
      then Constant_rev (item :: items, ty)
      else Not_constant
    | Jump_rev (lbl, items, ty), Jump (lbl', item, ty') ->
      if Cmm.equal_exit_label lbl lbl' && same_type ty ty'
      then Jump_rev (lbl, item :: items, ty)
      else Not_constant
    | Constant_rev _, Jump _ | Jump_rev _, Constant _ -> Not_constant
  in
  let transl_constant_switch ~items_rev (ty : switch_constant_type) =
    let const_actions = Array.of_list (List.rev items_rev) in
    match extract_affine ~cases ~const_actions with
    | Some (offset, slope) -> (
      let result = make_affine_computation ~offset ~slope arg dbg in
      match ty with
      | Switch_constant_naked_int -> result
      | Switch_constant_value ->
        (* Only integers are in an affine relation. *)
        naked_int_as_tagged_int ~dbg result)
    | None -> make_table_lookup ~cases ~const_actions ty arg dbg
  in
  match
    Array.fold_left
      (fun acc elt -> join acc (classify elt))
      Classify.Init actions
  with
  | Init -> Misc.fatal_error "Empty switch"
  | Not_constant -> Cswitch (arg, cases, actions, dbg)
  | Constant_rev (items_rev, ty) -> transl_constant_switch ~items_rev ty
  | Jump_rev (lbl, items_rev, ty) ->
    Cexit (lbl, [transl_constant_switch ~items_rev ty], [])

module SArgBlocks = struct
  type primitive = operation

  let eqint = Ccmpi Ceq

  let neint = Ccmpi Cne

  let leint = Ccmpi Cle

  let ltint = Ccmpi Clt

  let geint = Ccmpi Cge

  let gtint = Ccmpi Cgt

  type arg = expression

  type test = expression

  (* CR-someday xclerc: make this a record (and likewise the type of
     [StoreExpForSwitch] below). *)
  type act = expression * Debuginfo.t * Branch_annotations.t

  (* The module [SArgBlocks] must conform to the signature `Switch.S`. Since we
     do not need a layout, we use that parameter to provide the debuginfo of the
     switch to [make_if], which does not receive a [loc]. *)
  type layout = Debuginfo.t

  type loc = Debuginfo.t

  (* CR mshinwell: GPR#2294 will fix the Debuginfo here *)

  let make_const dbg i = Cconst_int (i, dbg)

  let make_prim dbg p args = Cop (p, args, dbg)

  let make_offset dbg arg n = add_const arg n dbg

  let make_isout dbg h arg = Cop (Ccmpi Cult, [h; arg], dbg)

  let make_isin dbg h arg = Cop (Ccmpi Cuge, [h; arg], dbg)

  let make_is_nonzero _dbg arg = arg

  let arg_as_test arg = arg

  let make_if dbg cond (ifso, ifso_dbg, ifso_a) (ifnot, ifnot_dbg, ifnot_a) =
    ( Cifthenelse (cond, ifso_dbg, ifso_a, ifso, ifnot_dbg, ifnot_a, ifnot, dbg),
      dbg,
      Branch_annotations.fork_point [ifso_a; ifnot_a] )

  let make_switch dbg (_ : layout) arg cases actions =
    let annots =
      Branch_annotations.fork_point
        (Array.map (fun (_, _, annots) -> annots) actions |> Array.to_list)
    in
    make_switch arg cases actions dbg, dbg, annots

  let bind arg body = bind_with_annotations "switcher" arg body

  let make_catch (_ : layout) (handler, (_ : Debuginfo.t), annots) =
    match handler with
    | Cexit (Lbl i, [], []) -> i, annots, fun e -> e
    | _ ->
      let dbg = Debuginfo.none in
      let i = Lambda.next_raise_count () in
      (* Printf.eprintf "SHARE CMM: %i\n" i ; Printcmm.expression
         Format.str_formatter handler ; Printf.eprintf "%s\n"
         (Format.flush_str_formatter ()) ; *)
      ( i,
        annots,
        fun (body, body_dbg, annots) ->
          ( (match body with
            | Cexit (j, _, _) -> if j = Lbl i then handler else body
            | _ -> ccatch (i, [], body, handler, dbg, false)),
            body_dbg,
            annots ) )

  let make_exit i annots = Cexit (Lbl i, [], []), Debuginfo.none, annots
end

(* cmm store, as sharing as normally been detected in previous phases, we only
   share exits *)
(* Some specific patterns can lead to switches where several cases point to the
   same action, but this action is not an exit (see GPR#1370). The addition of
   the index in the action array as context allows to share them correctly
   without duplication. *)
module StoreExpForSwitch = Switch.CtxStore (struct
  type t = expression * Debuginfo.t * Branch_annotations.t

  type key = Static_label.t option * int

  type context = int

  let with_annotations (expr, dbg, _) annots = expr, dbg, annots

  let make_key index (expr, _, annots) =
    let continuation =
      match expr with Cexit (Lbl i, [], []) -> Some i | _ -> None
    in
    Some ((continuation, index), annots)

  let compare_key (cont, index) (cont', index') =
    match cont, cont' with
    | Some i, Some i' when Static_label.equal i i' -> 0
    | _, _ -> Stdlib.compare index index'
end)

module SwitcherBlocks = Switch.Make (SArgBlocks)

let transl_switch_clambda loc arg index cases =
  let store = StoreExpForSwitch.mk_store () in
  let index = Array.map (fun j -> store.Switch.act_store j cases.(j)) index in
  let n_index = Array.length index in
  let inters = ref []
  and this_high = ref (n_index - 1)
  and this_low = ref (n_index - 1)
  and this_act = ref index.(n_index - 1) in
  for i = n_index - 2 downto 0 do
    let act = index.(i) in
    if act = !this_act
    then decr this_low
    else (
      inters := (!this_low, !this_high, !this_act) :: !inters;
      this_high := i;
      this_low := i;
      this_act := act)
  done;
  inters := (0, !this_high, !this_act) :: !inters;
  match !inters with
  | [_] ->
    let case, _, _ = cases.(0) in
    case
  | inters ->
    bind "switcher" arg (fun a ->
        let body, _, _ =
          SwitcherBlocks.zyva loc loc
            (0, n_index - 1)
            a (Array.of_list inters) store
        in
        body)

let split_arity_for_apply arity args =
  (* Decides whether a caml_applyN needs to be split. If N <= max_arity, then
     keep caml_apply as is; otherwise, split at caml_apply[max_arity] *)
  let max_arity = Lambda.max_arity () in
  if List.compare_length_with arity max_arity <= 0
  then (arity, args), None
  else
    let a1, a2 = Misc.Stdlib.List.split_at max_arity arity in
    let args1, args2 = Misc.Stdlib.List.split_at max_arity args in
    (a1, args1), Some (a2, args2)

let call_caml_apply ty args_type mut clos args pos mode ~returns dbg =
  let really_call_caml_apply clos args =
    (* The caml_apply function treats every value argument and result alike (see
       [Stub_type]), to avoid generating excessive numbers of caml_apply
       functions. *)
    let sym = apply_function_sym args_type ty mode in
    let cargs = (Cconst_symbol (sym, dbg) :: args) @ [clos] in
    Cop
      ( Capply { result_type = ty; region = pos; callees = Some [sym]; returns },
        cargs,
        dbg )
  in
  if !Oxcaml_flags.caml_apply_inline_fast_path
  then
    (* Generate the following expression:
     *  (if (= clos.arity N)
     *      (app clos.direct a1 ... aN clos)
     *      (app caml_applyN a1 .. aN clos)
     *)
    (* CR-someday gyorsh: in the [else] case above, call another version of
       caml_applyN that has only the cold path. *)
    bind_list "arg" args (fun args ->
        bind "fun" clos (fun clos ->
            Cifthenelse
              ( Cop
                  ( Ccmpi Ceq,
                    [ Cop
                        ( Casr,
                          [ get_field_gen_given_memory_chunk Word_int mut clos 1
                              dbg;
                            Cconst_int (pos_arity_in_closinfo, dbg) ],
                          dbg );
                      Cconst_int (List.length args_type, dbg) ],
                    dbg ),
                dbg,
                Branch_annotations.default,
                Cop
                  ( Capply
                      { result_type = ty;
                        region = pos;
                        callees = None;
                        returns
                      },
                    (get_field_codepointer mut clos 2 dbg :: args) @ [clos],
                    dbg ),
                dbg,
                Branch_annotations.default,
                really_call_caml_apply clos args,
                dbg )))
  else really_call_caml_apply clos args

(* CR mshinwell: These will be filled in by later pull requests. *)
let placeholder_dbg () = Debuginfo.none

let maybe_reset_current_region ~dbg ~body_tail ~body_nontail old_region =
  Cifthenelse
    ( Cop (Ccmpi Ceq, [old_region; Cop (Cbeginregion, [], dbg ())], dbg ()),
      dbg (),
      Branch_annotations.default,
      body_tail,
      dbg (),
      Branch_annotations.default,
      (let res = V.create_local "result" in
       Clet
         ( VP.create res,
           body_nontail,
           Csequence (Cop (Cendregion, [old_region], dbg ()), Cvar res) )),
      dbg () )

let apply_or_call_caml_apply result arity mut clos args pos mode ~returns dbg =
  match arity with
  | [_] ->
    bind "fun" clos (fun clos ->
        Cop
          ( Capply
              { result_type = result; region = pos; callees = None; returns },
            (get_field_codepointer mut clos 0 dbg :: args) @ [clos],
            dbg ))
  | _ -> call_caml_apply result arity mut clos args pos mode ~returns dbg

let rec might_split_call_caml_apply ?old_region result arity mut clos args pos
    mode ~returns dbg =
  match split_arity_for_apply arity args with
  | (arity, args), None -> (
    match old_region with
    | None ->
      apply_or_call_caml_apply result arity mut clos args pos mode ~returns dbg
    | Some old_region ->
      maybe_reset_current_region ~dbg:placeholder_dbg
        ~body_tail:
          (apply_or_call_caml_apply result arity mut clos args pos mode ~returns
             dbg)
        ~body_nontail:
          (apply_or_call_caml_apply result arity mut clos args Rc_normal
             Cmx_format.Maybe_alloc_stack ~returns dbg)
        old_region)
  | (arity, args), Some (arity', args') -> (
    let body old_region =
      bind "result"
        (call_caml_apply typ_val arity mut clos args Rc_normal
           Cmx_format.Maybe_alloc_stack ~returns:true dbg) (fun clos ->
          might_split_call_caml_apply ?old_region result arity' mut clos args'
            pos mode ~returns dbg)
    in
    (* When splitting [caml_applyM] into [caml_applyN] and [caml_applyK] it is
       possible for [caml_applyN] to allocate on the local stack. If we are not
       careful the region might be closed once [caml_applyN] returns, which
       could produce a segfault or make subsequent loads read bad data.

       To avoid doing that, when splitting a [caml_apply], we check before
       calling the last [caml_apply] if we allocated on the local stack; and if
       so, we close the region ourselves afterwards, as is already done inside
       [caml_apply]. *)
    match old_region, mode with
    | None, Cmx_format.Not_alloc_stack when Config.stack_allocation ->
      let dbg = placeholder_dbg in
      bind "region"
        (Cop (Cbeginregion, [], dbg ()))
        (fun region -> body (Some region))
    | _ -> body old_region)

let generic_apply mut clos args args_type result (pos, mode) ~returns dbg =
  might_split_call_caml_apply result args_type mut clos args pos mode ~returns
    dbg

let send kind met obj args args_type result akind ~returns dbg =
  let call_met obj args args_type clos =
    (* met is never a simple expression, so it never gets turned into an
       Immutable load *)
    generic_apply Asttypes.Mutable clos (obj :: args) (typ_val :: args_type)
      result akind ~returns dbg
  in
  bind "obj" obj (fun obj ->
      match (kind : Lambda.meth_kind), args, args_type with
      | Self, _, _ ->
        bind "met" (lookup_label obj met dbg) (call_met obj args args_type)
      | Cached, cache :: pos :: args, _ :: _ :: args_type ->
        call_cached_method obj met cache pos args args_type result akind
          ~returns dbg
      | _ -> bind "met" (lookup_tag obj met dbg) (call_met obj args args_type))

(*
 * CAMLprim value caml_cache_public_method (value meths, value tag,
 *                                          value *cache)
 * {
 *   int li = 3, hi = Field(meths,0), mi;
 *   while (li < hi) { // no need to check the 1st time
 *     mi = ((li+hi) >> 1) | 1;
 *     if (tag < Field(meths,mi)) hi = mi-2;
 *     else li = mi;
 *   }
 *   *cache = (li-3)*sizeof(value)+1;
 *   return Field (meths, li-1);
 * }
 *)

let cache_public_method meths tag cache dbg =
  let cconst_int i = Cconst_int (i, dbg) in
  let found_cont = Lambda.next_raise_count () in
  let result_label_index = V.create_local "*result_index*" in
  let result = V.create_local "*result*" in
  let found_expr =
    (* We need to store in the cache and return the offset, in bytes, of the
       label we found, compared to the first label (not the start of the array),
       and add one to make it scannable. So from the label index in the method
       array, we shift by [log2_size_addr] to get an offset in bytes, add one
       for tagging, and subtract [3 * size_addr] which is the offset of the
       first label. *)
    Clet
      ( VP.create result,
        Cop
          ( Caddi,
            [ lsl_const (Cvar result_label_index) log2_size_addr dbg;
              cconst_int (1 - (3 * size_addr)) ],
            dbg ),
        Csequence
          ( Cop (Cstore (Word_int, Assignment), [cache; Cvar result], dbg),
            Cvar result ) )
  in
  let loop_cont = Lambda.next_raise_count () in
  let li = V.create_local "*li*" in
  let hi = V.create_local "*hi*" in
  let mi = V.create_local "*mi*" in
  let check_cont = Lambda.next_raise_count () in
  let check_li = V.create_local "*check_li*" in
  let check_hi = V.create_local "*check_hi*" in
  let check_expr =
    (* Here we check whether the interval [li; hi] is a singleton, and exit the
       loop if so. *)
    Cifthenelse
      ( Cop (Ccmpi Cge, [Cvar check_li; Cvar check_hi], dbg),
        dbg,
        Branch_annotations.default,
        Cexit (Lbl found_cont, [Cvar check_li], []),
        dbg,
        Branch_annotations.default,
        Cexit (Lbl loop_cont, [Cvar check_li; Cvar check_hi], []),
        dbg )
  in
  let dichotomy_expr =
    Clet
      ( VP.create mi,
        Cop
          ( Cor,
            [ Cop
                (Clsr, [Cop (Caddi, [Cvar li; Cvar hi], dbg); cconst_int 1], dbg);
              cconst_int 1 ],
            dbg ),
        Cifthenelse
          ( Cop
              ( Ccmpi Clt,
                [ as_naked_int ~dbg tag;
                  Cop
                    ( mk_load_mut Word_int,
                      [ Cop
                          ( Cadda,
                            [meths; lsl_const (Cvar mi) log2_size_addr dbg],
                            dbg ) ],
                      dbg ) ],
                dbg ),
            dbg,
            Branch_annotations.default,
            (* tag < a.(mi) : interval is now [ li; mi - 2 ] *)
            Cexit
              ( Lbl check_cont,
                [Cvar li; Cop (Csubi, [Cvar mi; cconst_int 2], dbg)],
                [] ),
            dbg,
            Branch_annotations.default,
            (* tag >= a.(mi) : interval is now [ mi; hi ] *)
            Cexit (Lbl check_cont, [Cvar mi; Cvar hi], []),
            dbg ) )
  in
  let loop_body =
    ccatch
      ( check_cont,
        [VP.create check_li, typ_naked_int; VP.create check_hi, typ_naked_int],
        dichotomy_expr,
        check_expr,
        dbg,
        false )
  in
  let li_vp = VP.create li in
  let hi_vp = VP.create hi in
  ccatch
    ( found_cont,
      [VP.create result_label_index, typ_naked_int],
      Ccatch
        ( Recursive,
          [ { label = loop_cont;
              params = [li_vp, typ_naked_int; hi_vp, typ_naked_int];
              body = loop_body;
              dbg;
              is_cold = false
            } ],
          (* Start the first iteration of the loop *)
          Cexit
            ( Lbl loop_cont,
              [cconst_int 3; Cop (mk_load_mut Word_int, [meths], dbg)],
              [] ) ),
      found_expr,
      dbg,
      false )

let placeholder_fun_dbg ~human_name:_ = Debuginfo.none

(* Generate an application function:
 *  (defun caml_applyN (a1 ... aN clos)
 *    (if (= clos.arity N)
 *      (app clos.direct a1 ... aN clos)
 *      (let (clos1 (app clos.code a1 clos)
 *            clos2 (app clos1.code a2 clos)
 *            ...
 *            closN-1 (app closN-2.code aN-1 closN-2))
 *        (app closN-1.code aN closN-1))))
 *)

let apply_function_body arity result (mode : Cmx_format.return_mode) =
  let dbg = placeholder_dbg in
  let args = List.map (fun _ -> V.create_local "arg") arity in
  let clos = V.create_local "clos" in
  (* In the slowpath, a region is necessary in case the initial applications do
     local allocations *)
  let region =
    if not Config.stack_allocation
    then None
    else
      match mode with
      | Cmx_format.Not_alloc_stack -> Some (V.create_local "region")
      | Cmx_format.Maybe_alloc_stack -> None
  in
  let rec app_fun clos args =
    match args with
    | [] -> Misc.fatal_error "apply_function_body for empty arity"
    | [arg] -> (
      let app =
        Cop
          ( Capply
              { result_type = result;
                region = Rc_normal;
                callees = None;
                returns = true
              },
            (* The code pointer and closure info of a closure are write-once;
               reading them immutably is correct and lets the debugger describe
               the call target (and closure projections) for call sites. *)
            [ get_field_codepointer Asttypes.Immutable (Cvar clos) 0 (dbg ());
              Cvar arg;
              Cvar clos ],
            dbg () )
      in
      match region with
      | None -> app
      | Some region ->
        (* To preserve tail-call behaviour, we do a runtime check whether
           anything has been allocated in [region]. If not, then we can do a
           direct tail call without waiting to end the region afterwards. *)
        maybe_reset_current_region ~dbg ~body_tail:app ~body_nontail:app
          (Cvar region))
    | arg :: args ->
      let newclos = V.create_local "clos" in
      Clet
        ( VP.create newclos,
          Cop
            ( Capply
                { result_type = typ_val;
                  region = Rc_normal;
                  callees = None;
                  returns = true
                },
              [ get_field_codepointer Asttypes.Immutable (Cvar clos) 0 (dbg ());
                Cvar arg;
                Cvar clos ],
              dbg () ),
          app_fun newclos args )
  in
  let code =
    match region with
    | None -> app_fun clos args
    | Some reg ->
      Clet (VP.create reg, Cop (Cbeginregion, [], dbg ()), app_fun clos args)
  in
  let all_args = args @ [clos] in
  ( args,
    clos,
    if List.compare_length_with arity 1 = 0
    then code
    else
      Cifthenelse
        ( Cop
            ( Ccmpi Ceq,
              [ Cop
                  ( Casr,
                    [ get_field_gen_given_memory_chunk Word_int
                        Asttypes.Immutable (Cvar clos) 1 (dbg ());
                      Cconst_int (pos_arity_in_closinfo, dbg ()) ],
                    dbg () );
                Cconst_int (List.length arity, dbg ()) ],
              dbg () ),
          dbg (),
          Branch_annotations.default,
          Cop
            ( Capply
                { result_type = result;
                  region = Rc_normal;
                  callees = None;
                  returns = true
                },
              get_field_codepointer Asttypes.Immutable (Cvar clos) 2 (dbg ())
              :: List.map (fun s -> Cvar s) all_args,
              dbg () ),
          dbg (),
          Branch_annotations.default,
          code,
          dbg () ) )

let send_function (arity, result, mode) =
  let dbg = placeholder_dbg in
  let cconst_int i = Cconst_int (i, dbg ()) in
  let arity_machtype = List.map Stub_type.to_machtype arity in
  let result_machtype = Stub_type.to_machtype result in
  let args, clos', body =
    apply_function_body (typ_val :: arity_machtype) result_machtype mode
  in
  let cache = V.create_local "cache"
  and pos = V.create_local "pos"
  and obj = List.hd args
  and tag = V.create_local "tag" in
  let clos =
    let cache = Cvar cache
    and obj = Cvar obj
    and tag = Cvar tag
    and pos = Cvar pos in
    let meths = V.create_local "meths" and cached = V.create_local "cached" in
    let real = V.create_local "real" in
    let mask =
      get_field_gen_given_memory_chunk Word_int Asttypes.Mutable (Cvar meths) 1
        (dbg ())
    in
    let cache_ptr = V.create_local "cache_ptr" in
    let cache_ptr_cvar = Cvar cache_ptr in
    let cache_ptr_expr = array_indexing log2_size_addr cache pos (dbg ()) in
    let cached_pos = Cvar cached in
    let tag_pos =
      Cop
        ( Cadda,
          [ Cop (Cadda, [Cvar meths; cached_pos], dbg ());
            cconst_int ((3 * size_addr) - 1) ],
          dbg () )
    in
    let tag' = Cop (mk_load_mut Word_int, [tag_pos], dbg ()) in
    Clet
      ( VP.create meths,
        Cop (mk_load_mut Word_val, [obj], dbg ()),
        Clet
          ( VP.create cache_ptr,
            cache_ptr_expr,
            Clet
              ( VP.create cached,
                Cop
                  ( Cand,
                    [Cop (mk_load_mut Word_int, [cache_ptr_cvar], dbg ()); mask],
                    dbg () ),
                Clet
                  ( VP.create real,
                    Cifthenelse
                      ( Cop
                          ( Ccmpi Cne,
                            [tag'; as_naked_int ~dbg:(dbg ()) tag],
                            dbg () ),
                        dbg (),
                        Branch_annotations.default,
                        cache_public_method (Cvar meths) tag cache_ptr_cvar
                          (dbg ()),
                        dbg (),
                        Branch_annotations.default,
                        cached_pos,
                        dbg () ),
                    Cop
                      ( mk_load_mut Word_val,
                        [ Cop
                            ( Cadda,
                              [ Cop (Cadda, [Cvar meths; Cvar real], dbg ());
                                cconst_int ((2 * size_addr) - 1) ],
                              dbg () ) ],
                        dbg () ) ) ) ) )
  in
  let body = Clet (VP.create clos', clos, body) in
  let fun_name = send_function_name arity result mode in
  let fun_args =
    [obj, typ_val; tag, typ_tagged_int; cache, typ_val; pos, typ_tagged_int]
    @ List.combine (List.tl args) arity_machtype
  in
  let fun_dbg = placeholder_fun_dbg ~human_name:fun_name in
  Cfunction
    { fun_name;
      fun_args = List.map (fun (arg, ty) -> VP.create arg, ty) fun_args;
      fun_body = body;
      fun_codegen_options = [];
      fun_dbg;
      fun_poll = Default_poll;
      fun_ret_type = result_machtype
    }

let apply_function (arity, result, mode) =
  let arity_machtype = List.map Stub_type.to_machtype arity in
  let result_machtype = Stub_type.to_machtype result in
  let args, clos, body =
    apply_function_body arity_machtype result_machtype mode
  in
  let all_args = List.combine args arity_machtype @ [clos, typ_val] in
  let fun_name =
    global_symbol ~ty:typ_code_pointer (apply_function_name arity result mode)
  in
  let fun_dbg = placeholder_fun_dbg ~human_name:fun_name in
  Cfunction
    { fun_name;
      fun_args = List.map (fun (arg, ty) -> VP.create arg, ty) all_args;
      fun_body = body;
      fun_codegen_options = [];
      fun_dbg;
      fun_poll = Default_poll;
      fun_ret_type = result_machtype
    }

(* Generate tuplifying functions:
 *    (defun caml_tuplifyN (arg clos)
 *      (app clos.direct #0(arg) ... #N-1(arg) clos))
 *)

let tuplify_function arity return =
  if not (List.for_all Stub_type.is_value arity)
  then
    (* CR layouts-mixed-tuplify: eventually, we should support mixed tuplified
       functions *)
    Misc.fatal_error
      "tuplify_function is currently unsupported if arity contains non-values";
  let arity = List.length arity in
  let dbg = placeholder_dbg in
  let arg = V.create_local "arg" in
  let clos = V.create_local "clos" in
  let rec access_components i =
    if i >= arity
    then []
    else
      get_field_gen Asttypes.Mutable (Cvar arg) i (dbg ())
      :: access_components (i + 1)
  in
  let fun_name =
    global_symbol ~ty:typ_code_pointer (tuplify_function_name arity return)
  in
  let return = Stub_type.to_machtype return in
  let fun_dbg = placeholder_fun_dbg ~human_name:fun_name in
  Cfunction
    { fun_name;
      fun_args = [VP.create arg, typ_val; VP.create clos, typ_val];
      fun_body =
        Cop
          ( Capply
              { result_type = return;
                region = Rc_normal;
                callees = None;
                returns = true
              },
            (* The closure code pointer is write-once; see
               [apply_function_body]. *)
            get_field_codepointer Asttypes.Immutable (Cvar clos) 2 (dbg ())
            :: access_components 0
            @ [Cvar clos],
            dbg () );
      fun_codegen_options = [];
      fun_dbg;
      fun_poll = Default_poll;
      fun_ret_type = return
    }

(* Generate currying functions:
 *
 *   (defun caml_curryN (arg clos)
 *      (alloc HDR caml_curryN_1 <arity (N-1)> caml_curry_N_1_app arg clos))
 *   (defun caml_curryN_1 (arg clos)
 *      (alloc HDR caml_curryN_2 <arity (N-2)> caml_curry_N_2_app arg clos))
 *   ...
 *   (defun caml_curryN_N-1 (arg clos)
 *      (let (closN-2 clos.vars[1]
 *            closN-3 closN-2.vars[1]
 *            ...
 *            clos1 clos2.vars[1]
 *            clos clos1.vars[1])
 *        (app clos.direct
 *             clos1.vars[0] ... closN-2.vars[0] clos.vars[0] arg clos)))
 *
 * Special "shortcut" functions are also generated to handle the case where a
 * partially applied function is applied to all remaining arguments in one go.
 *
 *   (defun caml_curry_N_1_app (arg2 ... argN clos)
 *     (let clos' clos.vars[1]
 *        (app clos'.direct clos.vars[0] arg2 ... argN clos')))
 *
 * Those shortcuts may lead to a quadratic number of application primitives
 * being generated in the worst case, which resulted in linking time blowup in
 * practice (PR#5933), so we only generate and use them when below a fixed arity
 * 'max_arity_optimized'. *)

let max_arity_optimized = 15

let ints_per_float = size_float / Arch.size_int

let ints_per_vec128 = size_vec128 / Arch.size_int

let ints_per_vec256 = size_vec256 / Arch.size_int

let ints_per_vec512 = size_vec512 / Arch.size_int

let stub_type_stored_size t =
  Array.fold_left
    (fun cur c ->
      match (c : Stub_type.t) with
      | Val | Naked_int64 -> cur + 1
      | Float -> cur + ints_per_float
      | Float32 ->
        (* Float32 slots still take up a full word *)
        cur + 1
      | Vec128 -> cur + ints_per_vec128
      | Vec256 -> cur + ints_per_vec256
      | Vec512 -> cur + ints_per_vec512
      | Mask -> cur + 1)
    0 t

let stub_type_non_scanned_size t =
  Array.fold_left
    (fun cur c ->
      match (c : Stub_type.t) with
      | Val -> cur
      | Naked_int64 -> cur + 1
      | Float -> cur + ints_per_float
      | Float32 ->
        (* Float32 slots still take up a full word *)
        cur + 1
      | Vec128 -> cur + ints_per_vec128
      | Vec256 -> cur + ints_per_vec256
      | Vec512 -> cur + ints_per_vec512
      | Mask -> cur + 1)
    0 t

let make_tuple l = match l with [e] -> e | _ -> Ctuple l

let tuple_field exp ~component_tys n dbg =
  Cop (Ctuple_field (n, component_tys), [exp], dbg)

let value_slot_given_stub_type vs =
  let non_scanned, scanned =
    List.partition
      (fun (_, c) ->
        match (c : Stub_type.t) with
        | Naked_int64 | Float | Float32 | Vec128 | Vec256 | Vec512 | Mask ->
          true
        | Val -> false)
      vs
  in
  List.map (fun (v, _) -> Cvar v) (non_scanned @ scanned)

let read_from_closure_given_stub_type t clos base_offset dbg =
  let load chunk offset =
    (* Closure value slots are write-once (a partial-application closure is
       never back-patched), so these reads are immutable. Besides being correct,
       this lets the debugger describe the recovered arguments as projections of
       the closure for call site information. *)
    Cop (mk_load_immut chunk, [field_address clos offset dbg], dbg)
  in
  let _, l =
    List.fold_left_map
      (fun (non_scanned_pos, scanned_pos) c ->
        match (c : Stub_type.t) with
        | Naked_int64 ->
          (non_scanned_pos + 1, scanned_pos), load Word_int non_scanned_pos
        | Float ->
          ( (non_scanned_pos + ints_per_float, scanned_pos),
            load Double non_scanned_pos )
        | Float32 ->
          (* Float32 slots still take up a full word *)
          ( (non_scanned_pos + 1, scanned_pos),
            load (Single { reg = Float32 }) non_scanned_pos )
          (* SIMD vectors stored in closures might not be aligned. *)
        | Vec128 ->
          ( (non_scanned_pos + ints_per_vec128, scanned_pos),
            load Onetwentyeight_unaligned non_scanned_pos )
        | Vec256 ->
          ( (non_scanned_pos + ints_per_vec256, scanned_pos),
            load Twofiftysix_unaligned non_scanned_pos )
        | Vec512 ->
          ( (non_scanned_pos + ints_per_vec512, scanned_pos),
            load Fivetwelve_unaligned non_scanned_pos )
        | Mask ->
          (non_scanned_pos + 1, scanned_pos), load Word_mask non_scanned_pos
        | Val -> (non_scanned_pos, scanned_pos + 1), load Word_val scanned_pos)
      (base_offset, base_offset + stub_type_non_scanned_size t)
      (Array.to_list t)
  in
  make_tuple l

let curry_clos_has_nary_application ~narity n =
  narity <= max_arity_optimized && n < narity - 1

let rec make_curry_apply result narity args_type args clos n =
  let dbg = placeholder_dbg in
  match args_type with
  | [] ->
    Cop
      ( Capply
          { result_type = Stub_type.to_machtype result;
            region = Rc_normal;
            callees = None;
            returns = true
          },
        (* Code pointer and chain links of a partial-application closure are
           write-once; reading them immutably lets the debugger describe the
           call target and the recovered arguments as closure projections. *)
        (get_field_codepointer Asttypes.Immutable (Cvar clos) 2 (dbg ()) :: args)
        @ [Cvar clos],
        dbg () )
  | arg_type :: args_type ->
    let newclos = V.create_local "clos" in
    let arg_pos = if curry_clos_has_nary_application ~narity n then 3 else 2 in
    let clos_pos = arg_pos + stub_type_stored_size arg_type in
    Clet
      ( VP.create newclos,
        get_field_gen Asttypes.Immutable (Cvar clos) clos_pos (dbg ()),
        make_curry_apply result narity args_type
          (read_from_closure_given_stub_type arg_type (Cvar clos) arg_pos
             (dbg ())
          :: args)
          newclos (n - 1) )

let final_curry_function nlocal arity result =
  let last_arg = V.create_local "arg" in
  let last_clos = V.create_local "clos" in
  let narity = List.length arity in
  let fun_name =
    global_symbol ~ty:typ_code_pointer
      (curry_function_sym_name (Lambda.Curried { nlocal }) arity result
      ^ "_"
      ^ Int.to_string (narity - 1))
  in
  let args_type = List.rev arity in
  let fun_dbg = placeholder_fun_dbg ~human_name:fun_name in
  Cfunction
    { fun_name;
      fun_args =
        [ VP.create last_arg, Stub_type.to_machtype (List.hd args_type);
          VP.create last_clos, typ_val ];
      fun_body =
        make_curry_apply result narity (List.tl args_type) [Cvar last_arg]
          last_clos (narity - 1);
      fun_codegen_options = [];
      fun_dbg;
      fun_poll = Default_poll;
      fun_ret_type = Stub_type.to_machtype result
    }

let intermediate_curry_functions ~nlocal ~arity result =
  let name1 =
    curry_function_sym_name (Lambda.Curried { nlocal }) arity result
  in
  let narity = List.length arity in
  let dbg = placeholder_dbg in
  let rec loop accumulated_args remaining_args num =
    match remaining_args with
    | [] -> Misc.fatal_error "Empty arity for [intermediate_curry_functions]"
    | [_] -> [final_curry_function nlocal arity result]
    | arg_type :: remaining_args ->
      let name2 = if num = 0 then name1 else name1 ^ "_" ^ Int.to_string num in
      let clos = V.create_local "clos" in
      let args =
        List.init (Array.length arg_type) (fun i ->
            V.create_local "arg", arg_type.(i))
      in
      let fun_dbg = placeholder_fun_dbg ~human_name:name2 in
      let mode : Cmm.Alloc_mode.t =
        if num >= narity - nlocal then Local else Heap
      in
      let has_nary = curry_clos_has_nary_application ~narity (num + 1) in
      let function_slot_size = if has_nary then 3 else 2 in
      Cfunction
        { fun_name = global_symbol ~ty:typ_code_pointer name2;
          fun_args =
            List.map
              (fun (arg, t) ->
                VP.create arg, [| Stub_type.to_machtype_component t |])
              args
            @ [VP.create clos, typ_val];
          fun_body =
            Cop
              ( Calloc (mode, Alloc_block_kind_closure),
                [ alloc_closure_header ~mode
                    (function_slot_size + stub_type_stored_size arg_type + 1)
                    (dbg ());
                  Cconst_symbol
                    ( global_symbol ~ty:typ_code_pointer
                        (name1 ^ "_" ^ Int.to_string (num + 1)),
                      dbg () );
                  Cconst_natint
                    ( pack_closure_info
                        ~arity:(if has_nary then narity - num - 1 else 1)
                        ~startenv:
                          (function_slot_size
                          + stub_type_non_scanned_size arg_type)
                        ~is_last:true,
                      dbg () ) ]
                @ (if has_nary
                   then
                     [ Cconst_symbol
                         ( global_symbol ~ty:typ_code_pointer
                             (name1 ^ "_" ^ Int.to_string (num + 1) ^ "_app"),
                           dbg () ) ]
                   else [])
                @ value_slot_given_stub_type args
                @ [Cvar clos],
                dbg () );
          fun_codegen_options = [];
          fun_dbg;
          fun_poll = Default_poll;
          fun_ret_type = typ_val
        }
      ::
      (if has_nary
       then
         let direct_args =
           List.mapi
             (fun i ty ->
               V.create_local (Printf.sprintf "arg%d" (i + num + 2)), ty)
             remaining_args
         in
         let fun_args =
           List.map
             (fun (arg, ty) -> VP.create arg, Stub_type.to_machtype ty)
             direct_args
           @ [VP.create clos, typ_val]
         in
         let fun_name =
           global_symbol ~ty:typ_code_pointer
             (name1 ^ "_" ^ Int.to_string (num + 1) ^ "_app")
         in
         let fun_dbg = placeholder_fun_dbg ~human_name:fun_name in
         let cf =
           Cfunction
             { fun_name;
               fun_args;
               fun_body =
                 make_curry_apply result narity
                   (arg_type :: accumulated_args)
                   (List.map (fun (arg, _) -> Cvar arg) direct_args)
                   clos (num + 1);
               fun_codegen_options = [];
               fun_dbg;
               fun_poll = Default_poll;
               fun_ret_type = Stub_type.to_machtype result
             }
         in
         [cf]
       else [])
      @ loop (arg_type :: accumulated_args) remaining_args (num + 1)
  in
  loop [] arity 0

let curry_function (kind, arity, return) =
  match kind with
  | Lambda.Tupled -> [tuplify_function arity return]
  | Lambda.Curried { nlocal } ->
    intermediate_curry_functions ~nlocal ~arity return

(* Primitives *)

type unary_primitive = expression -> Debuginfo.t -> expression

let address_of_int arg dbg =
  Cop (Caddi, [as_naked_int ~dbg arg; Cconst_int (-1, dbg)], dbg)

let ext_pointer_as_out_of_heap_data_pointer arg dbg =
  naked_int_as_out_of_heap_data_pointer ~dbg (address_of_int arg dbg)

let raise_prim raise_kind ~extra_args arg dbg =
  if !Clflags.debug
  then Cop (Craise raise_kind, arg :: extra_args, dbg)
  else Cop (Craise Lambda.Raise_notrace, arg :: extra_args, dbg)

let negint arg dbg =
  naked_int_as_tagged_int ~dbg
    (Cop (Csubi, [Cconst_int (2, dbg); as_naked_int ~dbg arg], dbg))

let addr_array_length arg dbg =
  let hdr = get_header_masked arg dbg in
  naked_int_as_tagged_int ~dbg
    (Cop (Cor, [addr_array_length_shifted hdr dbg; Cconst_int (1, dbg)], dbg))

(* CR-soon gyorsh: effects and coeffects for primitives are set conservatively
   to Arbitrary_effects and Has_coeffects, resp. Check if this can be improved
   (e.g., bswap). *)

let bbswap (bitwidth : Cmm.bswap_bitwidth) arg dbg =
  let op = Cbswap { bitwidth } in
  if
    Proc.operation_supported op
    && not
         ((match bitwidth with
            | Sixtyfour -> true
            | Sixteen | Thirtytwo -> false)
         && size_int < 8)
  then Cop (op, [arg], dbg)
  else
    let func, tyarg =
      match bitwidth with
      | Sixteen -> "caml_bswap16_direct", XInt16
      | Thirtytwo -> "caml_int32_direct_bswap", XInt32
      | Sixtyfour -> "caml_int64_direct_bswap", XInt64
    in
    Cop
      ( Cextcall
          { func;
            builtin = false;
            returns = true;
            effects = No_effects;
            coeffects = No_coeffects;
            ty = typ_naked_int;
            alloc = false;
            ty_args = [tyarg]
          },
        [arg],
        dbg )

type binary_primitive = expression -> expression -> Debuginfo.t -> expression

(* Helper for compilation of initialization and assignment operations *)

type assignment_kind =
  | Caml_modify
  | Caml_modify_local
  | Caml_initialize (* never local *)
  | Simple of initialization_or_assignment

let assignment_kind (ptr : Lambda.immediate_or_pointer)
    (init : Lambda.initialization_or_assignment) =
  match init, ptr with
  | Assignment Modify_heap, Pointer -> Caml_modify
  | Assignment Modify_maybe_stack, Pointer ->
    assert Config.stack_allocation;
    Caml_modify_local
  | Heap_initialization, Pointer -> Caml_initialize
  | Root_initialization, Pointer -> Caml_initialize
  | Assignment _, (Immediate | Gc_ignorable) -> Simple Assignment
  | Heap_initialization, (Immediate | Gc_ignorable)
  | Root_initialization, (Immediate | Gc_ignorable) ->
    Simple Initialization

let setfield n ptr init arg1 arg2 dbg =
  match assignment_kind ptr init with
  | Caml_modify ->
    return_unit dbg (caml_modify (field_address arg1 n dbg) arg2 ~dbg)
  | Caml_modify_local ->
    return_unit dbg (caml_modify_local arg1 (Cconst_int (n, dbg)) arg2 ~dbg)
  | Caml_initialize ->
    return_unit dbg
      (Cop
         ( Cextcall
             { func = "caml_initialize";
               ty = typ_void;
               alloc = false;
               builtin = false;
               returns = true;
               effects = Arbitrary_effects;
               coeffects = Has_coeffects;
               ty_args = []
             },
           [field_address arg1 n dbg; arg2],
           dbg ))
  | Simple init -> return_unit dbg (set_field arg1 n arg2 init dbg)

(* Arithmetic on tagged integers is done on their representation as naked
   integers. *)

let add_int_caml arg1 arg2 dbg =
  let arg1 = as_naked_int ~dbg arg1 in
  let arg2 = as_naked_int ~dbg arg2 in
  naked_int_as_tagged_int ~dbg (decr_int (add_int arg1 arg2 dbg) dbg)

let sub_int_caml arg1 arg2 dbg =
  let arg1 = as_naked_int ~dbg arg1 in
  let arg2 = as_naked_int ~dbg arg2 in
  naked_int_as_tagged_int ~dbg (incr_int (sub_int arg1 arg2 dbg) dbg)

let mul_int_caml arg1 arg2 dbg =
  (* decrementing the non-constant part helps when the multiplication is
     followed by an addition; for example, using this trick compiles

     (100 * a + 7)

     into

     (+ ( * a 100) -85)

     rather than

     (+ ( * 200 (>>s a 1)) 15) *)
  naked_int_as_tagged_int ~dbg
    (match as_naked_int ~dbg arg1, as_naked_int ~dbg arg2 with
    | (Cconst_int _ as c1), c2 ->
      incr_int (mul_int (untag_int c1 dbg) (decr_int c2 dbg) dbg) dbg
    | c1, c2 -> incr_int (mul_int (decr_int c1 dbg) (untag_int c2 dbg) dbg) dbg)

let div_int_caml arg1 arg2 dbg =
  let dividend_cannot_be_min_int =
    (* Since caml integers are tagged, we know that they when they're untagged,
       they can't be [Nativeint.min_int] *)
    true
  in
  tag_int
    (div_int ~dividend_cannot_be_min_int (untag_int arg1 dbg)
       (untag_int arg2 dbg) dbg)
    dbg

(* CR-someday jrayman: Since Ocaml ints are 63 bits, there is always a valid set
   of division parameters with [a = false]. [udivimm_parameters] finds
   parameters for 64-bit division, so it sometimes generates worse code with the
   [a = true] fixup. A divisor of 7 is such a case. *)
let unsigned_div_int_caml arg1 arg2 dbg =
  tag_int
    (unsigned_div_int
       (unsigned_untag_int arg1 dbg)
       (unsigned_untag_int arg2 dbg)
       dbg)
    dbg

let mod_int_caml arg1 arg2 dbg =
  let dividend_cannot_be_min_int =
    (* Since caml integers are tagged, we know that they when they're untagged,
       they can't be [Nativeint.min_int] *)
    true
  in
  tag_int
    (mod_int ~dividend_cannot_be_min_int (untag_int arg1 dbg)
       (untag_int arg2 dbg) dbg)
    dbg

let unsigned_mod_int_caml arg1 arg2 dbg =
  tag_int
    (unsigned_mod_int
       (unsigned_untag_int arg1 dbg)
       (unsigned_untag_int arg2 dbg)
       dbg)
    dbg

let and_int_caml arg1 arg2 dbg =
  let arg1 = as_naked_int ~dbg arg1 in
  let arg2 = as_naked_int ~dbg arg2 in
  naked_int_as_tagged_int ~dbg (and_int arg1 arg2 dbg)

let or_int_caml arg1 arg2 dbg =
  let arg1 = as_naked_int ~dbg arg1 in
  let arg2 = as_naked_int ~dbg arg2 in
  naked_int_as_tagged_int ~dbg (or_int arg1 arg2 dbg)

let xor_int_caml arg1 arg2 dbg =
  let arg1 = as_naked_int ~dbg arg1 in
  let arg2 = as_naked_int ~dbg arg2 in
  naked_int_as_tagged_int ~dbg
    (Cop
       ( Cor,
         [ xor_int (ignore_low_bit_int arg1) (ignore_low_bit_int arg2) dbg;
           Cconst_int (1, dbg) ],
         dbg ))

type ternary_primitive =
  expression -> expression -> expression -> Debuginfo.t -> expression

let setfield_computed ptr init arg1 arg2 arg3 dbg =
  match assignment_kind ptr init with
  | Caml_modify -> return_unit dbg (addr_array_set_heap arg1 arg2 arg3 dbg)
  | Caml_modify_local ->
    return_unit dbg (addr_array_set_local arg1 arg2 arg3 dbg)
  | Caml_initialize ->
    return_unit dbg (addr_array_initialize arg1 arg2 arg3 dbg)
  | Simple _ -> return_unit dbg (int_array_set arg1 arg2 arg3 dbg)

(* Symbols *)

let cdefine_symbol sym = [Cdefine_symbol sym]

let emit_block symb white_header cont =
  (* Headers for structured constants must be marked black in case we are in
     no-naked-pointers mode. See [caml_darken]. *)
  let black_header = Nativeint.logor white_header caml_black in
  (Cint black_header :: cdefine_symbol symb) @ cont

let emit_string_constant_fields s cont =
  let n = size_int - 1 - (String.length s mod size_int) in
  Cstring s :: Cskip n :: Cint8 n :: cont

let emit_boxed_int32_constant_fields n cont =
  let n =
    (* This will sign extend. *)
    Nativeint.of_int32 n
  in
  Csymbol_address
    (global_symbol ~ty:typ_out_of_heap_data_pointer caml_int32_ops)
  :: Cint n :: cont

let emit_boxed_int64_constant_fields n cont =
  let lo = Int64.to_nativeint n in
  Csymbol_address
    (global_symbol ~ty:typ_out_of_heap_data_pointer caml_int64_ops)
  :: Cint lo :: cont

let emit_boxed_nativeint_constant_fields n cont =
  Csymbol_address
    (global_symbol ~ty:typ_out_of_heap_data_pointer caml_nativeint_ops)
  :: Cint n :: cont

let emit_float32_constant symb f cont =
  (* Here we are relying on the fact that the data section is zero initialized
     by just using [Csingle] and not worrying about the high 64 bits of the
     relevant field. *)
  emit_block symb boxedfloat32_header
    (Csymbol_address
       (global_symbol ~ty:typ_out_of_heap_data_pointer caml_float32_ops)
    :: Csingle f :: cont)

let emit_float_constant symb f cont =
  emit_block symb float_header (Cdouble f :: cont)

let emit_string_constant symb s cont =
  emit_block symb
    (string_header (String.length s))
    (emit_string_constant_fields s cont)

let emit_int32_constant symb n cont =
  emit_block symb boxedint32_header (emit_boxed_int32_constant_fields n cont)

let emit_int64_constant symb n cont =
  emit_block symb boxedint64_header (emit_boxed_int64_constant_fields n cont)

let emit_nativeint_constant symb n cont =
  emit_block symb boxedintnat_header
    (emit_boxed_nativeint_constant_fields n cont)

let emit_vec128_constant symb bits cont =
  emit_block symb boxedvec128_header (Cvec128 bits :: cont)

let emit_vec256_constant symb bits cont =
  emit_block symb boxedvec256_header (Cvec256 bits :: cont)

let emit_vec512_constant symb bits cont =
  emit_block symb boxedvec512_header (Cvec512 bits :: cont)

let emit_mask_constant symb bits cont =
  emit_block symb boxedmask_header (Cint (Int64.to_nativeint bits) :: cont)

let emit_float_array_constant symb fields cont =
  emit_block symb
    (floatarray_header (List.length fields))
    (Misc.map_end (fun f -> Cdouble f) fields cont)

let make_symbol ?compilation_unit name =
  let compilation_unit =
    match compilation_unit with
    | None -> Current_unit.get_cu_exn ()
    | Some compilation_unit -> compilation_unit
  in
  (* CR sspies: [make_symbol] always uses flat name mangling. Structured
     mangling can currently only be enabled for functions with a code id. It
     could, in principle, also be used for other symbols such as module entry
     points, frame tables, etc. If desired, structured mangling for these can be
     enabled here BUT this requires additional changes, since other parts of the
     compiler currently hardcode the symbol names and some symbols should use C
     linkage names to be referenced from the runtime (e.g., frame tables and GC
     roots). [make_symbol] is called, for example, for [code_begin], [code_end],
     [data_begin], [data_end], [entry], [frametable], [gc_roots], and
     [jump_tables]. *)
  Symbol.for_name compilation_unit name
  |> Symbol.linkage_name |> Linkage_name.to_string

(* The name of the module initialization ("entry") function of a compilation
   unit. The definition site (To_cmm), the startup file's tables and the
   dissector's -u linker flags must all agree on this name. *)
let entry_symbol_name ?compilation_unit () =
  make_symbol ?compilation_unit "entry"

(* Failure function for closures that should never be called indirectly *)

let fail_if_called_indirectly_function () =
  let message = "This function should never be called indirectly" in
  let message_symbol =
    local_symbol ~ty:typ_static_block "caml_fail_if_called_indirectly_message"
  in
  let string_data = emit_string_constant message_symbol message [] in
  let fun_body = Cinvalid { message; symbol = message_symbol } in
  let fn : Cmm.fundecl =
    { fun_name = fail_if_called_indirectly_sym;
      fun_args = [];
      fun_body;
      fun_codegen_options = [];
      fun_poll = Default_poll;
      fun_dbg = Debuginfo.none;
      fun_ret_type =
        typ_void
        (* This function never returns, so we can assume this return type *)
    }
  in
  [Cdata string_data; Cfunction fn]

(* Error message for division by zero after the check *)
let emit_divide_by_zero_message () =
  [ Cdata
      (emit_string_constant divide_by_zero_message_symbol divide_by_zero_message
         []) ]

(* Generate the entry point *)
(*
 * CAMLprim value caml_program()
 * {
 *   int id = 0;
 *   while (true) {
 *     if (id == len_caml_globals_entry_functions) goto out;
 *     caml_globals_entry_functions[id]();
 *     caml_globals_inited += 1;
 *     id += 1;
 *   }
 *   out:
 *   return 1;
 * }
 *)
let entry_point namelist =
  let dbg = placeholder_dbg in
  let cconst_int i = Cconst_int (i, dbg ()) in
  let cconst_symbol sym = Cconst_symbol (sym, dbg ()) in
  let incr_global_inited () =
    Cop
      ( Cstore (Word_int, Assignment),
        [ cconst_symbol
            (global_symbol ~ty:typ_out_of_heap_data_pointer
               "caml_globals_inited");
          Cop
            ( Caddi,
              [ Cop
                  ( mk_load_mut Word_int,
                    [ cconst_symbol
                        (global_symbol ~ty:typ_out_of_heap_data_pointer
                           "caml_globals_inited") ],
                    dbg () );
                cconst_int 1 ],
              dbg () ) ],
        dbg () )
  in
  let table_symbol =
    global_symbol ~ty:typ_out_of_heap_data_pointer
      "caml_globals_entry_functions"
  in
  let call i =
    let f =
      Cop
        ( Cadda,
          [ cconst_symbol table_symbol;
            Cop (Cmuli, [Cconst_int (Arch.size_addr, dbg ()); i], dbg ()) ],
          dbg () )
    in
    Csequence
      ( Cop
          ( Capply
              { result_type = typ_void;
                region = Rc_normal;
                callees = None;
                returns = true
              },
            [Cop (mk_load_immut Word_code_pointer, [f], dbg ())],
            dbg () ),
        incr_global_inited () )
  in
  let data =
    List.map
      (fun name ->
        Csymbol_address
          (global_symbol ~ty:typ_code_pointer
             (entry_symbol_name ~compilation_unit:name ())))
      namelist
  in
  let data = Cdefine_symbol table_symbol :: data in
  let raise_num = Lambda.next_raise_count () in
  let high = cconst_int (List.length namelist) in
  let body =
    let dbg = dbg () in
    let incr_i id = Cop (Caddi, [Cvar id; Cconst_int (1, dbg)], dbg) in
    let exit_if_last_iteration id =
      Cifthenelse
        ( Cop (Ccmpi Ceq, [Cvar id; high], dbg),
          dbg,
          Branch_annotations.default,
          Cexit (Lbl raise_num, [], []),
          dbg,
          Branch_annotations.default,
          Ctuple [],
          dbg )
    in
    let cont = Lambda.next_raise_count () in
    let id = Backend_var.create_local "*id*" in
    ccatch
      ( raise_num,
        [],
        Ccatch
          ( Recursive,
            [ { label = cont;
                params = [VP.create id, typ_naked_int];
                body =
                  Csequence
                    ( exit_if_last_iteration id,
                      Csequence
                        (call (Cvar id), Cexit (Lbl cont, [incr_i id], [])) );
                dbg;
                is_cold = false
              } ],
            Cexit (Lbl cont, [cconst_int 0], []) ),
        Ctuple [],
        dbg,
        false )
  in
  let fun_name = global_symbol ~ty:typ_code_pointer "caml_program" in
  let fun_dbg = placeholder_fun_dbg ~human_name:fun_name in
  [ Cdata data;
    Cfunction
      { fun_name;
        fun_args = [];
        fun_body = Csequence (body, Cconst_tagged_int (0, dbg ()));
        fun_codegen_options = [Reduce_code_size; Use_linscan_regalloc];
        fun_dbg;
        fun_poll = Default_poll;
        fun_ret_type = typ_val
      } ]

(* Generate the table of globals *)

let cint_zero = Cint 0n

let global_table namelist =
  let mksym name =
    Csymbol_address
      (global_symbol ~ty:typ_out_of_heap_data_pointer
         (make_symbol ~compilation_unit:name "gc_roots"))
  in
  Cdata
    (Cdefine_symbol
       (global_symbol ~ty:typ_out_of_heap_data_pointer "caml_globals")
     :: List.map mksym namelist
    @ [cint_zero])

(* Generate the unit dependency table for shared objects / complete objects.
 *
 * Table layout (all words are native-sized):
 *   num_units : intnat
 *   entries[num_units] : array of {
 *     unit_name : char*       -- pointer to null-terminated string
 *     entry_fn : value        -- entry function (OCaml closure)
 *     gc_roots : value *      -- pointer to gc_roots (module block)
 *     frametable : intnat *   -- pointer to frametable
 *     num_deps : intnat       -- number of dependencies
 *     dep_indices : intnat *  -- pointer to array of indices into entries[]
 *     init_state : value      -- Val_int 0 = not init, 1 = initializing,
 *                                2 = done, 3 = failed
 *     raised_exn : value      -- stored exception if failed, Val_unit otherwise
 *   }
 *
 *  Entries are sorted by unit_name for binary search lookup.
 *  Dependencies reference other entries by index, avoiding name lookups.
 *)
(* CR-someday xclerc: Consider merging the multiple traversals of
   [sorted_units] (index_map, name_symbols, dep_arrays, table_entries) into
   fewer passes, and avoiding the duplicate dep filtering between the
   dep_arrays and table_entries passes. See #5395. *)
let unit_deps_table units =
  let module CU = Compilation_unit in
  let module StringMap = Misc.Stdlib.String.Map in
  let unit_name cu = CU.full_path_as_string cu in
  (* Sort units by name for binary search *)
  let sorted_units =
    List.sort
      (fun (cu1, _) (cu2, _) -> String.compare (unit_name cu1) (unit_name cu2))
      units
  in
  (* Build map from unit name to sorted index *)
  let index_map =
    List.fold_left
      (fun (acc, i) (cu, _) -> StringMap.add (unit_name cu) i acc, i + 1)
      (StringMap.empty, 0) sorted_units
    |> fst
  in
  (* Emit unit name strings *)
  let name_symbols =
    List.fold_left
      (fun acc (cu, _) ->
        let sym_name = Compilenv.new_const_symbol () in
        StringMap.add (unit_name cu)
          (local_symbol ~ty:typ_out_of_heap_data_pointer sym_name)
          acc)
      StringMap.empty sorted_units
  in
  let string_data =
    StringMap.fold
      (fun name sym acc ->
        Cdefine_symbol sym :: Cstring (name ^ "\000") :: Calign size_int :: acc)
      name_symbols []
  in
  (* Emit dependency index arrays *)
  let dep_arrays, dep_array_symbols =
    List.fold_left
      (fun (data_acc, sym_acc) (cu, deps) ->
        if deps = []
        then data_acc, StringMap.add (unit_name cu) None sym_acc
        else
          let arr_sym_name = Compilenv.new_const_symbol () in
          let arr_sym =
            local_symbol ~ty:typ_out_of_heap_data_pointer arr_sym_name
          in
          let arr_data =
            Cdefine_symbol arr_sym
            :: List.filter_map
                 (fun import ->
                   let dep_name = unit_name (Import_info.cu import) in
                   match StringMap.find_opt dep_name index_map with
                   | Some idx -> Some (Cint (Nativeint.of_int idx))
                   | None -> None)
                 deps
          in
          ( arr_data @ data_acc,
            StringMap.add (unit_name cu) (Some arr_sym) sym_acc ))
      ([], StringMap.empty) sorted_units
  in
  (* Emit main table *)
  let table_sym =
    global_symbol ~ty:typ_out_of_heap_data_pointer "caml_unit_deps_table"
  in
  let num_units = List.length sorted_units in
  let table_header =
    [Cdefine_symbol table_sym; Cint (Nativeint.of_int num_units)]
  in
  let table_entries =
    List.concat_map
      (fun (cu, deps) ->
        let name = unit_name cu in
        let name_sym = StringMap.find name name_symbols in
        let entry_sym =
          global_symbol ~ty:typ_code_pointer
            (entry_symbol_name ~compilation_unit:cu ())
        in
        let gc_roots_sym =
          global_symbol ~ty:typ_out_of_heap_data_pointer
            (make_symbol ~compilation_unit:cu "gc_roots")
        in
        let frametable_sym =
          global_symbol ~ty:typ_out_of_heap_data_pointer
            (make_symbol ~compilation_unit:cu "frametable")
        in
        let num_deps =
          List.length
            (List.filter
               (fun import ->
                 StringMap.mem (unit_name (Import_info.cu import)) index_map)
               deps)
        in
        let deps_sym_item =
          match StringMap.find name dep_array_symbols with
          | None -> cint_zero
          | Some arr_sym -> Csymbol_address arr_sym
        in
        [ Csymbol_address name_sym;
          Csymbol_address entry_sym;
          Csymbol_address gc_roots_sym;
          Csymbol_address frametable_sym;
          Cint (Nativeint.of_int num_deps);
          deps_sym_item;
          Cint 1n (* init_state: INIT_STATE_NOT_INITIALIZED = Val_int(0) *);
          Cint 1n (* raised_exn: Val_unit (no exception yet) *) ])
      sorted_units
  in
  Cdata (string_data @ dep_arrays @ table_header @ table_entries)

let reference_symbols namelist =
  let mksym name = Csymbol_address name in
  Cdata (List.map mksym namelist)

let global_data sym_name v =
  let symbol = global_symbol ~ty:typ_static_block sym_name in
  Cdata (emit_string_constant symbol (Marshal.to_string v []) [])

let globals_map v = global_data "caml_globals_map" v

(* Generate the master table of frame descriptors *)

let frame_table namelist =
  let mksym name =
    Csymbol_address
      (global_symbol ~ty:typ_out_of_heap_data_pointer
         (make_symbol ~compilation_unit:name "frametable"))
  in
  Cdata
    (Cdefine_symbol
       (global_symbol ~ty:typ_out_of_heap_data_pointer "caml_frametable")
     :: List.map mksym namelist
    @ [cint_zero])

(* Generate the table of module data and code segments *)

let segment_table ~ty namelist symbol begname endname =
  let addsyms name lst =
    Csymbol_address
      (global_symbol ~ty (make_symbol ~compilation_unit:name begname))
    :: Csymbol_address
         (global_symbol ~ty (make_symbol ~compilation_unit:name endname))
    :: lst
  in
  Cdata
    (Cdefine_symbol (global_symbol ~ty:typ_out_of_heap_data_pointer symbol)
    :: List.fold_right addsyms namelist [cint_zero])

let data_segment_table namelist =
  segment_table ~ty:typ_out_of_heap_data_pointer namelist "caml_data_segments"
    "data_begin" "data_end"

let code_segment_table namelist =
  segment_table ~ty:typ_code_pointer namelist "caml_code_segments" "code_begin"
    "code_end"

(* Initialize a predefined exception *)

let predef_exception i name =
  let name_sym =
    local_symbol ~ty:typ_static_block (Compilenv.new_const_symbol ())
  in
  let data_items = emit_string_constant name_sym name [] in
  let exn_sym = global_symbol ~ty:typ_static_block ("caml_exn_" ^ name) in
  let tag = Obj.object_tag in
  let size = 2 in
  let fields = Csymbol_address name_sym :: cint_const (-i - 1) :: data_items in
  let data_items = emit_block exn_sym (block_header tag size) fields in
  Cdata data_items

let emit_global_string_constant name value =
  let symbol = global_symbol ~ty:typ_static_block name in
  Cdata (emit_string_constant symbol value [])

(* Header for a plugin *)

let plugin_header units =
  global_data "caml_plugin_header"
    ({ dynu_magic = Config.cmxs_magic_number; dynu_units = units }
      : Cmxs_format.dynheader)

(* Build the NULL terminated array of gc roots *)

let emit_gc_roots_table ~symbols cont =
  let table_symbol =
    global_symbol ~ty:typ_out_of_heap_data_pointer (make_symbol "gc_roots")
  in
  Cdata
    (Cdefine_symbol table_symbol
     :: List.map (fun s -> Csymbol_address s) symbols
    @ [Cint 0n])
  :: cont

(* Helper functions and values used by Flambda 2. *)

let void = Ctuple []

let unit ~dbg = Cconst_tagged_int (0, dbg)

let var v = Cvar v

let symbol ~dbg sym = Cconst_symbol (sym, dbg)

let float ~dbg f = Cconst_float (f, dbg)

let float32 ~dbg f = Cconst_float32 (f, dbg)

let int32 ~dbg i = natint_const_untagged dbg (Nativeint.of_int32 i)

(* CR Gbury: this conversion int64 -> nativeint is potentially unsafe when
   cross-compiling for 64-bit on a 32-bit host *)
let int64 ~dbg i = natint_const_untagged dbg (Int64.to_nativeint i)

let vec128 ~dbg bits = Cconst_vec128 (bits, dbg)

let vec256 ~dbg bits = Cconst_vec256 (bits, dbg)

let vec512 ~dbg bits = Cconst_vec512 (bits, dbg)

let mask ~dbg bits = Cconst_mask (bits, dbg)

let nativeint ~dbg i = natint_const_untagged dbg i

let letin v ~defining_expr ~body =
  match body with
  | Cvar v' when Backend_var.same (Backend_var.With_provenance.var v) v' ->
    defining_expr
  | Cvar _ | Cconst_int _ | Cconst_natint _ | Cconst_tagged_int _
  | Cconst_float32 _ | Cconst_float _ | Cconst_symbol _ | Cconst_vec128 _
  | Cconst_vec256 _ | Cconst_vec512 _ | Cconst_mask _ | Clet _ | Cphantom_let _
  | Cname_for_debugger _ | Ctuple _ | Cop _ | Csequence _ | Cifthenelse _
  | Cswitch _ | Ccatch _ | Cexit _ | Cinvalid _ ->
    Clet (v, defining_expr, body)

let sequence x y =
  match x, y with
  | Ctuple [], _ -> y
  | _, Ctuple [] -> x
  | _, _ -> Csequence (x, y)

let ite ~dbg ~then_dbg ~then_annots ~then_ ~else_dbg ~else_annots ~else_ cond =
  Cifthenelse
    (cond, then_dbg, then_annots, then_, else_dbg, else_annots, else_, dbg)

let trywith ~dbg ~body ~exn_var ~extra_args ~handler_cont ~handler () =
  Ccatch
    ( Exn_handler,
      [ { label = handler_cont;
          params = (exn_var, typ_val) :: extra_args;
          body = handler;
          dbg;
          is_cold = false
        } ],
      body )

let handler ~dbg label params body is_cold =
  Cmm.{ label; params; body; dbg; is_cold }

let cexit id args trap_actions = Cmm.Cexit (Cmm.Lbl id, args, trap_actions)

let trap_return arg trap_actions =
  Cmm.Cexit (Cmm.Return_lbl, [arg], trap_actions)

let create_ccatch ~rec_flag ~handlers ~body =
  let rec_flag = if rec_flag then Cmm.Recursive else Cmm.Normal in
  Cmm.Ccatch (rec_flag, handlers, body)

let unary op ~dbg x = Cop (op, [x], dbg)

let binary op ~dbg x y = Cop (op, [x; y], dbg)

let int64_as_float = unary (Creinterpret_cast Float_of_int64)

let float_as_int64 = unary (Creinterpret_cast Int64_of_float)

let int32_as_float32 = unary (Creinterpret_cast Float32_of_int32)

let float32_as_int32 ~dbg x =
  sign_extend ~bits:32 ~dbg (unary (Creinterpret_cast Int32_of_float32) ~dbg x)

let int64_of_float = unary (Cstatic_cast (Int64_of_float Float64))

let float_of_int64 = unary (Cstatic_cast (Float_of_int64 Float64))

let int64_of_float32 = unary (Cstatic_cast (Int64_of_float Float32))

let float32_of_int64 = unary (Cstatic_cast (Float_of_int64 Float32))

let float32_of_float = unary (Cstatic_cast Float32_of_float)

let float_of_float32 = unary (Cstatic_cast Float_of_float32)

let lsl_int_caml_raw ~dbg arg1 arg2 =
  let arg1 = as_naked_int ~dbg arg1 in
  naked_int_as_tagged_int ~dbg
    (incr_int (lsl_int (decr_int arg1 dbg) arg2 dbg) dbg)

let lsr_int_caml_raw ~dbg arg1 arg2 =
  let arg1 = as_naked_int ~dbg arg1 in
  naked_int_as_tagged_int ~dbg (or_const (lsr_int arg1 arg2 dbg) 1n dbg)

let asr_int_caml_raw ~dbg arg1 arg2 =
  let arg1 = as_naked_int ~dbg arg1 in
  naked_int_as_tagged_int ~dbg (or_const (asr_int arg1 arg2 dbg) 1n dbg)

let cmp_int cmp ~dbg x y =
  match x, y with
  (* Bitwise-not reverses signed and unsigned order. We can use this to remove
     an [lnot] from both sides of a comparison, e.g. [lnot x < lnot y] iff [x >
     y]. This transformation can also remove a single [lnot] if the other side
     is a constant. *)
  | Cop (Cnot, _, _), Cop (Cnot, _, _)
  | Cop (Cnot, _, _), (Cconst_int _ | Cconst_natint _)
  | (Cconst_int _ | Cconst_natint _), Cop (Cnot, _, _) ->
    let cmp = Cmm.swap_integer_comparison cmp in
    binary (Ccmpi cmp) ~dbg (not_int x dbg) (not_int y dbg)
  | _, _ -> binary (Ccmpi cmp) ~dbg x y

let eq ~dbg x y =
  match x, y with
  | Cconst_int (n, _), Cop (Csubi, [Cconst_int (m, _); c], _)
  | Cop (Csubi, [Cconst_int (m, _); c], _), Cconst_int (n, _)
    when Misc.no_overflow_sub m n ->
    (* [n = m - c] <=> [c = m - n]

       This is typically generated by expressions of the form [if not expr then
       ...], with [not expr] being compiled to [4 - c] and the condition for the
       test becomes [1 = 4 - c].

       We need to impose the side condition because the above equivalence hides
       a subtlety: While [c] is a full-blooded native integer, [m] and [n] are
       OCaml ints that will be sign-extended between now and run time. That in
       itself doesn't break the equivalence. The problem is that we intend to
       compute [m - n] right now, while [m] and [n] are one bit shorter. Thus
       there's a bit of sleight of hand going on: the [m - n] we compute now may
       not be the [m - n] that appears in the equivalence. [m - c], however,
       _is_ subtraction of full native ints (it must be, since [c] can be any
       native int). So [m - c] and [m - n] refer to two different operations and
       we're cheekily swapping one for the other. We'll get away with it,
       however, _so long as [m - n] doesn't overflow_.

       Formally, writing [se] for sign extension, we can write a version of our
       equivalence that's unconditionally true: [se(n) = se(m) - c] <=> [c =
       se(m) - se(n)], where now [-] consistently means subtraction of native
       ints. Effectively, we intend to write [c = se(m - n)] in the compiled
       code (here [-] is instead subtraction of OCaml ints). This is the same as
       [c = se(m) - se(n)] exactly when [se(m - n) = se(m) - se(n)], which is
       another way of saying that [m - n] doesn't overflow.

       The following z3 script confirms that this check is sufficient: *)
    (*
     *   (define-sort int63 () (_ BitVec 63))
     *   (define-sort int64 () (_ BitVec 64))
     *   (define-const z63 int63 ((_ int2bv 63) 0))
     *
     *   (declare-const m int63)
     *   (declare-const n int63)
     *   (declare-const c int64)
     *
     *   ; let no_overflow_sub a b = (a lxor (lnot b)) lor (b lxor (a-b)) < 0
     *   (define-fun no_overflow_sub ((a int63) (b int63)) Bool
     *     (bvslt (bvor (bvxor a (bvnot b)) (bvxor b (bvsub a b))) z63))
     *
     *   (assert (no_overflow_sub m n))
     *
     *   (assert (not (=
     *     (= ((_ sign_extend 1) n) (bvsub ((_ sign_extend 1) m) c))
     *     (= c ((_ sign_extend 1) (bvsub m n)))
     *   )))
     *
     *   (check-sat)
     *)
    binary (Ccmpi Ceq) ~dbg c (Cconst_int (m - n, dbg))
  | _, _ -> cmp_int Ceq ~dbg x y

let neq = cmp_int Cne

let lt = cmp_int Clt

let le = cmp_int Cle

let gt = cmp_int Cgt

let ge = cmp_int Cge

let ult = cmp_int Cult

let ule = cmp_int Cule

let ugt = cmp_int Cugt

let uge = cmp_int Cuge

let float_abs = unary (Cabsf Float64)

let float_neg = unary (Cnegf Float64)

let float_add = binary (Caddf Float64)

let float_sub = binary (Csubf Float64)

let float_mul = binary (Cmulf Float64)

let float_div = binary (Cdivf Float64)

let float_eq = binary (Ccmpf (Float64, CFeq))

let float_neq = binary (Ccmpf (Float64, CFneq))

let float_lt = binary (Ccmpf (Float64, CFlt))

let float_le = binary (Ccmpf (Float64, CFle))

let float_gt = binary (Ccmpf (Float64, CFgt))

let float_ge = binary (Ccmpf (Float64, CFge))

let float32_abs = unary (Cabsf Float32)

let float32_neg = unary (Cnegf Float32)

let float32_add = binary (Caddf Float32)

let float32_sub = binary (Csubf Float32)

let float32_mul = binary (Cmulf Float32)

let float32_div = binary (Cdivf Float32)

let float32_eq = binary (Ccmpf (Float32, CFeq))

let float32_neq = binary (Ccmpf (Float32, CFneq))

let float32_lt = binary (Ccmpf (Float32, CFlt))

let float32_le = binary (Ccmpf (Float32, CFle))

let float32_gt = binary (Ccmpf (Float32, CFgt))

let float32_ge = binary (Ccmpf (Float32, CFge))

let beginregion ~dbg = Cop (Cbeginregion, [], dbg)

let endregion ~dbg region = Cop (Cendregion, [region], dbg)

let probe ~dbg ~name ~handler_code_linkage_name ~enabled_at_init ~args =
  Cop
    ( Cprobe
        { name; handler_code_sym = handler_code_linkage_name; enabled_at_init },
      args,
      dbg )

let load ~dbg memory_chunk mutability ~addr =
  Cop (Cload { memory_chunk; mutability; is_atomic = false }, [addr], dbg)

let direct_call ~dbg ~returns ty pos f_code_sym args =
  Cop
    ( Capply
        { result_type = ty; region = pos; callees = Some [f_code_sym]; returns },
      Cconst_symbol (f_code_sym, dbg) :: args,
      dbg )

let indirect_call ~dbg ~returns ty pos alloc_mode f args_type args =
  might_split_call_caml_apply ty args_type Asttypes.Mutable f args pos
    alloc_mode ~returns dbg

let indirect_full_call ~dbg ~returns ty pos f ~callees args_type args =
  (* Use a variable to avoid duplicating the cmm code of the closure [f]. *)
  let v = Backend_var.create_local "*closure*" in
  let v' = Backend_var.With_provenance.create v in
  (* get the function's code pointer *)
  let fun_ptr =
    let offset =
      match args_type with
      | [_] -> 0
      | [] -> Misc.fatal_error "indirect_full_call: args_type was empty"
      | _ :: _ :: _ -> 2
    in
    load ~dbg Word_code_pointer Asttypes.Mutable
      ~addr:(field_address (Cvar v) offset dbg)
  in
  letin v' ~defining_expr:f
    ~body:
      (Cop
         ( Capply { result_type = ty; region = pos; callees; returns },
           (fun_ptr :: args) @ [Cvar v],
           dbg ))

let bigarray_load ~dbg ~elt_kind ~elt_size ~elt_chunk ~bigarray ~index =
  let ba_data_f = field_address bigarray 1 dbg in
  let ba_data_p =
    load ~dbg Word_out_of_heap_data_pointer Mutable ~addr:ba_data_f
  in
  let addr ~ba_data_p ~index =
    array_indexing (Misc.log2 elt_size) ba_data_p index dbg
  in
  match (elt_kind : Lambda.bigarray_kind) with
  | Pbigarray_complex32 | Pbigarray_complex64 ->
    (* The address is used twice, so its components are bound. The data pointer
       is read last: nothing that could release the bigarray is evaluated
       between that read and the loads. *)
    bind "index" index (fun index ->
        bind "ba_data" ba_data_p (fun ba_data_p ->
            let addr = addr ~ba_data_p ~index in
            let addr' = binary Cadda ~dbg addr (int ~dbg (elt_size / 2)) in
            box_complex dbg
              (load ~dbg elt_chunk Mutable ~addr)
              (load ~dbg elt_chunk Mutable ~addr:addr')))
  | Pbigarray_float16 ->
    assert (match elt_chunk with Sixteen_unsigned -> true | _ -> false);
    let addr = addr ~ba_data_p ~index in
    float_of_float16 dbg (load ~dbg elt_chunk Mutable ~addr)
  | _ ->
    (* Note that no sign extension operation is necessary here: if the element
       type of the bigarray is signed, then the backend will emit a
       sign-extending load instruction. *)
    let addr = addr ~ba_data_p ~index in
    load ~dbg elt_chunk Mutable ~addr

let bigarray_store ~dbg ~(elt_kind : Lambda.bigarray_kind) ~elt_size ~elt_chunk
    ~bigarray ~index ~new_value =
  let ba_data_f = field_address bigarray 1 dbg in
  let ba_data_p =
    load ~dbg Word_out_of_heap_data_pointer Mutable ~addr:ba_data_f
  in
  let addr ~ba_data_p ~index =
    array_indexing (Misc.log2 elt_size) ba_data_p index dbg
  in
  match elt_kind with
  | Pbigarray_complex32 | Pbigarray_complex64 ->
    (* There are two stores, so everything used by both is bound: an argument
       evaluated once per store could give a different result the second time.
       The data pointer is read last: nothing that could release the bigarray is
       evaluated between that read and the stores. *)
    bind "new_value" new_value (fun new_value ->
        bind "index" index (fun index ->
            bind "ba_data" ba_data_p (fun ba_data_p ->
                let addr = addr ~ba_data_p ~index in
                let addr' = binary Cadda ~dbg addr (int ~dbg (elt_size / 2)) in
                return_unit dbg
                  (sequence
                     (store ~dbg elt_chunk Assignment ~addr
                        ~new_value:(complex_re new_value dbg))
                     (store ~dbg elt_chunk Assignment ~addr:addr'
                        ~new_value:(complex_im new_value dbg))))))
  | Pbigarray_float16 ->
    assert (match elt_chunk with Sixteen_unsigned -> true | _ -> false);
    let addr = addr ~ba_data_p ~index in
    let new_value = float16_of_float dbg new_value in
    return_unit dbg (store ~dbg elt_chunk Assignment ~addr ~new_value)
  | _ ->
    let addr = addr ~ba_data_p ~index in
    return_unit dbg (store ~dbg elt_chunk Assignment ~addr ~new_value)

(* Infix field address. Contrary to regular field addresses, these addresses are
   valid ocaml values, and can be live at gc points. *)

let infix_field_address ~dbg ptr n =
  if n = 0
  then ptr
  else Cmm.Cop (Cmm.Caddv, [ptr; int ~dbg (n * Arch.size_addr)], dbg)

(* Data items *)

let cint i = Cmm.Cint i

let cint32 i = Cmm.Cint32 (Nativeint.of_int32 i)

let cfloat32 f = Cmm.Csingle f

let cfloat f = Cmm.Cdouble f

let cvec128 bits = Cmm.Cvec128 bits

let cvec256 bits = Cmm.Cvec256 bits

let cvec512 bits = Cmm.Cvec512 bits

let symbol_address s = Cmm.Csymbol_address s

let symbol_offset s o = Cmm.Csymbol_offset (s, o)

let define_symbol symbol = [Cdefine_symbol symbol]

(* Cmm phrases *)

let cfunction decl = Cmm.Cfunction decl

let cdata d = Cmm.Cdata d

let fundecl fun_name fun_args fun_body fun_codegen_options fun_dbg fun_poll
    fun_ret_type =
  { Cmm.fun_name;
    fun_args;
    fun_body;
    fun_codegen_options;
    fun_dbg;
    fun_poll;
    fun_ret_type
  }

(* Gc root table *)

let gc_root_table syms =
  let table_symbol = make_symbol ?compilation_unit:None "gc_roots" in
  cdata
    (define_symbol (global_symbol ~ty:typ_out_of_heap_data_pointer table_symbol)
    @ List.map symbol_address syms
    @ [cint 0n])

let cmm_arith_size (e : Cmm.expression) =
  let rec cmm_arith_size0 (e : Cmm.expression) =
    match e with
    | Cop
        ( ( Caddi | Csubi | Cmuli | Cmulhi _ | Cdivi _ | Cmodi _ | Cand | Cor
          | Cxor | Cnot | Clsl | Clsr | Casr ),
          l,
          _ ) ->
      List.fold_left ( + ) 1 (List.map cmm_arith_size0 l)
    | _ -> 0
  in
  match e with
  | Cconst_int _ | Cconst_natint _ | Cconst_tagged_int _ | Cconst_float32 _
  | Cconst_float _ | Cconst_symbol _ | Cvar _ | Cconst_vec128 _
  | Cconst_vec256 _ | Cconst_vec512 _ | Cconst_mask _ ->
    Some 0
  | Cop _ -> Some (cmm_arith_size0 e)
  | Clet _ | Cphantom_let _ | Cname_for_debugger _ | Ctuple _ | Csequence _
  | Cifthenelse _ | Cswitch _ | Ccatch _ | Cexit _ | Cinvalid _ ->
    None

let pack_small_ints_into_word ~bits int_list dbg =
  if bits * List.length int_list > arch_bits
  then Misc.fatal_error "Cmm_helpers.pack_small_ints_into_word: too many bits";
  if Sys.big_endian
  then
    Misc.fatal_error
      "Big-endian platforms not yet supported for untagged arrays";
  let rec loop previously_packed = function
    | [] -> Misc.fatal_error "Can't pack an empty payload"
    | [a] -> lsl_int a (Cconst_int (previously_packed, dbg)) dbg
    | a :: rest ->
      (* values are sign-extended by default. We need to change zero-extend for
         the `or` operation to be correct. *)
      let a =
        lsl_int (zero_extend ~bits ~dbg a)
          (Cconst_int (previously_packed, dbg))
          dbg
      in
      or_int a (loop (previously_packed + bits) rest) dbg
  in
  (* The elements are bound first, the last one outermost, so that they are
     evaluated from right to left: helpers such as [or_int] can move a [Clet] or
     [Csequence] at the head of an operand (e.g. an external call) before the
     evaluation of the operands to its right. *)
  let rec bind_right_to_left bound = function
    | [] -> loop 0 bound
    | last :: rest ->
      bind "elt" last (fun last -> bind_right_to_left (last :: bound) rest)
  in
  bind_right_to_left [] (List.rev int_list)

let make_untagged_int8_array_payload dbg untagged_int8_list =
  let rec aux acc = function
    | [] -> List.rev acc
    | a :: b :: c :: d :: e :: f :: g :: h :: r ->
      let i = pack_small_ints_into_word ~bits:8 [a; b; c; d; e; f; g; h] dbg in
      aux (i :: acc) r
    | v ->
      let i = pack_small_ints_into_word ~bits:8 v dbg in
      List.rev (i :: acc)
  in
  aux [] untagged_int8_list

(* Allocation of a block with no scannable fields (an unboxed array) whose
   contents are [payload]: one expression per element of [memory_chunks], [size]
   words in all. A block too large for the minor heap is allocated first and
   then filled, from right to left as [Calloc] evaluates its arguments; the GC
   never reads the fields of such a block, so it may be exposed before it is
   filled (no [strict_init]). *)
let allocate_non_scannable_block ~tag ~size ~alloc_kind ~memory_chunks payload
    mode dbg =
  make_alloc_generic ~strict_init:false
    ~block_kind:(Mixed_block { scannable_prefix = 0 })
    ~mode ~alloc_block_kind:alloc_kind dbg tag size payload memory_chunks

let allocate_non_scannable_array ?(memory_chunk_of_last_word = Word_int)
    ?(memory_chunk = Word_int) ~make_payload ~tag_of_length ~alloc_kind
    ~elements mode dbg =
  let payload = make_payload dbg elements in
  let tag = tag_of_length (List.length elements) in
  let size = List.length payload in
  let memory_chunks =
    List.mapi
      (fun i _ ->
        if i = size - 1 then memory_chunk_of_last_word else memory_chunk)
      payload
  in
  allocate_non_scannable_block ~tag ~size ~alloc_kind ~memory_chunks payload
    mode dbg

let allocate_untagged_int8_array ~elements mode dbg =
  allocate_non_scannable_array ~make_payload:make_untagged_int8_array_payload
    ~tag_of_length:Unboxed_or_untagged_array_tags.untagged_int8_array_tag
    ~alloc_kind:Alloc_block_kind_int8_u_array ~elements mode dbg

let make_untagged_int16_array_payload dbg untagged_int16_list =
  let rec aux acc = function
    | [] -> List.rev acc
    | a :: b :: c :: d :: r ->
      let i = pack_small_ints_into_word ~bits:16 [a; b; c; d] dbg in
      aux (i :: acc) r
    | v ->
      let i = pack_small_ints_into_word ~bits:16 v dbg in
      List.rev (i :: acc)
  in
  aux [] untagged_int16_list

let allocate_untagged_int16_array ~elements mode dbg =
  allocate_non_scannable_array ~make_payload:make_untagged_int16_array_payload
    ~tag_of_length:Unboxed_or_untagged_array_tags.untagged_int16_array_tag
    ~alloc_kind:Alloc_block_kind_int16_u_array ~elements mode dbg

let make_unboxed_int32_array_payload dbg unboxed_int32_list =
  (* CR mshinwell/gbury: potential big-endian implementations:
   *
   *  let i =
   *    if big_endian
   *    then Cop (Clsl, [a; Cconst_int (32, dbg)], dbg)
   *    else a
   *  in
   *   ...
   *  let i =
   *    if big_endian
   *    then Cop (Cor, [Cop (Clsl, [a; Cconst_int (32, dbg)], dbg); b], dbg)
   *    else Cop (Cor, [a; Cop (Clsl, [b; Cconst_int (32, dbg)], dbg)], dbg)
   *  in
   *)
  if Sys.big_endian
  then
    Misc.fatal_error "Big-endian platforms not yet supported for unboxed arrays";
  let rec aux acc = function
    | [] -> List.rev acc
    | a :: [] -> List.rev (a :: acc)
    | a :: b :: r ->
      let i =
        Cop
          ( Cor,
            [ (* [a] is sign-extended by default. We need to change it to be
                 zero-extended for the `or` operation to be correct. *)
              zero_extend ~bits:32 a ~dbg;
              Cop (Clsl, [b; Cconst_int (32, dbg)], dbg) ],
            dbg )
      in
      aux (i :: acc) r
  in
  aux [] unboxed_int32_list

let allocate_unboxed_int32_array ~elements (mode : Cmm.Alloc_mode.t) dbg =
  allocate_non_scannable_array ~make_payload:make_unboxed_int32_array_payload
    ~tag_of_length:Unboxed_or_untagged_array_tags.unboxed_int32_array_tag
    ~alloc_kind:Alloc_block_kind_int32_u_array ~elements mode dbg

let make_unboxed_float32_array_payload dbg unboxed_float32_list =
  if Sys.big_endian
  then
    Misc.fatal_error "Big-endian platforms not yet supported for unboxed arrays";
  let rec aux acc = function
    | [] -> List.rev acc
    | a :: [] -> List.rev (a :: acc)
    | a :: b :: r ->
      let i =
        Cop
          ( Cpackf32,
            [ Cop (Creinterpret_cast Float_of_float32, [a], dbg);
              Cop (Creinterpret_cast Float_of_float32, [b], dbg) ],
            dbg )
      in
      aux (i :: acc) r
  in
  aux [] unboxed_float32_list

let allocate_unboxed_float32_array ~elements (mode : Cmm.Alloc_mode.t) dbg =
  (* Each word holds two packed elements, except for the last one when the
     number of elements is odd. *)
  let memory_chunk_of_last_word : memory_chunk =
    if List.length elements mod 2 = 0 then Double else Single { reg = Float32 }
  in
  allocate_non_scannable_array ~memory_chunk:Double ~memory_chunk_of_last_word
    ~make_payload:make_unboxed_float32_array_payload
    ~alloc_kind:Alloc_block_kind_float32_u_array
    ~tag_of_length:Unboxed_or_untagged_array_tags.unboxed_float32_array_tag
    ~elements mode dbg

let allocate_untagged_int_array ~elements (mode : Cmm.Alloc_mode.t) dbg =
  allocate_non_scannable_array
    ~make_payload:(fun _ l -> l)
    ~alloc_kind:Alloc_block_kind_int_u_array
    ~tag_of_length:(fun _ ->
      Unboxed_or_untagged_array_tags.untagged_int_array_tag)
    ~elements mode dbg

let allocate_unboxed_int64_array ~elements (mode : Cmm.Alloc_mode.t) dbg =
  allocate_non_scannable_array
    ~make_payload:(fun _ l -> l)
    ~alloc_kind:Alloc_block_kind_int64_u_array
    ~tag_of_length:(fun _ ->
      Unboxed_or_untagged_array_tags.unboxed_int64_array_tag)
    ~elements mode dbg

let allocate_unboxed_nativeint_array ~elements (mode : Cmm.Alloc_mode.t) dbg =
  allocate_non_scannable_array
    ~make_payload:(fun _ l -> l)
    ~alloc_kind:Alloc_block_kind_int64_u_array
    ~tag_of_length:(fun _ ->
      Unboxed_or_untagged_array_tags.unboxed_nativeint_array_tag)
    ~elements mode dbg

let allocate_unboxed_mask_array ~elements (mode : Cmm.Alloc_mode.t) dbg =
  allocate_non_scannable_array ~memory_chunk:Word_mask
    ~memory_chunk_of_last_word:Word_mask
    ~make_payload:(fun _ l -> l)
    ~alloc_kind:Alloc_block_kind_mask_u_array
    ~tag_of_length:(fun _ ->
      Unboxed_or_untagged_array_tags.unboxed_mask_array_tag)
    ~elements mode dbg

let allocate_unboxed_vector_array ~ints_per_vec ~alloc_kind ~memory_chunk ~tag
    ~elements mode dbg =
  allocate_non_scannable_block ~tag
    ~size:(ints_per_vec * List.length elements)
    ~alloc_kind
    ~memory_chunks:(List.map (fun _ -> memory_chunk) elements)
    elements mode dbg

let allocate_unboxed_vec128_array ~elements mode dbg =
  allocate_unboxed_vector_array ~ints_per_vec:ints_per_vec128
    ~alloc_kind:Alloc_block_kind_vec128_u_array
    ~memory_chunk:Onetwentyeight_unaligned
    ~tag:Unboxed_or_untagged_array_tags.unboxed_vec128_array_tag ~elements mode
    dbg

let allocate_unboxed_vec256_array ~elements mode dbg =
  allocate_unboxed_vector_array ~ints_per_vec:ints_per_vec256
    ~alloc_kind:Alloc_block_kind_vec256_u_array
    ~memory_chunk:Twofiftysix_unaligned
    ~tag:Unboxed_or_untagged_array_tags.unboxed_vec256_array_tag ~elements mode
    dbg

let allocate_unboxed_vec512_array ~elements mode dbg =
  allocate_unboxed_vector_array ~ints_per_vec:ints_per_vec512
    ~alloc_kind:Alloc_block_kind_vec512_u_array
    ~memory_chunk:Fivetwelve_unaligned
    ~tag:Unboxed_or_untagged_array_tags.unboxed_vec512_array_tag ~elements mode
    dbg

(* Drop internal optional arguments from exported interface *)
let block_header x y = block_header x y

let dls_get ~dbg = Cop (Cdls_get, [], dbg)

let tls_get ~dbg = Cop (Ctls_get, [], dbg)

let domain_index ~dbg = Cop (Cdomain_index, [], dbg)

let thread_self_id ~dbg = Cop (Cthread_self_id, [], dbg)

let perform ~dbg ~returns eff =
  let cont =
    make_alloc dbg ~tag:Runtimetags.cont_tag
      [int_const dbg 0; int_const dbg 0]
      ~mode:Cmm.Alloc_mode.Heap ~strict_init:false
  in
  (* Rc_normal means "allow tailcalls". Preventing them here by using Rc_nontail
     improves backtraces of paused fibers. *)
  let sym = Cmm.global_symbol ~ty:typ_code_pointer "caml_perform" in
  Cop
    ( Capply
        { result_type = typ_val;
          region = Rc_nontail;
          callees = Some [sym];
          returns
        },
      [Cconst_symbol (sym, dbg); eff; cont],
      dbg )

let with_stack ~dbg ~valuec ~exnc ~effc ~f ~arg ~returns =
  let sym = Cmm.global_symbol ~ty:typ_code_pointer "caml_runstack" in
  Cop
    ( Capply
        { result_type = typ_val;
          region = Rc_normal;
          callees = Some [sym];
          returns
        },
      [ Cconst_symbol
          (Cmm.global_symbol ~ty:typ_code_pointer "caml_runstack", dbg);
        Cop
          ( Cextcall
              { func = "caml_alloc_stack";
                ty = typ_val;
                alloc = true;
                builtin = false;
                returns = true;
                effects = Arbitrary_effects;
                coeffects = Has_coeffects;
                ty_args = [XInt; XInt; XInt]
              },
            [valuec; exnc; effc],
            dbg );
        f;
        arg ],
      dbg )

let with_stack_preemptible ~dbg ~valuec ~exnc ~effc ~handle_tick ~f ~arg
    ~returns =
  let sym = Cmm.global_symbol ~ty:typ_code_pointer "caml_runstack" in
  Cop
    ( Capply
        { result_type = typ_val;
          region = Rc_normal;
          callees = Some [sym];
          returns
        },
      [ Cconst_symbol
          (Cmm.global_symbol ~ty:typ_code_pointer "caml_runstack", dbg);
        Cop
          ( Cextcall
              { func = "caml_alloc_stack_preemptible";
                ty = typ_val;
                alloc = true;
                builtin = false;
                returns = true;
                effects = Arbitrary_effects;
                coeffects = Has_coeffects;
                ty_args = [XInt; XInt; XInt; XInt]
              },
            [valuec; exnc; effc; handle_tick],
            dbg );
        f;
        arg ],
      dbg )

(* Rc_normal is required for [continue], [discontinue], and
   [discontinue_with_backtrace], because there are some uses of effects with
   repeated resumes, and these should consume O(1) stack space by tail-calling
   the runtime resume function. *)

let continue ~dbg ~cont ~value ~returns =
  let sym = Cmm.global_symbol ~ty:typ_code_pointer "caml_continue" in
  Cop
    ( Capply
        { result_type = typ_val;
          region = Rc_normal;
          callees = Some [sym];
          returns
        },
      [Cconst_symbol (sym, dbg); cont; value],
      dbg )

let discontinue ~dbg ~cont ~exn ~returns =
  let sym = Cmm.global_symbol ~ty:typ_code_pointer "caml_discontinue" in
  Cop
    ( Capply
        { result_type = typ_val;
          region = Rc_normal;
          callees = Some [sym];
          returns
        },
      [Cconst_symbol (sym, dbg); cont; exn],
      dbg )

let discontinue_with_backtrace ~dbg ~cont ~exn ~bt ~returns =
  let sym =
    Cmm.global_symbol ~ty:typ_code_pointer "caml_discontinue_with_backtrace"
  in
  Cop
    ( Capply
        { result_type = typ_val;
          region = Rc_normal;
          callees = Some [sym];
          returns
        },
      [Cconst_symbol (sym, dbg); cont; exn; bt],
      dbg )

let reperform ~dbg ~eff ~cont ~last_fiber ~returns =
  (* Rc_normal is required here, this is used in tail position and should tail
     call. *)
  let sym = Cmm.global_symbol ~ty:typ_code_pointer "caml_reperform" in
  Cop
    ( Capply
        { result_type = typ_val;
          region = Rc_normal;
          callees = Some [sym];
          returns
        },
      [Cconst_symbol (sym, dbg); eff; cont; last_fiber],
      dbg )

let poll ~dbg = return_unit dbg (Cop (Cpoll, [], dbg))

let cpu_relax ~dbg =
  let pause = return_unit dbg (Cop (Cpause, [], dbg)) in
  if Config.poll_insertion then pause else sequence pause (poll ~dbg)

module Scalar_type = struct
  module Float_width = struct
    type t = Cmm.float_width =
      | Float64
      | Float32

    let[@inline] static_cast ~dbg ~src ~dst exp =
      match src, dst with
      | Float64, Float64 -> exp
      | Float32, Float32 -> exp
      | Float32, Float64 -> float_of_float32 ~dbg exp
      | Float64, Float32 -> float32_of_float ~dbg exp
  end

  module Signedness = struct
    type t =
      | Signed
      | Unsigned

    let equal (x : t) (y : t) = x = y

    let print ppf t =
      match t with
      | Signed -> Format.pp_print_string ppf "signed"
      | Unsigned -> Format.pp_print_string ppf "unsigned"
  end

  module Bit_width_and_signedness : sig
    (** An integer with signedness [signedness t] that fits into a
        general-purpose register. It is canonically stored in twos-complement
        representation, in the lower [bits] bits of its container (whether that
        be memory or a register), and is sign- or zero-extended to fill the
        entire container. *)
    type t [@@immediate]

    val create_exn : bit_width:int -> signedness:Signedness.t -> t

    val bit_width : t -> int

    val signedness : t -> Signedness.t

    val equal : t -> t -> bool
  end = struct
    (* [signedness t] is stored in the low bit of [t], and [bit_width t] is
       stored in the remaining high bits of [t]. We use this encoding to fit [t]
       into an immediate value. This is worth trying since we expect to create
       one of these for ~every integer operation, so it should cut down on
       garbage *)
    type t = { bit_width_and_signedness : int } [@@unboxed]

    let[@inline] equal { bit_width_and_signedness = x }
        { bit_width_and_signedness = y } =
      Int.equal x y

    let[@inline] bit_width { bit_width_and_signedness } =
      bit_width_and_signedness lsr 1

    let[@inline] signedness { bit_width_and_signedness } =
      match bit_width_and_signedness land 1 with
      | 0 -> Signedness.Signed
      | 1 -> Signedness.Unsigned
      | _ -> assert false

    let[@inline] int_of_signedness : Signedness.t -> int = function
      | Signed -> 0
      | Unsigned -> 1

    let[@inline] create_exn ~bit_width ~signedness =
      assert (0 < bit_width && bit_width <= arch_bits);
      { bit_width_and_signedness =
          (bit_width lsl 1) + int_of_signedness signedness
      }
  end

  module Integral_type = struct
    include Bit_width_and_signedness

    let[@inline] with_signedness t ~signedness =
      create_exn ~bit_width:(bit_width t) ~signedness

    let[@inline] signed t = with_signedness t ~signedness:Signed

    let[@inline] unsigned t = with_signedness t ~signedness:Unsigned

    (** Determines whether [dst] can represent every value of [src], preserving
        sign *)
    let[@inline] can_cast_without_losing_information ~src ~dst =
      match signedness src, signedness dst with
      | Signed, Signed | Unsigned, Unsigned -> bit_width src <= bit_width dst
      | Unsigned, Signed -> bit_width src < bit_width dst
      | Signed, Unsigned -> false

    let[@inline] static_cast ~dbg ~src ~dst exp =
      if can_cast_without_losing_information ~src ~dst
      then
        (* Since [Bit_width_and_signedness] represents sign- or zero-extended
           expressions, this is a no-op *)
        exp
      else
        match signedness dst with
        | Signed -> sign_extend ~bits:(bit_width dst) exp ~dbg
        | Unsigned -> zero_extend ~bits:(bit_width dst) exp ~dbg

    let[@inline] conjugate ~outer ~inner ~dbg ~f x =
      x
      |> static_cast ~src:outer ~dst:inner ~dbg
      |> f
      |> static_cast ~src:inner ~dst:outer ~dbg
  end

  module Integer = struct
    include Integral_type

    let print ppf t =
      Format.fprintf ppf "%a int%d" Signedness.print (signedness t)
        (bit_width t)

    let nativeint = create_exn ~bit_width:arch_bits ~signedness:Signed
  end

  (** An {!Integer.t} but with the additional stipulation that its container
      must reserve its lowest bit to be 1. The [bit_width] field includes this
      bit. *)
  module Tagged_integer = struct
    include Integral_type

    let[@inline] create_exn ~bit_width_including_tag_bit:bit_width ~signedness =
      assert (bit_width > 1);
      create_exn ~bit_width ~signedness

    let immediate =
      create_exn ~bit_width_including_tag_bit:arch_bits ~signedness:Signed

    let[@inline] bit_width_including_tag_bit t = bit_width t

    let[@inline] bit_width_excluding_tag_bit t = bit_width t - 1

    let[@inline] untagged t =
      Integer.create_exn
        ~bit_width:(bit_width_excluding_tag_bit t)
        ~signedness:(signedness t)

    let[@inline] untag ~dbg t exp =
      let exp = as_naked_int ~dbg exp in
      match signedness t with
      | Signed -> asr_const exp 1 dbg
      | Unsigned -> lsr_const exp 1 dbg

    let[@inline] static_cast ~dbg ~src ~dst exp =
      if can_cast_without_losing_information ~src ~dst
      then exp
      else
        naked_int_as_tagged_int ~dbg
          (static_cast ~dbg ~src ~dst (as_naked_int ~dbg exp))

    let[@inline] conjugate ~outer ~inner ~dbg ~f x =
      x
      |> static_cast ~src:outer ~dst:inner ~dbg
      |> f
      |> static_cast ~src:inner ~dst:outer ~dbg

    let print ppf t =
      Format.fprintf ppf "tagged %a int%d" Signedness.print (signedness t)
        (bit_width_excluding_tag_bit t)
  end

  module Integral = struct
    type t =
      | Untagged of Integer.t
      | Tagged of Tagged_integer.t

    let nativeint = Untagged Integer.nativeint

    let[@inline] untagged_or_identity = function
      | Untagged t -> t
      | Tagged t -> Tagged_integer.untagged t

    let signedness = function
      | Untagged t -> Integer.signedness t
      | Tagged t -> Tagged_integer.signedness t

    let with_signedness t ~signedness =
      match t with
      | Untagged t -> Untagged (Integer.with_signedness t ~signedness)
      | Tagged t -> Tagged (Tagged_integer.with_signedness t ~signedness)

    let[@inline] signed t = with_signedness t ~signedness:Signed

    let[@inline] unsigned t = with_signedness t ~signedness:Unsigned

    let[@inline] equal x y =
      match x, y with
      | Untagged x, Untagged y -> Integer.equal x y
      | Untagged _, _ -> false
      | Tagged x, Tagged y -> Tagged_integer.equal x y
      | Tagged _, _ -> false

    let print ppf t =
      match t with
      | Untagged untagged -> Integer.print ppf untagged
      | Tagged tagged -> Tagged_integer.print ppf tagged

    let[@inline] can_cast_without_losing_information ~src ~dst =
      Integer.can_cast_without_losing_information
        ~src:(untagged_or_identity src) ~dst:(untagged_or_identity dst)

    let static_cast ~dbg ~src ~dst exp =
      match src, dst with
      | Untagged src, Untagged dst -> Integer.static_cast ~dbg ~src ~dst exp
      | Tagged src, Tagged dst -> Tagged_integer.static_cast ~dbg ~src ~dst exp
      | Untagged src, Tagged dst ->
        tag_int
          (Integer.static_cast ~dbg ~src ~dst:(Tagged_integer.untagged dst) exp)
          dbg
      | Tagged src, Untagged dst ->
        Integer.static_cast ~dbg
          ~src:(Tagged_integer.untagged src)
          ~dst
          (Tagged_integer.untag ~dbg src exp)

    let[@inline] conjugate ~outer ~inner ~dbg ~f x =
      x
      |> static_cast ~src:outer ~dst:inner ~dbg
      |> f
      |> static_cast ~src:inner ~dst:outer ~dbg
  end

  type t =
    | Integral of Integral.t
    | Float of Float_width.t

  let static_cast ~dbg ~src ~dst exp =
    match src, dst with
    | Integral src, Integral dst -> Integral.static_cast ~dbg ~src ~dst exp
    | Float src, Float dst -> Float_width.static_cast ~dbg ~src ~dst exp
    | Integral src, Float dst ->
      let float_of_int_arg = Integral.nativeint in
      if
        not
          (Integral.can_cast_without_losing_information ~src
             ~dst:float_of_int_arg)
      then
        Misc.fatal_errorf "static_cast: casting %a to float is not implemented"
          Integral.print src
      else
        unary (Cstatic_cast (Float_of_int64 dst)) ~dbg
          (Integral.static_cast exp ~dbg ~src ~dst:float_of_int_arg)
    | Float src, Integral dst -> (
      match Integral.signedness dst with
      | Unsigned ->
        Misc.fatal_errorf
          "static_cast: casting floats to unsigned values is not implemented"
      | Signed ->
        (* we can truncate because casting from float -> int is unspecified when
           the rounded value doesn't fit in the integral type. We can't promote
           since nativeint is already the largest integral type supported
           here. *)
        let exp = unary (Cstatic_cast (Int64_of_float src)) exp ~dbg in
        let src = Integral.nativeint in
        (* assert that nativeint is indeed the largest integer width *)
        assert (Integral.can_cast_without_losing_information ~src:dst ~dst:src);
        Integral.static_cast exp ~dbg ~src ~dst)

  let[@inline] conjugate ~outer ~inner ~dbg ~f x =
    x
    |> static_cast ~src:outer ~dst:inner ~dbg
    |> f
    |> static_cast ~src:inner ~dst:outer ~dbg

  module Untagged = struct
    type numeric = t

    type t =
      | Untagged of Integer.t
      | Float of float_width

    let to_numeric : t -> numeric = function
      | Untagged width -> Integral (Untagged width)
      | Float float -> Float float

    let[@inline] static_cast ~dbg ~src ~dst exp =
      static_cast ~dbg ~src:(to_numeric src) ~dst:(to_numeric dst) exp
  end
end

(* Atomics *)

type atomic_offset =
  | Field_index of
      { index : expression;
        index_type : Scalar_type.Integral.t
      }
  | Byte_offset of
      { offset : expression;
        offset_type : Scalar_type.Integral.t
      }

let tagged_immediate =
  Scalar_type.Integral.Tagged Scalar_type.Tagged_integer.immediate

let untagged_nativeint = Scalar_type.Integral.nativeint

let atomic_field_index_for_extcall offset dbg =
  match offset with
  | Field_index { index; index_type } ->
    Scalar_type.Integral.static_cast index ~dbg ~src:index_type
      ~dst:tagged_immediate
  | Byte_offset { offset; offset_type } ->
    let offset =
      Scalar_type.Integral.static_cast offset ~dbg ~src:offset_type
        ~dst:untagged_nativeint
    in
    (* can use lsr here because byte offset is nonnegative *)
    (* The following is only correct if [offset] is a multiple of the word size. Today,
       this always holds for value fields, but it might not for offsets derived from
       external pointers. We'll need to document this restriction in any library where we
       allow creation of pointers to external data. *)
    tag_int (lsr_int offset (Cconst_int (log2_size_addr, dbg)) dbg) dbg

let atomic_address block offset dbg =
  match offset with
  | Field_index { index; index_type } ->
    let index =
      Scalar_type.Integral.static_cast index ~dbg ~src:index_type
        ~dst:tagged_immediate
    in
    field_address_computed block index dbg
  | Byte_offset { offset; offset_type } ->
    let offset =
      Scalar_type.Integral.static_cast offset ~dbg ~src:offset_type
        ~dst:untagged_nativeint
    in
    add_int_addr block offset dbg

let atomic_load ~dbg (imm_or_ptr : Lambda.immediate_or_pointer) block offset =
  let load memory_chunk =
    Cop (mk_load_atomic memory_chunk, [atomic_address block offset dbg], dbg)
  in
  match imm_or_ptr with
  | Immediate | Gc_ignorable ->
    naked_int_as_val ~dbg
      (Lambda.scannable_class_of_immediate_or_pointer imm_or_ptr)
      (load Word_int)
  | Pointer -> load Word_val

let atomic_extcall_name base_name (mode : Lambda.modify_mode) =
  match mode with
  | Modify_heap -> base_name
  | Modify_maybe_stack -> base_name ^ "_local"

let atomic_exchange_extcall ~dbg imm_or_ptr ~mode block offset ~new_value =
  Cop
    ( Cextcall
        { func = atomic_extcall_name "caml_atomic_exchange_field" mode;
          builtin = false;
          returns = true;
          effects = Arbitrary_effects;
          coeffects = Has_coeffects;
          ty =
            machtype_of_scannable_class
              (Lambda.scannable_class_of_immediate_or_pointer imm_or_ptr);
          ty_args = [];
          alloc = false
        },
      [block; atomic_field_index_for_extcall offset dbg; new_value],
      dbg )

let atomic_exchange ~dbg (imm_or_ptr : Lambda.immediate_or_pointer) ~mode block
    offset ~new_value =
  match imm_or_ptr with
  | Immediate | Gc_ignorable ->
    let op =
      Catomic
        { op = Exchange;
          size =
            Word_val (Lambda.scannable_class_of_immediate_or_pointer imm_or_ptr)
        }
    in
    if Proc.operation_supported op
    then Cop (op, [new_value; atomic_address block offset dbg], dbg)
    else atomic_exchange_extcall ~dbg imm_or_ptr ~mode block offset ~new_value
  | Pointer ->
    atomic_exchange_extcall ~dbg imm_or_ptr ~mode block offset ~new_value

(* The input is a tagged integer, and so is the result, if any. Both are
   operated on as naked integers. *)
let atomic_arith ~dbg ~op ~untag ~ext_name block offset i =
  let i = as_naked_int ~dbg i in
  let i = if untag then decr_int i dbg else i in
  let op = Catomic { op; size = Sixtyfour } in
  if Proc.operation_supported op
  then Cop (op, [i; atomic_address block offset dbg], dbg)
  else
    Cop
      ( Cextcall
          { func = ext_name;
            builtin = false;
            returns = true;
            effects = Arbitrary_effects;
            coeffects = Has_coeffects;
            ty = typ_naked_int;
            ty_args = [];
            alloc = false
          },
        [block; atomic_field_index_for_extcall offset dbg; i],
        dbg )

let atomic_fetch_and_add ~dbg atomic offset i =
  naked_int_as_tagged_int ~dbg
    (atomic_arith ~dbg ~untag:true ~op:Fetch_and_add
       ~ext_name:"caml_atomic_fetch_add_field" atomic offset i)

let atomic_add ~dbg atomic offset i =
  atomic_arith ~dbg ~untag:true ~op:Add ~ext_name:"caml_atomic_add_field" atomic
    offset i
  |> return_unit dbg

let atomic_sub ~dbg atomic offset i =
  atomic_arith ~dbg ~untag:true ~op:Sub ~ext_name:"caml_atomic_sub_field" atomic
    offset i
  |> return_unit dbg

let atomic_land ~dbg atomic offset i =
  atomic_arith ~dbg ~untag:false ~op:Land ~ext_name:"caml_atomic_land_field"
    atomic offset i
  |> return_unit dbg

let atomic_lor ~dbg atomic offset i =
  atomic_arith ~dbg ~untag:false ~op:Lor ~ext_name:"caml_atomic_lor_field"
    atomic offset i
  |> return_unit dbg

let atomic_lxor ~dbg atomic offset i =
  atomic_arith ~dbg ~untag:true ~op:Lxor ~ext_name:"caml_atomic_lxor_field"
    atomic offset i
  |> return_unit dbg

let atomic_compare_and_set_extcall ~dbg ~mode block offset ~old_value ~new_value
    =
  Cop
    ( Cextcall
        { func = atomic_extcall_name "caml_atomic_cas_field" mode;
          builtin = false;
          returns = true;
          effects = Arbitrary_effects;
          coeffects = Has_coeffects;
          ty = typ_tagged_int;
          ty_args = [];
          alloc = false
        },
      [block; atomic_field_index_for_extcall offset dbg; old_value; new_value],
      dbg )

let atomic_compare_and_set ~dbg (imm_or_ptr : Lambda.immediate_or_pointer) ~mode
    block offset ~old_value ~new_value =
  match imm_or_ptr with
  | Immediate | Gc_ignorable ->
    (* [imm_or_ptr] describes the two operands. The atomic can hold a value of
       another class, which a failed comparison leaves in it. *)
    let op = Catomic { op = Compare_set; size = Word_val any_value_class } in
    if Proc.operation_supported op
    then
      (* Use a bind to ensure [tag_int] gets optimised. *)
      bind "res"
        (Cop (op, [old_value; new_value; atomic_address block offset dbg], dbg))
        (fun a2 -> tag_int a2 dbg)
    else
      atomic_compare_and_set_extcall ~dbg ~mode block offset ~old_value
        ~new_value
  | Pointer ->
    atomic_compare_and_set_extcall ~dbg ~mode block offset ~old_value ~new_value

let atomic_compare_exchange_extcall ~dbg ~atomic_kind ~mode block offset
    ~old_value ~new_value =
  Cop
    ( Cextcall
        { func = atomic_extcall_name "caml_atomic_compare_exchange_field" mode;
          builtin = false;
          returns = true;
          effects = Arbitrary_effects;
          coeffects = Has_coeffects;
          ty =
            machtype_of_scannable_class
              (Lambda.scannable_class_of_immediate_or_pointer atomic_kind);
          ty_args = [];
          alloc = false
        },
      [block; atomic_field_index_for_extcall offset dbg; old_value; new_value],
      dbg )

let atomic_compare_exchange ~dbg ~(atomic_kind : Lambda.immediate_or_pointer)
    ~(args_kind : Lambda.immediate_or_pointer) ~mode block offset ~old_value
    ~new_value =
  match args_kind with
  | Immediate | Gc_ignorable ->
    (* No write barrier is needed, but a failed comparison returns the contents
       of the atomic, which may be a pointer into the OCaml heap. *)
    let op =
      Catomic
        { op = Compare_exchange;
          size =
            Word_val
              (Lambda.scannable_class_of_immediate_or_pointer atomic_kind)
        }
    in
    if Proc.operation_supported op
    then Cop (op, [old_value; new_value; atomic_address block offset dbg], dbg)
    else
      atomic_compare_exchange_extcall ~dbg ~atomic_kind ~mode block offset
        ~old_value ~new_value
  | Pointer ->
    atomic_compare_exchange_extcall ~dbg ~atomic_kind ~mode block offset
      ~old_value ~new_value
