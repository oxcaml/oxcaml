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

open Format
open Asttypes
open Primitive
open Lambda

let unboxed_integer_suffix = function
  | Untagged_int8 -> "int8"
  | Untagged_int16 -> "int16"
  | Untagged_int -> "int"
  | Unboxed_nativeint -> "nativeint"
  | Unboxed_int32 -> "int32"
  | Unboxed_int64 -> "int64"

let unboxed_float_suffix = function
  | Unboxed_float64 -> "float"
  | Unboxed_float32 -> "float32"

let unboxed_vector_suffix = function
  | Unboxed_vec128 -> "vec128"
  | Unboxed_vec256 -> "vec256"
  | Unboxed_vec512 -> "vec512"

(* Uses in most contexts get the "unboxed_" prefix *)
let unboxed_integer ui = "unboxed_" ^ unboxed_integer_suffix ui
let unboxed_float uf = "unboxed_" ^ unboxed_float_suffix uf
let unboxed_vector uv = "unboxed_" ^ unboxed_vector_suffix uv

(* As a layout it's just the name *)
let unboxed_integer_layout = unboxed_integer_suffix
let unboxed_float_layout = unboxed_float_suffix
let unboxed_vector_layout = unboxed_vector_suffix

let boxed_integer = function
  | Boxed_nativeint -> "nativeint"
  | Boxed_int32 -> "int32"
  | Boxed_int64 -> "int64"

let boxed_float = function
  | Boxed_float64 -> "float"
  | Boxed_float32 -> "float32"

let boxed_vector = function
  | Boxed_vec128 -> "vec128"
  | Boxed_vec256 -> "vec256"
  | Boxed_vec512 -> "vec512"

let vector_width = function
  | Boxed_vec128 -> "128"
  | Boxed_vec256 -> "256"
  | Boxed_vec512 -> "512"

(* The classes that are printed by name. Null is printed separately. A class
   without a name is printed whole, with null, by [Scannable.Class.print]. *)
type scannable_class_name =
  | Generic
  | Int
  | Gcignorable
  | Unnamed

let scannable_class_name cls =
  match
    Scannable.Class.may_be_tagged_int cls,
    Scannable.Class.may_be_ooh_block cls,
    Scannable.Class.may_be_heap_block cls
  with
  | true, true, true -> Generic
  | true, false, false -> Int
  | true, true, false -> Gcignorable
  | _, _, _ -> Unnamed

(* The class of the elements of an array of values. [or_null] says whether a
   named class gets the suffix [_or_null] when an element may be null. *)
let array_element_class_gen ~or_null cls =
  let or_null name =
    if or_null && Scannable.Class.may_be_null cls
    then name ^ "_or_null"
    else name
  in
  match scannable_class_name cls with
  | Generic -> or_null "addr"
  | Int -> or_null "int"
  | Gcignorable -> or_null "gcignorableaddr"
  | Unnamed -> Format.asprintf "%a" Scannable.Class.print cls

let array_element_class cls = array_element_class_gen ~or_null:true cls

let rec scannable_product_element_kinds_gen ~or_null kinds =
  "["
  ^ String.concat "; "
      (List.map (scannable_product_element_kind ~or_null) kinds)
  ^ "]"

and scannable_product_element_kind ~or_null = function
  | Pvalue_scannable cls -> array_element_class_gen ~or_null cls
  | Pproduct_scannable kinds ->
    scannable_product_element_kinds_gen ~or_null kinds

let scannable_product_element_kinds kinds =
  scannable_product_element_kinds_gen ~or_null:true kinds

let rec ignorable_product_element_kinds_gen ~or_null kinds =
  "["
  ^ String.concat "; "
      (List.map (ignorable_product_element_kind ~or_null) kinds)
  ^ "]"

and ignorable_product_element_kind ~or_null = function
  | Pvalue_ignorable cls ->
    array_element_class_gen ~or_null (cls :> Scannable.Class.t)
  | Punboxedfloat_ignorable f -> unboxed_float f
  | Punboxedvector_ignorable v -> unboxed_vector v
  | Punboxedoruntaggedint_ignorable i -> unboxed_integer i
  | Pproduct_ignorable kinds ->
    ignorable_product_element_kinds_gen ~or_null kinds

let ignorable_product_element_kinds kinds =
  ignorable_product_element_kinds_gen ~or_null:true kinds

let array_kind_gen ~or_null = function
  | Pgenarray -> "gen"
  | Pvaluearray cls -> array_element_class_gen ~or_null cls
  | Pfloatarray -> "float"
  | Punboxedfloatarray f -> unboxed_float f
  | Punboxedoruntaggedintarray i -> unboxed_integer i
  | Punboxedvectorarray v -> unboxed_vector v
  | Punboxedmaskarray -> "unboxed_mask"
  | Pgcscannableproductarray kinds ->
    "scannableproduct " ^ scannable_product_element_kinds_gen ~or_null kinds
  | Pgcignorableproductarray kinds ->
    "ignorableproduct " ^ ignorable_product_element_kinds_gen ~or_null kinds
  | Punspecializedarray -> "unspecialized"

let array_kind kind = array_kind_gen ~or_null:true kind

let array_kind_without_or_null kind = array_kind_gen ~or_null:false kind

let array_mut = function
  | Mutable -> "array"
  | Immutable | Immutable_unique -> "iarray"

let array_ref_kind ppf k =
  let pp_mode ppf = function
    | Alloc_heap -> ()
    | Alloc_local -> fprintf ppf "(local)"
  in
  match k with
  | Pgenarray_ref mode -> fprintf ppf "gen%a" pp_mode mode
  | Pvaluearray_ref cls -> pp_print_string ppf (array_element_class cls)
  | Pfloatarray_ref mode -> fprintf ppf "float%a" pp_mode mode
  | Punboxedfloatarray_ref Unboxed_float64 -> fprintf ppf "unboxed_float"
  | Punboxedfloatarray_ref Unboxed_float32 -> fprintf ppf "unboxed_float32"
  | Punboxedoruntaggedintarray_ref i -> pp_print_string ppf (unboxed_integer i)
  | Punboxedvectorarray_ref Unboxed_vec128 -> fprintf ppf "unboxed_vec128"
  | Punboxedvectorarray_ref Unboxed_vec256 -> fprintf ppf "unboxed_vec256"
  | Punboxedvectorarray_ref Unboxed_vec512 -> fprintf ppf "unboxed_vec512"
  | Punboxedmaskarray_ref -> fprintf ppf "unboxed_mask"
  | Pgcscannableproductarray_ref kinds ->
    fprintf ppf "scannableproduct %s" (scannable_product_element_kinds kinds)
  | Pgcignorableproductarray_ref kinds ->
    fprintf ppf "ignorableproduct %s" (ignorable_product_element_kinds kinds)
  | Punspecializedarray_ref mode -> fprintf ppf "unspecialized%a" pp_mode mode

let modify_mode = function
  | Modify_heap -> ""
  | Modify_maybe_stack -> "(maybe-stack)"

let array_index_kind ppf k =
  match k with
  | Ptagged_int_index -> fprintf ppf "int"
  | Punboxed_or_untagged_integer_index i ->
    pp_print_string ppf (unboxed_integer i)

let array_set_kind ppf k =
  let pp_mode ppf = function
    | Modify_heap -> ()
    | Modify_maybe_stack -> fprintf ppf "(local)"
  in
  match k with
  | Pgenarray_set mode -> fprintf ppf "gen%a" pp_mode mode
  | Pvaluearray_set (cls, mode) ->
    pp_print_string ppf (array_element_class cls);
    (* The mode has no effect on a store that needs no write barrier. *)
    if not (Scannable.Class.is_gc_ignorable cls) then pp_mode ppf mode
  | Pfloatarray_set -> fprintf ppf "float"
  | Punboxedfloatarray_set Unboxed_float64 -> fprintf ppf "unboxed_float"
  | Punboxedfloatarray_set Unboxed_float32 -> fprintf ppf "unboxed_float32"
  | Punboxedoruntaggedintarray_set i -> pp_print_string ppf (unboxed_integer i)
  | Punboxedvectorarray_set Unboxed_vec128 -> fprintf ppf "unboxed_vec128"
  | Punboxedvectorarray_set Unboxed_vec256 -> fprintf ppf "unboxed_vec256"
  | Punboxedvectorarray_set Unboxed_vec512 -> fprintf ppf "unboxed_vec512"
  | Punboxedmaskarray_set -> fprintf ppf "unboxed_mask"
  | Pgcscannableproductarray_set (mode, kinds) ->
    fprintf ppf "scannableproduct%a %s" pp_mode mode
      (scannable_product_element_kinds kinds)
  | Pgcignorableproductarray_set kinds ->
    fprintf ppf "ignorableproduct %s" (ignorable_product_element_kinds kinds)
  | Punspecializedarray_set mode -> fprintf ppf "unspecialized%a" pp_mode mode

let locality_mode_if_local = function
  | Alloc_heap -> ""
  | Alloc_local -> "local"

let locality_mode ppf = function
  | Alloc_heap -> fprintf ppf "heap"
  | Alloc_local -> fprintf ppf "local"

let rec mixed_block_element print_value_kind ppf el =
  match el with
  | Value vk -> print_value_kind ppf vk
  | Float_boxed _ -> fprintf ppf "float"
  | Float32 -> fprintf ppf "float32"
  | Float64 -> fprintf ppf "float64"
  | Bits8 -> fprintf ppf "bits8"
  | Bits16 -> fprintf ppf "bits16"
  | Bits32 -> fprintf ppf "bits32"
  | Bits64 -> fprintf ppf "bits64"
  | Vec128 -> fprintf ppf "vec128"
  | Vec256 -> fprintf ppf "vec256"
  | Vec512 -> fprintf ppf "vec512"
  | Mask -> fprintf ppf "mask"
  | Word -> fprintf ppf "word"
  | Untagged_immediate -> fprintf ppf "untagged_immediate"
  | Void -> fprintf ppf "void"
  | Product shape ->
    fprintf ppf "product %a"
      (Format.pp_print_list ~pp_sep:(fun ppf () -> fprintf ppf ",@ ")
         (mixed_block_element print_value_kind)) (Array.to_list shape)
  | Splice_variable id -> fprintf ppf "$%a" Layout_ident.print id

let constructor_shape print_value_kind ppf shape =
  match shape with
  | Constructor_shape_undetermined -> fprintf ppf "?"
  | Constructor_shape_uniform fields ->
     Format.pp_print_list ~pp_sep:(fun ppf () -> fprintf ppf ",@ ")
       print_value_kind ppf fields
  | Constructor_shape_mixed shape->
    fprintf ppf "%a"
      (Format.pp_print_list ~pp_sep:(fun ppf () -> fprintf ppf ",@ ")
         (mixed_block_element print_value_kind)) (Array.to_list shape)

let tag_and_constructor_shape print_value_kind ppf (tag, shape) =
  fprintf ppf "@[<hov 1>[%d:@ %a]@]"
    tag
    (constructor_shape print_value_kind)
    shape

let variant_kind print_value_kind ppf ~consts ~non_consts =
  fprintf ppf "@[<hov 1>(consts (%a))@ (non_consts (%a))@]"
    (Format.pp_print_list ~pp_sep:Format.pp_print_space Format.pp_print_int)
    consts
    (Format.pp_print_list ~pp_sep:Format.pp_print_space
      (tag_and_constructor_shape print_value_kind))
    non_consts

let or_null_suffix ppf null =
  if null then fprintf ppf "_or_null"

(* The kinds that have a short syntax. Null is printed separately. *)
type value_kind_syntax =
  | Class of Scannable.Class.t
  | Block of value_shape
  | Variant of
      { consts : int list;
        non_consts : (int * constructor_shape) list
      }
  | Other

let value_kind_syntax (vk : Lambda.value_kind) =
  match vk with
  | { tagged_ints = No_tagged_ints | Any_tagged_int;
      blocks = No_blocks | Blocks { shape = None; location = _ };
      null = _ } ->
    Class (Lambda.scannable_class_of_value_kind vk)
  | { tagged_ints = Tagged_ints consts; blocks = No_blocks; null = _ } ->
    Variant { consts; non_consts = [] }
  | { tagged_ints = Tagged_ints consts;
      blocks =
        Blocks { shape = Some (Pconstructors non_consts);
                 location = Ooh_or_heap };
      null = _ } ->
    Variant { consts; non_consts }
  | { tagged_ints = No_tagged_ints;
      blocks =
        Blocks { shape = Some (Pconstructors non_consts);
                 location = Ooh_or_heap };
      null = _ } ->
    Variant { consts = []; non_consts }
  | { tagged_ints = No_tagged_ints;
      blocks =
        Blocks
          { shape =
              Some
                ( ( Pboxedfloatval _ | Pboxedintval _ | Parrayval _
                  | Pboxedvectorval _ | Pboxedmaskval ) as shape );
            location = Ooh_or_heap };
      null = _ } ->
    Block shape
  | { tagged_ints = Any_tagged_int | Tagged_ints _;
      blocks = Blocks { shape = Some _; location = _ };
      null = _ }
  | { tagged_ints = No_tagged_ints | Tagged_ints _;
      blocks = Blocks { shape = _; location = Ooh | Heap };
      null = _ }
  | { tagged_ints = Tagged_ints _;
      blocks = Blocks { shape = None; location = _ };
      null = _ } ->
    Other

let block_location ppf (location : Scannable.Block_location.t) =
  match location with
  | Ooh -> fprintf ppf "ooh_block"
  | Heap -> fprintf ppf "heap_block"
  | Ooh_or_heap -> fprintf ppf "block"

let rec value_shape ppf shape =
  match shape with
  | Pboxedfloatval bf -> fprintf ppf "%s" (boxed_float bf)
  | Parrayval elt_kind -> fprintf ppf "%sarray" (array_kind elt_kind)
  | Pboxedintval bi -> fprintf ppf "%s" (boxed_integer bi)
  | Pboxedvectorval bv -> fprintf ppf "%s" (boxed_vector bv)
  | Pboxedmaskval -> fprintf ppf "mask"
  | Pconstructors non_consts ->
    (* The constant constructors of a variant are tagged integers, which are
       not part of the shape of its blocks. *)
    fprintf ppf "@[<hov 1>(non_consts (%a))@]"
      (Format.pp_print_list ~pp_sep:Format.pp_print_space
         (tag_and_constructor_shape value_kind))
      non_consts

(* The syntax for kinds that have no shorter one: the integers and the blocks,
   separated by [|]. *)
and unabbreviated_value_kind ppf (vk : Lambda.value_kind) =
  let sep = ref "" in
  let item fmt =
    fprintf ppf "%s" !sep;
    sep := "|";
    fprintf ppf fmt
  in
  (match vk.tagged_ints with
   | No_tagged_ints -> ()
   | Any_tagged_int -> item "tagged_int"
   | Tagged_ints consts ->
     item "@[<hov 1>(consts (%a))@]"
       (Format.pp_print_list ~pp_sep:Format.pp_print_space Format.pp_print_int)
       consts);
  match vk.blocks with
  | No_blocks -> ()
  | Blocks { location; shape = None } -> item "%a" block_location location
  | Blocks { location; shape = Some shape } ->
    item "%a:%a" block_location location value_shape shape

and value_kind ppf (vk : Lambda.value_kind) =
  match value_kind_syntax vk with
  | Class cls -> begin
    match scannable_class_name cls, vk.null with
    | Generic, false -> fprintf ppf "*"
    | Generic, true -> fprintf ppf "?"
    | Int, null ->
      fprintf ppf "@[<hov 1>value%a<@,int>@]" or_null_suffix null
    | Gcignorable, null ->
      fprintf ppf "@[<hov 1>value%a<@,gcignorable>@]" or_null_suffix null
    | Unnamed, _ ->
      fprintf ppf "@[<hov 1>value<@,%a>@]" Scannable.Class.print cls
  end
  | Block shape ->
    fprintf ppf "@[<hov 1>value%a<@,%a>@]"
      or_null_suffix vk.null
      value_shape shape
  | Variant { consts; non_consts } ->
    fprintf ppf "@[<hov 1>value%a<@,%a>@]"
      or_null_suffix vk.null
      (fun ppf () -> variant_kind value_kind ppf ~consts ~non_consts) ()
  | Other ->
    fprintf ppf "@[<hov 1>value%a<@,%a>@]"
      or_null_suffix vk.null
      unabbreviated_value_kind vk

let rec layout ppf lay_ =
  match lay_ with
  | Pvalue k -> value_kind ppf k
  | Ptop -> fprintf ppf "top"
  | Pbottom -> fprintf ppf "bottom"
  | Punboxed_float bf -> fprintf ppf "%s" (unboxed_float_layout bf)
  | Punboxed_or_untagged_integer bi ->
    fprintf ppf "%s" (unboxed_integer_layout bi)
  | Punboxed_vector bv -> fprintf ppf "%s" (unboxed_vector_layout bv)
  | Punboxed_mask -> fprintf ppf "mask"
  | Pvoid -> fprintf ppf "void"
  | Punboxed_product layouts ->
    fprintf ppf "@[<hov 1>#(%a)@]"
      (pp_print_list ~pp_sep:(fun ppf () -> fprintf ppf ",@ ") layout)
      layouts
  | Psplicevar id -> fprintf ppf "$%a" Layout_ident.print id

let layout_annotation ppf lay_ =
  match lay_ with
  | Pvalue vk -> begin
    match value_kind_syntax vk with
    | Class cls -> begin
      match scannable_class_name cls with
      | Generic -> if vk.null then fprintf ppf "?"
      | Int | Gcignorable | Unnamed -> fprintf ppf "[%a]" layout lay_
    end
    | Block _ | Variant _ | Other -> fprintf ppf "[%a]" layout lay_
  end
  | _ -> fprintf ppf "[%a]" layout lay_

let return_kind ppf (mode, kind) =
  let smode =
    match mode with
    | Not_alloc_stack -> ""
    | Maybe_alloc_stack -> "stack"
  in
  match kind with
  | Pvalue vk -> begin
    let or_null_suffix = if vk.null then " or_null" else "" in
    match value_kind_syntax vk with
    | Class cls -> begin
      match scannable_class_name cls with
      | Generic when is_not_alloc_stack mode -> ()
      | Generic -> fprintf ppf ": %s@ " smode
      | Int -> fprintf ppf ": int@ "
      | Gcignorable -> fprintf ppf ": gcignorable%s@ " or_null_suffix
      | Unnamed -> fprintf ppf ": %a@ " Scannable.Class.print cls
    end
    | Block shape ->
      fprintf ppf ": %s%a%s@ " smode value_shape shape or_null_suffix
    | Variant { consts; non_consts } ->
      fprintf ppf ": %a@ "
        (fun ppf () -> variant_kind value_kind ppf ~consts ~non_consts) ()
    | Other -> fprintf ppf ": %a%s@ " unabbreviated_value_kind vk or_null_suffix
  end
  | Punboxed_float bf -> fprintf ppf ": %s@ " (unboxed_float bf)
  | Punboxed_or_untagged_integer bi -> fprintf ppf ": %s@ " (unboxed_integer bi)
  | Punboxed_vector bv -> fprintf ppf ": %s@ " (unboxed_vector bv)
  | Punboxed_mask -> fprintf ppf ": unboxed_mask@ "
  | Punboxed_product _ -> fprintf ppf ": %a@ " layout kind
  | Ptop -> fprintf ppf ": top@ "
  | Pbottom -> fprintf ppf ": bottom@ "
  | Pvoid -> fprintf ppf ": void@ "
  | Psplicevar id -> fprintf ppf ": $%a@ " Layout_ident.print id

let locality_kind = function
  | Alloc_heap -> ""
  | Alloc_local -> "[L]"

let return_mode_kind = function
  | Not_alloc_stack -> ""
  | Maybe_alloc_stack -> "[L]"

let print_bigarray name unsafe kind ppf layout =
  fprintf ppf "Bigarray.%s[%s,%s]"
    (if unsafe then "unsafe_"^ name else name)
    (match kind with
     | Pbigarray_unknown -> "generic"
     | Pbigarray_float16 -> "float16"
     | Pbigarray_float32 -> "float32"
     | Pbigarray_float32_t -> "float32_t"
     | Pbigarray_float64 -> "float64"
     | Pbigarray_sint8 -> "sint8"
     | Pbigarray_uint8 -> "uint8"
     | Pbigarray_sint16 -> "sint16"
     | Pbigarray_uint16 -> "uint16"
     | Pbigarray_int32 -> "int32"
     | Pbigarray_int64 -> "int64"
     | Pbigarray_caml_int -> "camlint"
     | Pbigarray_native_int -> "nativeint"
     | Pbigarray_complex32 -> "complex32"
     | Pbigarray_complex64 -> "complex64")
    (match layout with
    |  Pbigarray_unknown_layout -> "unknown"
     | Pbigarray_c_layout -> "C"
     | Pbigarray_fortran_layout -> "Fortran")

let record_rep ppf (r : record_representation) = match r with
  | Record_unboxed -> fprintf ppf "unboxed"
  | Record_boxed -> fprintf ppf "boxed"
  | Record_inlined _ -> fprintf ppf "inlined"
  | Record_float -> fprintf ppf "float"
  | Record_ufloat -> fprintf ppf "ufloat"
  | Record_mixed _ -> fprintf ppf "mixed"

let rec mixed_block_element
  : 'a. (_ -> 'a -> _) -> _ -> 'a mixed_block_element -> _ =
  fun print_mode ppf elt ->
  match elt with
  | Value vk -> value_kind ppf vk
  | Float_boxed param -> fprintf ppf "float_boxed(%a)" print_mode param
  | Float64 -> fprintf ppf "float64"
  | Float32 -> fprintf ppf "float32"
  | Bits8 -> fprintf ppf "bits8"
  | Bits16 -> fprintf ppf "bits16"
  | Bits32 -> fprintf ppf "bits32"
  | Bits64 -> fprintf ppf "bits64"
  | Vec128 -> fprintf ppf "vec128"
  | Vec256 -> fprintf ppf "vec256"
  | Vec512 -> fprintf ppf "vec512"
  | Mask -> fprintf ppf "mask"
  | Word -> fprintf ppf "word"
  | Untagged_immediate -> fprintf ppf "untagged_immediate"
  | Void -> fprintf ppf "void"
  | Product shape ->
    fprintf ppf "product %a" (mixed_block_shape (fun _ _ -> ())) shape
  | Splice_variable id -> fprintf ppf "$%a" Layout_ident.print id

and mixed_block_shape
  : 'a. (_ -> 'a -> _) -> _ -> 'a mixed_block_element array -> _
  = fun print_mode ppf shape ->
  match Array.length shape with
  | 0 -> ()
  | 1 -> fprintf ppf " (%a)" (mixed_block_element print_mode) shape.(0)
  | _ -> begin
    Array.iteri (fun i elt ->
      if i = 0 then
        fprintf ppf " (%a" (mixed_block_element print_mode) elt
      else
        fprintf ppf ",%a" (mixed_block_element print_mode) elt)
      shape;
    fprintf ppf ")"
  end

let block_shape ppf shape = match shape with
  | All_value -> ()
  | Shape arr ->
      if Array.for_all ((=) (Lambda.Value Lambda.generic_value)) arr then ()
      else mixed_block_shape (fun _ () -> ()) ppf arr

let field_read_semantics ppf sem =
  match sem with
  | Reads_agree -> ()
  | Reads_vary -> fprintf ppf "_mut"

let peek_or_poke ppf (pp : peek_or_poke) =
  match pp with
  | Ppp_tagged_immediate -> fprintf ppf "tagged_immediate"
  | Ppp_untagged_immediate -> fprintf ppf "untagged_immediate"
  | Ppp_unboxed_float32 -> fprintf ppf "unboxed_float32"
  | Ppp_unboxed_float -> fprintf ppf "unboxed_float"
  | Ppp_untagged_int8 -> fprintf ppf "untagged_int8"
  | Ppp_untagged_int16 -> fprintf ppf "untagged_int16"
  | Ppp_unboxed_int32 -> fprintf ppf "unboxed_int32"
  | Ppp_unboxed_int64 -> fprintf ppf "unboxed_int64"
  | Ppp_unboxed_nativeint -> fprintf ppf "unboxed_nativeint"

let primitive ppf = function
  | Pphys_equal Eq -> pp_print_string ppf "%eq"
  | Pphys_equal Noteq -> pp_print_string ppf "%noteq"
  | Pscalar scalar ->
    pp_print_string
      ppf
      (Scalar.Operation.With_percent_prefix.to_string
         (Scalar.Operation.map scalar
            ~f:(fun (Alloc_heap | Alloc_local) -> Any_locality_mode)));
    Option.iter
      (fun mode -> pp_print_string ppf (locality_kind mode))
      (Lambda.primitive_may_allocate (Pscalar scalar))
  | Pbytes_to_string -> fprintf ppf "bytes_to_string"
  | Pbytes_of_string -> fprintf ppf "bytes_of_string"
  | Pignore -> fprintf ppf "ignore"
  | Pgetglobal (cu, staticity) ->
      let static =
        match staticity with
        | Static -> " static"
        | Dynamic -> ""
      in
      fprintf ppf "global%s %a!"
        static (Format_doc.compat Compilation_unit.print) cu
  | Pgetpredef id -> fprintf ppf "getpredef %a!" Ident.print id
  | Pmakeblock(tag, Immutable, shape, mode) ->
      fprintf ppf "make%sblock %i%a"
        (locality_mode_if_local mode) tag block_shape shape
  | Pmakeblock(tag, Immutable_unique, shape, mode) ->
      fprintf ppf "make%sblock_unique %i%a"
        (locality_mode_if_local mode) tag block_shape shape
  | Pmakeblock(tag, Mutable, shape, mode) ->
      fprintf ppf "make%smutable %i%a"
        (locality_mode_if_local mode) tag block_shape shape
  | Pmakefloatblock (Immutable, mode) ->
      fprintf ppf "make%sfloatblock Immutable"
        (locality_mode_if_local mode)
  | Pmakefloatblock (Immutable_unique, mode) ->
     fprintf ppf "make%sfloatblock Immutable_unique"
        (locality_mode_if_local mode)
  | Pmakefloatblock (Mutable, mode) ->
     fprintf ppf "make%sfloatblock Mutable"
        (locality_mode_if_local mode)
  | Pmakeufloatblock (Immutable, mode) ->
      fprintf ppf "make%sufloatblock Immutable"
        (locality_mode_if_local mode)
  | Pmakeufloatblock (Immutable_unique, mode) ->
     fprintf ppf "make%sufloatblock Immutable_unique"
        (locality_mode_if_local mode)
  | Pmakeufloatblock (Mutable, mode) ->
     fprintf ppf "make%sufloatblock Mutable"
        (locality_mode_if_local mode)
  | Pmakelazyblock Lazy_tag ->
      fprintf ppf "makelazyblock"
  | Pmakelazyblock Forward_tag ->
      fprintf ppf "makeforwardblock"
  | Pfield (n, ptr, sem) ->
      let instr =
        match ptr, sem with
        | Immediate, _ -> "field_int"
        | Gc_ignorable, _ -> "field_gcignorable"
        | Pointer, Reads_vary -> "field_mut"
        | Pointer, Reads_agree -> "field_imm"
      in
      fprintf ppf "%s %i" instr n
  | Pfield_computed sem ->
      fprintf ppf "field_computed%a" field_read_semantics sem
  | Psetfield(n, ptr, init) ->
      let instr =
        match ptr with
        | Pointer -> "ptr"
        | Gc_ignorable -> "gcignorable"
        | Immediate -> "imm"
      in
      let init =
        match init with
        | Heap_initialization -> "(heap-init)"
        | Root_initialization -> "(root-init)"
        | Assignment Modify_heap -> ""
        | Assignment Modify_maybe_stack -> "(maybe-stack)"
      in
      fprintf ppf "setfield_%s%s %i" instr init n
  | Psetfield_computed (ptr, init) ->
      let instr =
        match ptr with
        | Pointer -> "ptr"
        | Gc_ignorable -> "gcignorable"
        | Immediate -> "imm"
      in
      let init =
        match init with
        | Heap_initialization -> "(heap-init)"
        | Root_initialization -> "(root-init)"
        | Assignment Modify_heap -> ""
        | Assignment Modify_maybe_stack -> "(maybe-stack)"
      in
      fprintf ppf "setfield_%s%s_computed" instr init
  | Pfloatfield (n, sem, mode) ->
      fprintf ppf "floatfield%a%s %i"
        field_read_semantics sem (locality_mode_if_local mode) n
  | Pufloatfield (n, sem) ->
      fprintf ppf "ufloatfield%a %i"
        field_read_semantics sem n
  | Pmixedfield (n, shape, sem) ->
      fprintf ppf "mixedfield%a %a %a"
        field_read_semantics sem
        (pp_print_list ~pp_sep:(fun ppf () -> fprintf ppf ",") pp_print_int) n
        (mixed_block_shape
          (fun ppf mode -> fprintf ppf "%s" (locality_mode_if_local mode)))
        shape
  | Psetfloatfield (n, init) ->
      let init =
        match init with
        | Heap_initialization -> "(heap-init)"
        | Root_initialization -> "(root-init)"
        | Assignment Modify_heap -> ""
        | Assignment Modify_maybe_stack -> "(maybe-stack)"
      in
      fprintf ppf "setfloatfield%s %i" init n
  | Psetufloatfield (n, init) ->
      let init =
        match init with
        | Heap_initialization -> "(heap-init)"
        | Root_initialization -> "(root-init)"
        | Assignment Modify_heap -> ""
        | Assignment Modify_maybe_stack -> "(maybe-stack)"
      in
      fprintf ppf "setufloatfield%s %i" init n
  | Psetmixedfield (n, shape, init) ->
      let init =
        match init with
        | Heap_initialization -> "(heap-init)"
        | Root_initialization -> "(root-init)"
        | Assignment Modify_heap -> ""
        | Assignment Modify_maybe_stack -> "(maybe-stack)"
      in
      fprintf ppf "setmixedfield%s %a %a"
        init
        (pp_print_list ~pp_sep:(fun ppf () -> fprintf ppf ",") pp_print_int) n
        (mixed_block_shape (fun _ _ -> ())) shape
  | Pduprecord (rep, size) -> fprintf ppf "duprecord %a %i" record_rep rep size
  | Pwith_stack -> fprintf ppf "with_stack"
  | Pwith_stack_preemptible -> fprintf ppf "with_stack_preemptible"
  | Pperform -> fprintf ppf "perform"
  | Pcontinue -> fprintf ppf "continue"
  | Pdiscontinue -> fprintf ppf "discontinue"
  | Pdiscontinue_with_backtrace -> fprintf ppf "discontinue_with_backtrace"
  | Preperform -> fprintf ppf "reperform"
  | Pmake_unboxed_product layouts ->
      fprintf ppf "make_unboxed_product #(%a)"
        (pp_print_list ~pp_sep:(fun ppf () -> fprintf ppf ", ") layout)
        layouts
  | Punboxed_product_field (n, layouts) ->
      fprintf ppf "unboxed_product_field %d #(%a)" n
        (pp_print_list ~pp_sep:(fun ppf () -> fprintf ppf ", ") layout)
        layouts
  | Parray_element_size_in_bytes ak ->
      fprintf ppf "array_element_size_in_bytes (%s)" (array_kind ak)
  | Pmake_idx_field pos ->
      fprintf ppf "idx_field %d" pos
  | Pmake_idx_mixed_field (shape, pos, path) ->
      fprintf ppf "idx_mixed_field %a %a %a"
        (mixed_block_shape (fun _ _ -> ())) shape
        pp_print_int pos
        (pp_print_list ~pp_sep:(fun ppf () -> fprintf ppf ",") pp_print_int)
          path
  | Pmake_idx_array (ak, ik, mbe, path) ->
      fprintf ppf "idx_array %s %a %a %a"
        (array_kind ak) array_index_kind ik
        (mixed_block_element (fun _ppf () -> ())) mbe
        (pp_print_list ~pp_sep:(fun ppf () -> fprintf ppf ",") pp_print_int)
          path
  | Pidx_deepen (mbe, path) ->
      fprintf ppf "idx_deepen %a %a"
        (mixed_block_element (fun _ppf () -> ())) mbe
        (pp_print_list ~pp_sep:(fun ppf () -> fprintf ppf ",") pp_print_int)
          path
  | Pccall p -> fprintf ppf "%s" p.prim_name
  | Praise k -> fprintf ppf "%s" (Lambda.raise_kind k)
  | Psequand -> fprintf ppf "&&"
  | Psequor -> fprintf ppf "||"
  | Pnot -> fprintf ppf "not"
  | Poffsetref n -> fprintf ppf "+:=%i"n
  | Pstringlength -> fprintf ppf "string.length"
  | Pstringrefu -> fprintf ppf "string.unsafe_get"
  | Pstringrefs -> fprintf ppf "string.get"
  | Pbyteslength -> fprintf ppf "bytes.length"
  | Pbytesrefu -> fprintf ppf "bytes.unsafe_get"
  | Pbytessetu -> fprintf ppf "bytes.unsafe_set"
  | Pbytesrefs -> fprintf ppf "bytes.get"
  | Pbytessets -> fprintf ppf "bytes.set"

  | Parraylength k -> fprintf ppf "array.length[%s]" (array_kind k)
  | Pmakearray (k, Mutable, mode) ->
     fprintf ppf "make%sarray[%s]" (locality_mode_if_local mode) (array_kind k)
  | Pmakearray (k, Immutable, mode) ->
     fprintf ppf "make%sarray_imm[%s]" (locality_mode_if_local mode)
       (array_kind k)
  | Pmakearray (k, Immutable_unique, mode) ->
      fprintf ppf "make%sarray_unique[%s]" (locality_mode_if_local mode)
        (array_kind k)
  | Pmakearray_dynamic (k, mode, has_init) ->
      fprintf ppf "make%sarray_any[%s]%s" (locality_mode_if_local mode)
        (array_kind k)
        (match has_init with
         | With_initializer -> ""
         | Uninitialized -> "[uninit]")
  | Pduparray (k, Mutable) -> fprintf ppf "duparray[%s]" (array_kind k)
  | Pduparray (k, Immutable) -> fprintf ppf "duparray_imm[%s]" (array_kind k)
  | Pduparray (k, Immutable_unique) ->
      fprintf ppf "duparray_unique[%s]" (array_kind k)
  | Parrayblit { src_mutability; dst_array_set_kind } ->
      fprintf ppf "arrayblit[%s -> %a]"
        (array_mut src_mutability)
        array_set_kind dst_array_set_kind
  | Parrayrefu (rk, idx, mut) -> fprintf ppf "%s.unsafe_get[%a indexed by %a]"
                                 (array_mut mut)
                                 array_ref_kind rk
                                 array_index_kind idx
  | Parraysetu (sk, idx) -> fprintf ppf "array.unsafe_set[%a indexed by %a]"
                              array_set_kind sk
                              array_index_kind idx
  | Parrayrefs (rk, idx, mut) -> fprintf ppf "%s.get[%a indexed by %a]"
                                 (array_mut mut)
                                 array_ref_kind rk
                                 array_index_kind idx
  | Parraysets (sk, idx) -> fprintf ppf "array.set[%a indexed by %a]"
                              array_set_kind sk
                              array_index_kind idx
  | Pctconst c ->
     let const_name = match c with
       | Big_endian -> "big_endian"
       | Word_size -> "word_size"
       | Int_size -> "int_size"
       | Max_wosize -> "max_wosize"
       | Ostype_unix -> "ostype_unix"
       | Ostype_win32 -> "ostype_win32"
       | Ostype_cygwin -> "ostype_cygwin"
       | Backend_type -> "backend_type"
       | Standard_library_default -> "standard_library_default"
       | Arch_amd64 -> "arch_amd64"
       | Arch_arm64 -> "arch_arm64" in
     fprintf ppf "sys.constant_%s" const_name
  | Pisint { variant_only } ->
      fprintf ppf (if variant_only then "isint" else "obj_is_int")
  | Pisnull -> fprintf ppf "isnull"
  | Pisout -> fprintf ppf "isout"
  | Pbigarrayref(unsafe, _n, kind, layout) ->
      print_bigarray "get" unsafe kind ppf layout
  | Pbigarrayset(unsafe, _n, kind, layout) ->
      print_bigarray "set" unsafe kind ppf layout
  | Pbigarraydim(n) -> fprintf ppf "Bigarray.dim_%i" n
  | Pstring_load_i8 {unsafe; index_kind} ->
     fprintf ppf "string.%sgeti8[indexed by %a]"
       (if unsafe then "unsafe_" else "")
       array_index_kind index_kind
  | Pstring_load_i16 {unsafe; index_kind} ->
     fprintf ppf "string.%sgeti16[indexed by %a]"
       (if unsafe then "unsafe_" else "")
       array_index_kind index_kind
  | Pstring_load_16 {unsafe; index_kind} ->
     fprintf ppf "string.%sget16[indexed by %a]"
       (if unsafe then "unsafe_" else "")
       array_index_kind index_kind
  | Pstring_load_32 {unsafe; index_kind; mode; boxed} ->
     fprintf ppf "string.%sget32%s%s[indexed by %a]"
       (if unsafe then "unsafe_" else "") (if boxed then "" else "#")
       (locality_kind mode) array_index_kind index_kind
  | Pstring_load_f32{unsafe; index_kind; mode; boxed} ->
     fprintf ppf "string.%sgetf32%s%s[indexed by %a]"
       (if unsafe then "unsafe_" else "") (if boxed then "" else "#")
       (locality_kind mode) array_index_kind index_kind
  | Pstring_load_64{unsafe; index_kind; mode; boxed} ->
     fprintf ppf "string.%sget64%s%s[indexed by %a]"
       (if unsafe then "unsafe_" else "") (if boxed then "" else "#")
       (locality_kind mode) array_index_kind index_kind
  | Pstring_load_vec {size; unsafe; index_kind; mode; boxed} ->
     fprintf ppf "string.%sunaligned_get%s%s%s[indexed by %a]"
       (if unsafe then "unsafe_" else "") (vector_width size)
       (if boxed then "" else "#")
       (locality_kind mode) array_index_kind index_kind
  | Pstring_load_mask {unsafe; index_kind; mode; boxed} ->
     fprintf ppf "string.%sgetmask%s%s[indexed by %a]"
       (if unsafe then "unsafe_" else "") (if boxed then "" else "#")
       (locality_kind mode) array_index_kind index_kind
  | Pbytes_load_i8 {unsafe; index_kind} ->
     fprintf ppf "bytes.%sgeti8[indexed by %a]"
       (if unsafe then "unsafe_" else "")
       array_index_kind index_kind
  | Pbytes_load_i16 {unsafe; index_kind} ->
     fprintf ppf "bytes.%sgeti16[indexed by %a]"
       (if unsafe then "unsafe_" else "")
       array_index_kind index_kind
  | Pbytes_load_16 {unsafe; index_kind} ->
     fprintf ppf "bytes.%sget16[indexed by %a]"
       (if unsafe then "unsafe_" else "")
       array_index_kind index_kind
  | Pbytes_load_32 {unsafe; index_kind; mode; boxed} ->
     fprintf ppf "bytes.%sget32%s%s[indexed by %a]"
       (if unsafe then "unsafe_" else "") (if boxed then "" else "#")
       (locality_kind mode) array_index_kind index_kind
  | Pbytes_load_f32{unsafe; index_kind; mode; boxed} ->
     fprintf ppf "bytes.%sgetf32%s%s[indexed by %a]"
       (if unsafe then "unsafe_" else "") (if boxed then "" else "#")
       (locality_kind mode) array_index_kind index_kind
  | Pbytes_load_64{unsafe; index_kind; mode; boxed} ->
     fprintf ppf "bytes.%sget64%s%s[indexed by %a]"
       (if unsafe then "unsafe_" else "") (if boxed then "" else "#")
       (locality_kind mode) array_index_kind index_kind
  | Pbytes_load_vec {size; unsafe; index_kind; mode; boxed} ->
     fprintf ppf "bytes.%sunaligned_get%s%s%s[indexed by %a]"
       (if unsafe then "unsafe_" else "") (vector_width size)
       (if boxed then "" else "#")
       (locality_kind mode) array_index_kind index_kind
  | Pbytes_load_mask {unsafe; index_kind; mode; boxed} ->
     fprintf ppf "bytes.%sgetmask%s%s[indexed by %a]"
       (if unsafe then "unsafe_" else "") (if boxed then "" else "#")
       (locality_kind mode) array_index_kind index_kind
  | Pbytes_set_8 {unsafe; index_kind} ->
     fprintf ppf "bytes.%sset8[indexed by %a]"
       (if unsafe then "unsafe_" else "")
       array_index_kind index_kind
  | Pbytes_set_16 {unsafe; index_kind} ->
     fprintf ppf "bytes.%sset16[indexed by %a]"
       (if unsafe then "unsafe_" else "")
       array_index_kind index_kind
  | Pbytes_set_32 {unsafe; index_kind; boxed} ->
     fprintf ppf "bytes.%sset32%s[indexed by %a]"
       (if unsafe then "unsafe_" else "") (if boxed then "" else "#")
       array_index_kind index_kind
  | Pbytes_set_f32{unsafe; index_kind; boxed} ->
     fprintf ppf "bytes.%ssetf32%s[indexed by %a]"
       (if unsafe then "unsafe_" else "") (if boxed then "" else "#")
       array_index_kind index_kind
  | Pbytes_set_64{unsafe; index_kind; boxed} ->
     fprintf ppf "bytes.%sset64%s[indexed by %a]"
       (if unsafe then "unsafe_" else "") (if boxed then "" else "#")
       array_index_kind index_kind
  | Pbytes_set_vec { size; unsafe; boxed; index_kind } ->
     fprintf ppf "bytes.%sunaligned_set%s%s[indexed by %a]"
       (if unsafe then "unsafe_" else "") (vector_width size)
       (if boxed then "" else "#") array_index_kind index_kind
  | Pbytes_set_mask {unsafe; index_kind; boxed} ->
     fprintf ppf "bytes.%ssetmask%s[indexed by %a]"
       (if unsafe then "unsafe_" else "") (if boxed then "" else "#")
       array_index_kind index_kind
  | Pbigstring_load_i8 { unsafe; index_kind } ->
     fprintf ppf "bigarray.array1.%sgeti8[indexed by %a]"
       (if unsafe then "unsafe_" else "") array_index_kind index_kind
  | Pbigstring_load_i16 { unsafe; index_kind } ->
     fprintf ppf "bigarray.array1.%sgeti16[indexed by %a]"
       (if unsafe then "unsafe_" else "") array_index_kind index_kind
  | Pbigstring_load_16 { unsafe; index_kind } ->
     fprintf ppf "bigarray.array1.%sget16[indexed by %a]"
       (if unsafe then "unsafe_" else "") array_index_kind index_kind
  | Pbigstring_load_32 { unsafe; mode; boxed; index_kind } ->
     fprintf ppf "bigarray.array1.%sget32%s%s[indexed by %a]"
       (if unsafe then "unsafe_" else "") (if boxed then "" else "#")
       (locality_kind mode) array_index_kind index_kind
  | Pbigstring_load_f32 { unsafe; mode; boxed; index_kind } ->
     fprintf ppf "bigarray.array1.%sgetf32%s%s[indexed by %a]"
       (if unsafe then "unsafe_" else "") (if boxed then "" else "#")
       (locality_kind mode) array_index_kind index_kind
  | Pbigstring_load_64 { unsafe; mode; boxed; index_kind } ->
     fprintf ppf "bigarray.array1.%sget64%s%s[indexed by %a]"
       (if unsafe then "unsafe_" else "") (if boxed then "" else "#")
       (locality_kind mode) array_index_kind index_kind
  | Pbigstring_load_vec { size; checks; aligned; mode; boxed; index_kind } ->
     fprintf ppf "bigarray.array1.%s%sget%s%s%s[indexed by %a]"
       (if Option.is_none checks then "unsafe_" else "")
       (if aligned then "aligned_" else "unaligned_")
       (vector_width size)
       (if boxed then "" else "#") (locality_kind mode)
       array_index_kind index_kind
  | Pbigstring_load_mask { unsafe; mode; boxed; index_kind } ->
     fprintf ppf "bigarray.array1.%sgetmask%s%s[indexed by %a]"
       (if unsafe then "unsafe_" else "") (if boxed then "" else "#")
       (locality_kind mode) array_index_kind index_kind
  | Pbigstring_set_8 { unsafe; index_kind } ->
     fprintf ppf "bigarray.array1.%sset8[indexed by %a]"
       (if unsafe then "unsafe_" else "") array_index_kind index_kind
  | Pbigstring_set_16 { unsafe; index_kind } ->
     fprintf ppf "bigarray.array1.%sset16[indexed by %a]"
       (if unsafe then "unsafe_" else "") array_index_kind index_kind
  | Pbigstring_set_32 { unsafe; boxed; index_kind } ->
     fprintf ppf "bigarray.array1.%sset32%s[indexed by %a]"
       (if unsafe then "unsafe_" else "") (if boxed then "" else "#")
       array_index_kind index_kind
  | Pbigstring_set_f32 { unsafe; boxed; index_kind } ->
     fprintf ppf "bigarray.array1.%ssetf32%s[indexed by %a]"
       (if unsafe then "unsafe_" else "") (if boxed then "" else "#")
       array_index_kind index_kind
  | Pbigstring_set_64 { unsafe; boxed; index_kind } ->
     fprintf ppf "bigarray.array1.%sset64%s[indexed by %a]"
       (if unsafe then "unsafe_" else "") (if boxed then "" else "#")
       array_index_kind index_kind
  | Pbigstring_set_vec { size; checks; aligned; boxed; index_kind } ->
     fprintf ppf "bigarray.array1.%s%sset%s%s[indexed by %a]"
       (if Option.is_none checks then "unsafe_" else "")
       (if aligned then "aligned_" else "unaligned_")
       (vector_width size)
       (if boxed then "" else "#") array_index_kind index_kind
  | Pbigstring_set_mask { unsafe; boxed; index_kind } ->
     fprintf ppf "bigarray.array1.%ssetmask%s[indexed by %a]"
       (if unsafe then "unsafe_" else "") (if boxed then "" else "#")
       array_index_kind index_kind
  | Pfloatarray_load_vec {size; unsafe; mode; boxed} ->
     fprintf ppf "floatarray.%sget%s%s%s"
       (if unsafe then "unsafe_" else "") (vector_width size)
       (if boxed then "" else "#") (locality_kind mode)
  | Pint_array_load_vec {size; unsafe; mode; boxed} ->
     fprintf ppf "int_array.%sget%s%s%s"
      (if unsafe then "unsafe_" else "") (vector_width size)
      (if boxed then "" else "#") (locality_kind mode)
  | Punboxed_float_array_load_vec {size; unsafe; mode; boxed} ->
     fprintf ppf "unboxed_float_array.%sget%s%s%s"
      (if unsafe then "unsafe_" else "") (vector_width size)
      (if boxed then "" else "#") (locality_kind mode)
  | Punboxed_float32_array_load_vec {size; unsafe; mode; boxed} ->
     fprintf ppf "unboxed_float32_array.%sget%s%s%s"
      (if unsafe then "unsafe_" else "") (vector_width size)
      (if boxed then "" else "#") (locality_kind mode)
  | Puntagged_int8_array_load_vec {size; unsafe; mode; boxed} ->
     fprintf ppf "untagged_int8_array.%sget%s%s%s"
      (if unsafe then "unsafe_" else "") (vector_width size)
      (if boxed then "" else "#") (locality_kind mode)
  | Puntagged_int16_array_load_vec {size; unsafe; mode; boxed} ->
     fprintf ppf "untagged_int16_array.%sget%s%s%s"
      (if unsafe then "unsafe_" else "") (vector_width size)
      (if boxed then "" else "#") (locality_kind mode)
  | Punboxed_int32_array_load_vec {size; unsafe; mode; boxed} ->
     fprintf ppf "unboxed_int32_array.%sget%s%s%s"
      (if unsafe then "unsafe_" else "") (vector_width size)
      (if boxed then "" else "#") (locality_kind mode)
  | Punboxed_int64_array_load_vec {size; unsafe; mode; boxed} ->
     fprintf ppf "unboxed_int64_array.%sget%s%s%s"
      (if unsafe then "unsafe_" else "") (vector_width size)
      (if boxed then "" else "#") (locality_kind mode)
  | Punboxed_nativeint_array_load_vec {size; unsafe; mode; boxed} ->
     fprintf ppf "unboxed_nativeint_array.%sget%s%s%s"
      (if unsafe then "unsafe_" else "") (vector_width size)
      (if boxed then "" else "#") (locality_kind mode)
  | Pfloatarray_set_vec {size; unsafe; boxed} ->
     fprintf ppf "floatarray.%sset%s%s"
      (if unsafe then "unsafe_" else "") (vector_width size)
      (if boxed then "" else "#")
  | Pint_array_set_vec {size; unsafe; boxed} ->
     fprintf ppf "int_array.%sset%s%s"
      (if unsafe then "unsafe_" else "") (vector_width size)
      (if boxed then "" else "#")
  | Punboxed_float_array_set_vec {size; unsafe; boxed} ->
     fprintf ppf "unboxed_float_array.%sset%s%s"
      (if unsafe then "unsafe_" else "") (vector_width size)
      (if boxed then "" else "#")
  | Punboxed_float32_array_set_vec {size; unsafe; boxed} ->
     fprintf ppf "unboxed_float32_array.%sset%s%s"
      (if unsafe then "unsafe_" else "") (vector_width size)
      (if boxed then "" else "#")
  | Puntagged_int8_array_set_vec {size; unsafe; boxed} ->
     fprintf ppf "untagged_int8_array.%sset%s%s"
      (if unsafe then "unsafe_" else "") (vector_width size)
      (if boxed then "" else "#")
  | Puntagged_int16_array_set_vec {size; unsafe; boxed} ->
     fprintf ppf "untagged_int16_array.%sset%s%s"
      (if unsafe then "unsafe_" else "") (vector_width size)
      (if boxed then "" else "#")
  | Punboxed_int32_array_set_vec {size; unsafe; boxed} ->
     fprintf ppf "unboxed_int32_array.%sset%s%s"
      (if unsafe then "unsafe_" else "") (vector_width size)
      (if boxed then "" else "#")
  | Punboxed_int64_array_set_vec {size; unsafe; boxed} ->
     fprintf ppf "unboxed_int64_array.%sset%s%s"
      (if unsafe then "unsafe_" else "") (vector_width size)
      (if boxed then "" else "#")
  | Punboxed_nativeint_array_set_vec {size; unsafe; boxed} ->
     fprintf ppf "unboxed_nativeint_array.%sset%s%s"
      (if unsafe then "unsafe_" else "") (vector_width size)
      (if boxed then "" else "#")
  | Pint_as_pointer m -> fprintf ppf "int_as_pointer%s" (locality_kind m)
  | Patomic_load_field {immediate_or_pointer} ->
      (match immediate_or_pointer with
        | Immediate -> fprintf ppf "atomic_load_field_imm"
        | Gc_ignorable -> fprintf ppf "atomic_load_field_gcignorable"
        | Pointer -> fprintf ppf "atomic_load_field_ptr")
  | Patomic_load_mixed_field { index ; shape } ->
      fprintf ppf "atomic_load_mixed_field %a %a"
        pp_print_int index
        (mixed_block_shape (fun _ () -> ())) shape
  | Patomic_set_field {immediate_or_pointer; mode} ->
      (match immediate_or_pointer with
        | Immediate -> fprintf ppf "atomic_set_field_imm%s" (modify_mode mode)
        | Gc_ignorable ->
          fprintf ppf "atomic_set_field_gcignorable%s" (modify_mode mode)
        | Pointer -> fprintf ppf "atomic_set_field_ptr%s" (modify_mode mode))
  | Patomic_set_mixed_field { index ; shape ; mode } ->
      fprintf ppf "atomic_set_mixed_field%s %a %a"
        (modify_mode mode)
        pp_print_int index
        (mixed_block_shape (fun _ () -> ())) shape
  | Patomic_exchange_field {immediate_or_pointer; mode} ->
      (match immediate_or_pointer with
        | Immediate ->
          fprintf ppf "atomic_exchange_field_imm%s" (modify_mode mode)
        | Gc_ignorable ->
          fprintf ppf "atomic_exchange_field_gcignorable%s" (modify_mode mode)
        | Pointer ->
          fprintf ppf "atomic_exchange_field_ptr%s" (modify_mode mode))
  | Patomic_compare_exchange_field {immediate_or_pointer; mode} ->
      (match immediate_or_pointer with
        | Immediate ->
          fprintf ppf "atomic_compare_exchange_field_imm%s" (modify_mode mode)
        | Gc_ignorable ->
          fprintf ppf "atomic_compare_exchange_field_gcignorable%s"
            (modify_mode mode)
        | Pointer ->
          fprintf ppf "atomic_compare_exchange_field_ptr%s" (modify_mode mode))
  | Patomic_compare_set_field {immediate_or_pointer; mode} ->
      (match immediate_or_pointer with
        | Immediate ->
          fprintf ppf "atomic_compare_set_field_imm%s" (modify_mode mode)
        | Gc_ignorable ->
          fprintf ppf "atomic_compare_set_field_gcignorable%s"
            (modify_mode mode)
        | Pointer ->
          fprintf ppf "atomic_compare_set_field_ptr%s" (modify_mode mode))
  | Patomic_fetch_add_field -> fprintf ppf "atomic_fetch_add_field"
  | Patomic_add_field -> fprintf ppf "atomic_add_field"
  | Patomic_sub_field -> fprintf ppf "atomic_sub_field"
  | Patomic_land_field -> fprintf ppf "atomic_land_field"
  | Patomic_lor_field -> fprintf ppf "atomic_lor_field"
  | Patomic_lxor_field -> fprintf ppf "atomic_lxor_field"
  | Patomic_load_idx {layout = l} ->
      fprintf ppf "atomic_load_idx %a"
        layout l
  | Patomic_set_idx {layout = l; mode} ->
      fprintf ppf "atomic_set_idx%s %a"
        (modify_mode mode)
        layout l
  | Patomic_exchange_idx {layout = l; mode} ->
      fprintf ppf "atomic_exchange_idx%s %a"
        (modify_mode mode)
        layout l
  | Patomic_compare_exchange_idx {layout = l; mode} ->
      fprintf ppf "atomic_compare_exchange_idx%s %a"
        (modify_mode mode)
        layout l
  | Patomic_compare_set_idx {layout = l; mode} ->
      fprintf ppf "atomic_compare_set_idx%s %a"
        (modify_mode mode)
        layout l
  | Patomic_fetch_add_idx -> fprintf ppf "atomic_fetch_add_idx"
  | Patomic_add_idx -> fprintf ppf "atomic_add_idx"
  | Patomic_sub_idx -> fprintf ppf "atomic_sub_idx"
  | Patomic_land_idx -> fprintf ppf "atomic_land_idx"
  | Patomic_lor_idx -> fprintf ppf "atomic_lor_idx"
  | Patomic_lxor_idx -> fprintf ppf "atomic_lxor_idx"
  | Popaque _ -> fprintf ppf "opaque"
  | Pdls_get -> fprintf ppf "dls_get"
  | Ppoll -> fprintf ppf "poll"
  | Ptls_get -> fprintf ppf "tls_get"
  | Pdomain_index -> fprintf ppf "domain_index"
  | Pthread_self_id -> fprintf ppf "thread_self_id"
  | Pcpu_relax -> fprintf ppf "cpu_relax"
  | Pprobe_is_enabled {name} -> fprintf ppf "probe_is_enabled[%s]" name
  | Pobj_dup -> fprintf ppf "obj_dup"
  | Pobj_magic _ -> fprintf ppf "obj_magic"
  | Punbox_unit -> fprintf ppf "unbox_unit"
  | Punbox_vector bi -> fprintf ppf "unbox_%s" (boxed_vector bi)
  | Pbox_vector (bi, m) ->
      fprintf ppf "box_%s%s" (boxed_vector bi) (locality_kind m)
  | Punbox_mask -> fprintf ppf "unbox_mask"
  | Pbox_mask m -> fprintf ppf "box_mask%s" (locality_kind m)
  | Pjoin_vec256 -> fprintf ppf "join_vec256"
  | Psplit_vec256 -> fprintf ppf "split_vec256"
  | Parray_to_iarray -> fprintf ppf "array_to_iarray"
  | Parray_of_iarray -> fprintf ppf "array_of_iarray"
  | Pget_header m -> fprintf ppf "get_header%s" (locality_kind m)
  | Preinterpret_tagged_int63_as_unboxed_int64 ->
      fprintf ppf "reinterpret_tagged_int63_as_unboxed_int64"
  | Preinterpret_unboxed_int64_as_tagged_int63 ->
      fprintf ppf "reinterpret_unboxed_int64_as_tagged_int63"
  | Preinterpret_boxed_vector_as_tuple v ->
      fprintf ppf "reinterpret_boxed_%s_as_tuple" (boxed_vector v)
  | Preinterpret_tuple_as_boxed_vector v ->
      fprintf ppf "reinterpret_tuple_as_boxed_%s" (boxed_vector v)
  | Preinterpret_boxed_mask_as_tuple ->
      fprintf ppf "reinterpret_boxed_mask_as_tuple"
  | Preinterpret_tuple_as_boxed_mask ->
      fprintf ppf "reinterpret_tuple_as_boxed_mask"
  | Ppeek layout ->
      fprintf ppf "(peek@ %a)"
        peek_or_poke layout
  | Ppoke layout ->
      fprintf ppf "(poke@ %a)"
        peek_or_poke layout
  | Pget_idx (l, Mutable) ->
      fprintf ppf "(get_idx@ %a)"
        layout l
  | Pget_idx (l, Immutable) ->
      fprintf ppf "(get_idx_imm@ %a)"
        layout l
  | Pset_idx (l, mode) ->
      fprintf ppf "(set_idx%s@ %a)"
        (match mode with Modify_heap -> "" | Modify_maybe_stack -> "_local")
        layout l
  | Pget_ptr (l, Mutable) ->
      fprintf ppf "(get_ptr@ %a)"
        layout l
  | Pget_ptr (l, Immutable) ->
      fprintf ppf "(get_ptr_imm@ %a)"
        layout l
  | Pset_ptr (l, mode) ->
      fprintf ppf "(set_ptr%s@ %a)"
        (match mode with Modify_heap -> "" | Modify_maybe_stack -> "_local")
        layout l
  | Pget_ext_ptr (l, Mutable) ->
      fprintf ppf "(get_ext_ptr@ %a)"
        layout l
  | Pget_ext_ptr (l, Immutable) ->
      fprintf ppf "(get_ext_ptr_imm@ %a)"
        layout l
  | Pset_ext_ptr (l, mode) ->
      fprintf ppf "(set_ext_ptr%s@ %a)"
        (match mode with Modify_heap -> "" | Modify_maybe_stack -> "_local")
        layout l
  | Pbox (l, mode) ->
      fprintf ppf "(box%s@ %a)"
        (locality_kind mode)
        layout l
  | Punbox l ->
      fprintf ppf "(unbox@ %a)"
        layout l

let name_of_primitive = function
  | Pscalar i ->
    Scalar.Operation.map i ~f:(fun _ -> Scalar.Any_locality_mode)
    |> Scalar.Operation.to_string
  | Pphys_equal Eq -> "eq"
  | Pphys_equal Noteq -> "noteq"
  | Pbytes_of_string -> "Pbytes_of_string"
  | Pbytes_to_string -> "Pbytes_to_string"
  | Pignore -> "Pignore"
  | Pgetglobal _ -> "Pgetglobal"
  | Pgetpredef _ -> "Pgetpredef"
  | Pmakeblock _ -> "Pmakeblock"
  | Pmakefloatblock _ -> "Pmakefloatblock"
  | Pmakeufloatblock _ -> "Pmakeufloatblock"
  | Pmakelazyblock _ -> "Pmakelazyblock"
  | Pfield _ -> "Pfield"
  | Pfield_computed _ -> "Pfield_computed"
  | Psetfield _ -> "Psetfield"
  | Psetfield_computed _ -> "Psetfield_computed"
  | Pfloatfield _ -> "Pfloatfield"
  | Psetfloatfield _ -> "Psetfloatfield"
  | Pufloatfield _ -> "Pufloatfield"
  | Psetufloatfield _ -> "Psetufloatfield"
  | Pmixedfield _ -> "Pmixedfield"
  | Psetmixedfield _ -> "Psetmixedfield"
  | Pduprecord _ -> "Pduprecord"
  | Pmake_unboxed_product _ -> "Pmake_unboxed_product"
  | Punboxed_product_field _ -> "Punboxed_product_field"
  | Pmake_idx_field _ -> "Pmake_idx_field"
  | Pmake_idx_mixed_field _ -> "Pmake_idx_mixed_field"
  | Pmake_idx_array _ -> "Pmake_idx_array"
  | Pidx_deepen _ -> "Pidx_deepen"
  | Parray_element_size_in_bytes _ -> "Parray_element_size_in_bytes"
  | Pccall _ -> "Pccall"
  | Praise _ -> "Praise"
  | Psequand -> "Psequand"
  | Psequor -> "Psequor"
  | Pnot -> "Pnot"
  | Poffsetref _ -> "Poffsetref"
  | Pstringlength -> "Pstringlength"
  | Pstringrefu -> "Pstringrefu"
  | Pstringrefs -> "Pstringrefs"
  | Pbyteslength -> "Pbyteslength"
  | Pbytesrefu -> "Pbytesrefu"
  | Pbytessetu -> "Pbytessetu"
  | Pbytesrefs -> "Pbytesrefs"
  | Pbytessets -> "Pbytessets"
  | Parraylength _ -> "Parraylength"
  | Pmakearray _ -> "Pmakearray"
  | Pmakearray_dynamic _ -> "Pmakearray_dynamic"
  | Pduparray _ -> "Pduparray"
  | Parrayblit _ -> "Parrayblit"
  | Parrayrefu _ -> "Parrayrefu"
  | Parraysetu _ -> "Parraysetu"
  | Parrayrefs _ -> "Parrayrefs"
  | Parraysets _ -> "Parraysets"
  | Pctconst _ -> "Pctconst"
  | Pisint _ -> "Pisint"
  | Pisnull -> "Pisnull"
  | Pisout -> "Pisout"
  | Pbigarrayref _ -> "Pbigarrayref"
  | Pbigarrayset _ -> "Pbigarrayset"
  | Pbigarraydim _ -> "Pbigarraydim"
  | Pstring_load_i8 _ -> "Pstring_load_i8"
  | Pstring_load_i16 _ -> "Pstring_load_i16"
  | Pstring_load_16 _ -> "Pstring_load_16"
  | Pstring_load_32 _ -> "Pstring_load_32"
  | Pstring_load_f32 _ -> "Pstring_load_f32"
  | Pstring_load_64 _ -> "Pstring_load_64"
  | Pstring_load_vec _ -> "Pstring_load_vec"
  | Pstring_load_mask _ -> "Pstring_load_mask"
  | Pbytes_load_i8 _ -> "Pbytes_load_i8"
  | Pbytes_load_i16 _ -> "Pbytes_load_i16"
  | Pbytes_load_16 _ -> "Pbytes_load_16"
  | Pbytes_load_32 _ -> "Pbytes_load_32"
  | Pbytes_load_f32 _ -> "Pbytes_load_f32"
  | Pbytes_load_64 _ -> "Pbytes_load_64"
  | Pbytes_load_vec _ -> "Pbytes_load_vec"
  | Pbytes_load_mask _ -> "Pbytes_load_mask"
  | Pbytes_set_8 _ -> "Pbytes_set_8"
  | Pbytes_set_16 _ -> "Pbytes_set_16"
  | Pbytes_set_32 _ -> "Pbytes_set_32"
  | Pbytes_set_f32 _ -> "Pbytes_set_f32"
  | Pbytes_set_64 _ -> "Pbytes_set_64"
  | Pbytes_set_vec _ -> "Pbytes_set_vec"
  | Pbytes_set_mask _ -> "Pbytes_set_mask"
  | Pbigstring_load_i8 _ -> "Pbigstring_load_i8"
  | Pbigstring_load_i16 _ -> "Pbigstring_load_i16"
  | Pbigstring_load_16 _ -> "Pbigstring_load_16"
  | Pbigstring_load_32 _ -> "Pbigstring_load_32"
  | Pbigstring_load_f32 _ -> "Pbigstring_load_f32"
  | Pbigstring_load_64 _ -> "Pbigstring_load_64"
  | Pbigstring_load_vec _ -> "Pbigstring_load_vec"
  | Pbigstring_load_mask _ -> "Pbigstring_load_mask"
  | Pbigstring_set_8 _ -> "Pbigstring_set_8"
  | Pbigstring_set_16 _ -> "Pbigstring_set_16"
  | Pbigstring_set_32 _ -> "Pbigstring_set_32"
  | Pbigstring_set_f32 _ -> "Pbigstring_set_f32"
  | Pbigstring_set_64 _ -> "Pbigstring_set_64"
  | Pbigstring_set_vec _ -> "Pbigstring_set_vec"
  | Pbigstring_set_mask _ -> "Pbigstring_set_mask"
  | Pfloatarray_load_vec _ -> "Pfloatarray_load_vec"
  | Pint_array_load_vec _ -> "Pint_array_load_vec"
  | Punboxed_float_array_load_vec _ -> "Punboxed_float_array_load_vec"
  | Punboxed_float32_array_load_vec _ -> "Punboxed_float32_array_load_vec"
  | Puntagged_int8_array_load_vec _ -> "Puntagged_int8_array_load_vec"
  | Puntagged_int16_array_load_vec _ -> "Puntagged_int16_array_load_vec"
  | Punboxed_int32_array_load_vec _ -> "Punboxed_int32_array_load_vec"
  | Punboxed_int64_array_load_vec _ -> "Punboxed_int64_array_load_vec"
  | Punboxed_nativeint_array_load_vec _ -> "Punboxed_nativeint_array_load_vec"
  | Pfloatarray_set_vec _ -> "Pfloatarray_set_vec"
  | Pint_array_set_vec _ -> "Pint_array_set_vec"
  | Punboxed_float_array_set_vec _ -> "Punboxed_float_array_set_vec"
  | Punboxed_float32_array_set_vec _ -> "Punboxed_float32_array_set_vec"
  | Puntagged_int8_array_set_vec _ -> "Puntagged_int8_array_set_vec"
  | Puntagged_int16_array_set_vec _ -> "Puntagged_int16_array_set_vec"
  | Punboxed_int32_array_set_vec _ -> "Punboxed_int32_array_set_vec"
  | Punboxed_int64_array_set_vec _ -> "Punboxed_int64_array_set_vec"
  | Punboxed_nativeint_array_set_vec _ -> "Punboxed_nativeint_array_set_vec"
  | Pint_as_pointer _ -> "Pint_as_pointer"
  | Patomic_load_field {immediate_or_pointer} ->
      (match immediate_or_pointer with
        | Immediate -> "atomic_load_field_imm"
        | Gc_ignorable -> "atomic_load_field_gcignorable"
        | Pointer -> "atomic_load_field_ptr")
  | Patomic_load_mixed_field _ -> "atomic_load_mixed_field"
  | Patomic_set_field {immediate_or_pointer; _} ->
      (match immediate_or_pointer with
        | Immediate -> "atomic_set_field_imm"
        | Gc_ignorable -> "atomic_set_field_gcignorable"
        | Pointer -> "atomic_set_field_ptr")
  | Patomic_set_mixed_field _ -> "atomic_set_mixed_field"
  | Patomic_exchange_field {immediate_or_pointer; _} ->
      (match immediate_or_pointer with
        | Immediate -> "atomic_exchange_field_imm"
        | Gc_ignorable -> "atomic_exchange_field_gcignorable"
        | Pointer -> "atomic_exchange_field_ptr")
  | Patomic_compare_exchange_field {immediate_or_pointer; _} ->
      (match immediate_or_pointer with
        | Immediate -> "atomic_compare_exchange_field_imm"
        | Gc_ignorable -> "atomic_compare_exchange_field_gcignorable"
        | Pointer -> "atomic_compare_exchange_field_ptr")
  | Patomic_compare_set_field {immediate_or_pointer; _} ->
      (match immediate_or_pointer with
        | Immediate -> "atomic_compare_set_field_imm"
        | Gc_ignorable -> "atomic_compare_set_field_gcignorable"
        | Pointer -> "atomic_compare_set_field_ptr")
  | Patomic_fetch_add_field -> "Patomic_fetch_add_field"
  | Patomic_add_field -> "Patomic_add_field"
  | Patomic_sub_field -> "Patomic_sub_field"
  | Patomic_land_field -> "Patomic_land_field"
  | Patomic_lor_field -> "Patomic_lor_field"
  | Patomic_lxor_field -> "Patomic_lxor_field"
  | Patomic_load_idx _ -> "Patomic_load_idx"
  | Patomic_set_idx _ -> "Patomic_set_idx"
  | Patomic_exchange_idx _ -> "Patomic_exchange_idx"
  | Patomic_compare_exchange_idx _ -> "Patomic_compare_exchange_idx"
  | Patomic_compare_set_idx _ -> "Patomic_compare_set_idx"
  | Patomic_fetch_add_idx -> "Patomic_fetch_add_idx"
  | Patomic_add_idx -> "Patomic_add_idx"
  | Patomic_sub_idx -> "Patomic_sub_idx"
  | Patomic_land_idx -> "Patomic_land_idx"
  | Patomic_lor_idx -> "Patomic_lor_idx"
  | Patomic_lxor_idx -> "Patomic_lxor_idx"
  | Pcpu_relax -> "Pcpu_relax"
  | Popaque _ -> "Popaque"
  | Pwith_stack -> "Pwith_stack"
  | Pwith_stack_preemptible -> "Pwith_stack_preemptible"
  | Pcontinue -> "Pcontinue"
  | Pdiscontinue -> "Pdiscontinue"
  | Pdiscontinue_with_backtrace -> "Pdiscontinue_with_backtrace"
  | Pperform -> "Pperform"
  | Preperform -> "Preperform"
  | Pdls_get -> "Pdls_get"
  | Ppoll -> "Ppoll"
  | Ptls_get -> "Ptls_get"
  | Pdomain_index -> "Pdomain_index"
  | Pthread_self_id -> "Pthread_self_id"
  | Pprobe_is_enabled _ -> "Pprobe_is_enabled"
  | Pobj_dup -> "Pobj_dup"
  | Pobj_magic _ -> "Pobj_magic"
  | Punbox_unit -> "Punbox_unit"
  | Punbox_vector _ -> "Punbox_vector"
  | Pbox_vector _ -> "Pbox_vector"
  | Punbox_mask -> "Punbox_mask"
  | Pbox_mask _ -> "Pbox_mask"
  | Pjoin_vec256 -> "Pjoin_vec256"
  | Psplit_vec256 -> "Psplit_vec256"
  | Parray_of_iarray -> "Parray_of_iarray"
  | Parray_to_iarray -> "Parray_to_iarray"
  | Pget_header _ -> "Pget_header"
  | Preinterpret_tagged_int63_as_unboxed_int64 ->
      "Preinterpret_tagged_int63_as_unboxed_int64"
  | Preinterpret_unboxed_int64_as_tagged_int63 ->
      "Preinterpret_unboxed_int64_as_tagged_int63"
  | Preinterpret_boxed_vector_as_tuple _ ->
      "Preinterpret_boxed_vector_as_tuple"
  | Preinterpret_tuple_as_boxed_vector _ ->
      "Preinterpret_tuple_as_boxed_vector"
  | Preinterpret_boxed_mask_as_tuple ->
      "Preinterpret_boxed_mask_as_tuple"
  | Preinterpret_tuple_as_boxed_mask ->
      "Preinterpret_tuple_as_boxed_mask"
  | Ppeek _ -> "Ppeek"
  | Ppoke _ -> "Ppoke"
  | Pget_idx _ -> "Pget_idx"
  | Pset_idx _ -> "Pset_idx"
  | Pget_ptr _ -> "Pget_ptr"
  | Pset_ptr _ -> "Pset_ptr"
  | Pget_ext_ptr _ -> "Pget_ext_ptr"
  | Pset_ext_ptr _ -> "Pset_ext_ptr"
  | Pbox _ -> "Pbox"
  | Punbox _ -> "Punbox"

let zero_alloc_attribute ppf check =
  match check with
  | Default_zero_alloc -> ()
  | Assume {strict; never_returns_normally; loc = _} ->
    fprintf ppf "assume_zero_alloc%s%s@ "
      (if strict then "_strict" else "")
      (if never_returns_normally then "_never_returns_normally" else "")
  | Check {strict; loc = _; custom_error_msg; partial } ->
    fprintf ppf "assert_zero_alloc%s%s%s@ "
      (if strict then "_strict" else "")
      (if partial then "_partial" else "")
      (match custom_error_msg with
       | None -> ""
       | Some msg -> Printf.sprintf " customer_error_message %S" msg)

let function_attribute ppf t =
  if t.is_a_functor then
    fprintf ppf "is_a_functor@ ";
  if t.stub then
    fprintf ppf "stub@ ";
  begin match t.inline with
  | Default_inline -> ()
  | Always_inline -> fprintf ppf "always_inline@ "
  | Available_inline -> fprintf ppf "available_inline@ "
  | Never_inline -> fprintf ppf "never_inline@ "
  | Unroll i -> fprintf ppf "unroll(%i)@ " i
  end;
  begin match t.specialise with
  | Default_specialise -> ()
  | Always_specialise -> fprintf ppf "always_specialise@ "
  | Never_specialise -> fprintf ppf "never_specialise@ "
  end;
  begin match t.local with
  | Default_local -> ()
  | Always_local -> fprintf ppf "always_local@ "
  | Never_local -> fprintf ppf "never_local@ "
  end;
  zero_alloc_attribute ppf t.zero_alloc;
  if t.tmc_candidate then
    fprintf ppf "tail_mod_cons@ ";
  begin match t.loop with
  | Default_loop -> ()
  | Always_loop -> fprintf ppf "always_loop@ "
  | Never_loop -> fprintf ppf "never_loop@ "
  end;
  begin match t.poll with
  | Default_poll -> ()
  | Error_poll -> fprintf ppf "error_poll@ "
  end;
  begin match t.regalloc with
  | Default_regalloc -> ()
  | Regalloc regalloc ->
    fprintf ppf "%a@ " Clflags.Register_allocator.format regalloc
  end;
  begin match t.regalloc_param with
  | Default_regalloc_params -> ()
  | Regalloc_params params ->
      List.iter (fun param -> fprintf ppf "regalloc_param(%S)@ " param) params
  end;
  if t.cold then fprintf ppf "cold@ "

let apply_tailcall_attribute ppf = function
  | Default_tailcall -> ()
  | Tailcall_expectation true ->
    fprintf ppf " tailcall"
  | Tailcall_expectation false ->
    fprintf ppf " tailcall(false)"

let apply_inlined_attribute ppf = function
  | Default_inlined -> ()
  | Always_inlined -> fprintf ppf " always_inline"
  | Never_inlined -> fprintf ppf " never_inline"
  | Hint_inlined -> fprintf ppf " hint_inline"
  | Forward_inlined -> fprintf ppf " forward_inline"
  | Unroll i -> fprintf ppf " never_inline(%i)" i

let apply_specialised_attribute ppf = function
  | Default_specialise -> ()
  | Always_specialise -> fprintf ppf " always_specialise"
  | Never_specialise -> fprintf ppf " never_specialise"

let apply_probe ppf : probe -> unit = function
  | None -> ()
  | Some {name} -> fprintf ppf " (probe %s)" name

let apply_kind name pos mode =
  let name =
    match pos with
    | Rc_normal -> name
    | Rc_nontail -> name ^ "nontail"
    | Rc_close_at_apply -> name ^ "tail"
  in
  name ^ return_mode_kind mode

let debug_uid ppf duid =
  if !Clflags.dump_debug_uids then
    fprintf ppf "%@{%a}" Shape.Uid.print duid

let rec struct_const ppf = function
  | Const_base(Const_int n) -> fprintf ppf "%i" n
  | Const_base(Const_char c) -> fprintf ppf "%C" c
  | Const_base(Const_untagged_char c) ->
      fprintf ppf "#%C" (Char.chr (Numbers.Int8.to_int c land 0xff))
  | Const_base(Const_string (s, _, _)) -> fprintf ppf "%S" s
  | Const_immstring s -> fprintf ppf "#%S" s
  | Const_base(Const_float f) -> fprintf ppf "%s" f
  | Const_base(Const_float32 f) -> fprintf ppf "%ss" f
  | Const_base(Const_unboxed_float f) ->
      fprintf ppf "%s" (Misc.format_as_unboxed_literal f)
  | Const_base(Const_unboxed_float32 f) ->
      fprintf ppf "%ss" (Misc.format_as_unboxed_literal f)
  | Const_base(Const_int8 n) -> fprintf ppf "%is" (Numbers.Int8.to_int n)
  | Const_base(Const_int16 n) -> fprintf ppf "%iS" (Numbers.Int16.to_int n)
  | Const_base(Const_int32 n) -> fprintf ppf "%lil" n
  | Const_base(Const_int64 n) -> fprintf ppf "%LiL" n
  | Const_base(Const_nativeint n) -> fprintf ppf "%sn" (Targetint.to_string n)
  | Const_base(Const_untagged_int i) ->
      fprintf ppf "%sm" (Misc.format_as_unboxed_literal (Int.to_string i))
  | Const_base(Const_untagged_int8 i) ->
      fprintf ppf "%ss"
        (Misc.format_as_unboxed_literal (Int.to_string (Numbers.Int8.to_int i)))
  | Const_base(Const_untagged_int16 i) ->
      fprintf ppf "%sS"
        (Misc.format_as_unboxed_literal
           (Int.to_string (Numbers.Int16.to_int i)))
  | Const_base(Const_unboxed_int32 i) ->
      fprintf ppf "%sl" (Misc.format_as_unboxed_literal (Int32.to_string i))
  | Const_base(Const_unboxed_int64 i) ->
      fprintf ppf "%sL" (Misc.format_as_unboxed_literal (Int64.to_string i))
  | Const_base(Const_unboxed_nativeint i) ->
      fprintf ppf "%sn" (Misc.format_as_unboxed_literal (Targetint.to_string i))
  | Const_base(Const_untagged_uint8 i) ->
      fprintf ppf "%d"
        (Numbers.Uint8.to_int (Numbers.Uint8.of_int8_wrapping i))
  | Const_base(Const_untagged_uint16 i) ->
      fprintf ppf "%d"
        (Numbers.Uint16.to_int (Numbers.Uint16.of_int16_wrapping i))
  | Const_base(Const_unboxed_uint32 i) -> fprintf ppf "%lu" i
  | Const_base(Const_unboxed_uint64 i) -> fprintf ppf "%Lu" i
  | Const_base(Const_unboxed_unativeint i) ->
      fprintf ppf "%Lu" (Targetint.unsigned_to_int64 i)
  | Const_block(tag, []) ->
      fprintf ppf "[%i]" tag
  | Const_block(tag, hd::tl) ->
      fprintf ppf "@[<1>[%i:@ @[%a@]]@]" tag struct_consts (hd, tl)
  | Const_mixed_block(_, _, []) -> Misc.fatal_error "empty mixed block"
  | Const_mixed_block(tag, shape, hd::tl) ->
      fprintf ppf "@[<1>[%i mixed:@ (shape@ %a)@ @[%a@]]@]" tag
        (mixed_block_shape (fun _ _ -> ())) shape
        struct_consts (hd, tl)
  | Const_float_block [] ->
      fprintf ppf "[|b |]"
  | Const_float_block (f1 :: fl) ->
      let floats ppf fl =
        List.iter (fun f -> fprintf ppf "@ %s" f) fl in
      fprintf ppf "@[<1>[|b@[%s%a@]|]@]" f1 floats fl
  | Const_float_array [] ->
      fprintf ppf "[| |]"
  | Const_float_array (f1 :: fl) ->
      let floats ppf fl =
        List.iter (fun f -> fprintf ppf "@ %s" f) fl in
      fprintf ppf "@[<1>[|@[%s%a@]|]@]" f1 floats fl
  | Const_null -> fprintf ppf "<null>"

and struct_consts ppf (hd, tl) =
  let sconsts ppf scl =
    List.iter (fun sc -> fprintf ppf "@ %a" struct_const sc) scl
  in
  fprintf ppf "%a%a" struct_const hd sconsts tl

let rec lam ppf = function
  | Lvar id ->
      Ident.print ppf id
  | Lmutvar id ->
      fprintf ppf "*%a" Ident.print id
  | Lconst cst ->
      struct_const ppf cst
  | Lapply ap ->
      let lams ppf largs =
        List.iter (fun l -> fprintf ppf "@ %a" lam l) largs in
      let form =
        apply_kind "apply" ap.ap_region_close ap.ap_mode
      in
      let form =
        match ap.ap_yielding with
        | May_yield -> form ^ "[yielding]"
        | Unyielding -> form
      in
      fprintf ppf "@[<2>(%s@ %a%a%a%a%a%a)@]" form
        lam ap.ap_func lams ap.ap_args
        apply_tailcall_attribute ap.ap_tailcall
        apply_inlined_attribute ap.ap_inlined
        apply_specialised_attribute ap.ap_specialised
        apply_probe ap.ap_probe
  | Lfunction lfun ->
      lfunction ppf lfun
  | Llet _ | Lmutlet _ as expr ->
      let let_kind = begin function
        | Llet(str,_,_,_,_,_) ->
           begin match str with
             Alias -> "a" | Strict -> "" | StrictOpt -> "o"
           end
        | Lmutlet _ -> "mut"
        | _ -> assert false
        end
      in
      let rec letbody ~sp = function
        | Llet(_, k, id, duid, arg, body)
        | Lmutlet(k, id, duid, arg, body) as l ->
           if sp then fprintf ppf "@ ";
           fprintf ppf "@[<2>%a%a =%s%a@ %a@]"
             Ident.print id debug_uid duid (let_kind l) layout_annotation k lam
             arg;
           letbody ~sp:true body
        | expr -> expr in
      fprintf ppf "@[<2>(let@ @[<hv 1>(";
      let expr = letbody ~sp:false expr in
      fprintf ppf ")@]@ %a)@]" lam expr
  | Lletrec(id_arg_list, body) ->
      let bindings ppf id_arg_list =
        let spc = ref false in
        List.iter
          (fun { id; debug_uid=duid; def } ->
            if !spc then fprintf ppf "@ " else spc := true;
            fprintf ppf "@[<2>%a%a@ %a@]"
              Ident.print id
              debug_uid duid
              lfunction def)
          id_arg_list in
      fprintf ppf
        "@[<2>(letrec@ (@[<hv 1>%a@])@ %a)@]" bindings id_arg_list lam body
  | Lprim(prim, largs, _) ->
      let lams ppf largs =
        List.iter (fun l -> fprintf ppf "@ %a" lam l) largs in
      fprintf ppf "@[<2>(%a%a)@]" primitive prim lams largs
  | Lswitch(larg, sw, _loc, _kind) ->
      let switch ppf sw =
        let spc = ref false in
        List.iter
         (fun (n, l) ->
           if !spc then fprintf ppf "@ " else spc := true;
           fprintf ppf "@[<hv 1>case int %i:@ %a@]" n lam l)
         sw.sw_consts;
        List.iter
          (fun (n, l) ->
            if !spc then fprintf ppf "@ " else spc := true;
            fprintf ppf "@[<hv 1>case tag %i:@ %a@]" n lam l)
          sw.sw_blocks ;
        begin match sw.sw_failaction with
        | None  -> ()
        | Some l ->
            if !spc then fprintf ppf "@ " else spc := true;
            fprintf ppf "@[<hv 1>default:@ %a@]" lam l
        end in
      fprintf ppf
       "@[<1>(%s %a@ @[<v 0>%a@])@]"
       (match sw.sw_failaction with None -> "switch*" | _ -> "switch")
       lam larg switch sw
  | Lstringswitch(arg, cases, default, _, _kind) ->
      let switch ppf cases =
        let spc = ref false in
        List.iter
         (fun (s, l) ->
           if !spc then fprintf ppf "@ " else spc := true;
           fprintf ppf "@[<hv 1>case \"%s\":@ %a@]" (String.escaped s) lam l)
          cases;
        begin match default with
        | Some default ->
            if !spc then fprintf ppf "@ " else spc := true;
            fprintf ppf "@[<hv 1>default:@ %a@]" lam default
        | None -> ()
        end in
      fprintf ppf
       "@[<1>(stringswitch %a@ @[<v 0>%a@])@]" lam arg switch cases
  | Lstaticraise (i, ls)  ->
      let lams ppf largs =
        List.iter (fun l -> fprintf ppf "@ %a" lam l) largs in
      fprintf ppf "@[<2>(exit@ %a%a)@]" Static_label.format i lams ls;
  | Lstaticcatch(lbody, (i, vars), lhandler, r, _kind) ->
      let excl =
        match r with
        | Popped_region -> " exclave"
        | Same_region -> ""
      in
      fprintf ppf "@[<2>(catch@ %a@;<1 -1>with (%a%a)%s@ %a)@]"
        lam lbody Static_label.format i
        (fun ppf vars ->
           List.iter
             (fun (x, duid, k) ->
                fprintf ppf " %a%a%a" Ident.print x debug_uid duid
                  layout_annotation k)
             vars
        )
        vars
        excl lam lhandler
  | Ltrywith(lbody, param, duid, lhandler, _kind) ->
      fprintf ppf "@[<2>(try@ %a@;<1 -1>with %a%a@ %a)@]"
        lam lbody Ident.print param debug_uid duid lam lhandler
  | Lifthenelse(lcond, lif, lelse, _kind) ->
      fprintf ppf "@[<2>(if@ %a@ %a@ %a)@]" lam lcond lam lif lam lelse
  | Lsequence(l1, l2) ->
      fprintf ppf "@[<2>(seq@ %a@ %a)@]" lam l1 sequence l2
  | Lwhile {wh_cond; wh_body} ->
      fprintf ppf "@[<2>(while@ %a@ %a)@]"
        lam wh_cond lam wh_body
  | Lfor {for_id; for_debug_uid; for_loc = _;
          for_from; for_to; for_dir; for_body} ->
      fprintf ppf "@[<2>(for %a%a@ %a@ %s@ %a@ %a)@]"
       Ident.print for_id debug_uid for_debug_uid lam for_from
       (match for_dir with Upto -> "to" | Downto -> "downto")
       lam for_to lam for_body
  | Lassign(id, expr) ->
      fprintf ppf "@[<2>(assign@ %a@ %a)@]" Ident.print id lam expr
  | Lsend (k, met, obj, largs, pos, reg, _, _, yielding) ->
      let args ppf largs =
        List.iter (fun l -> fprintf ppf "@ %a" lam l) largs in
      let kind =
        if k = Self then "self" else if k = Cached then "cache" else "" in
      let form = apply_kind "send" pos reg in
      let marker =
        match yielding with
        | May_yield -> "[yielding]"
        | Unyielding -> ""
      in
      fprintf ppf "@[<2>(%s%s%s@ %a@ %a%a)@]" form kind marker
        lam obj lam met args largs
  | Levent(expr, ev) ->
      let kind =
       match ev.lev_kind with
       | Lev_before -> "before"
       | Lev_after _  -> "after"
       | Lev_function -> "funct-body"
       | Lev_pseudo -> "pseudo"
      in
      (* -dno-locations also hides the placement of debug events;
         this is good for the readability of the resulting output (usually
         the end-user goal when using -dno-locations), as it strongly
         reduces the nesting level of subterms. *)
      if not !Clflags.locations then lam ppf expr
      else begin match ev.lev_loc with
      | Loc_unknown ->
        fprintf ppf "@[<2>(%s <unknown location>@ %a)@]" kind lam expr
      | Loc_known {scopes; loc} ->
        fprintf ppf "@[<2>(%s %s %s(%i)%s:%i-%i@ %a)@]" kind
                (Debuginfo.Scoped_location.string_of_scopes
                   ~include_zero_alloc:true scopes)
                loc.Location.loc_start.Lexing.pos_fname
                loc.Location.loc_start.Lexing.pos_lnum
                (if loc.Location.loc_ghost then "<ghost>" else "")
                loc.Location.loc_start.Lexing.pos_cnum
                loc.Location.loc_end.Lexing.pos_cnum
                lam expr
      end
  | Lifused(id, expr) ->
      fprintf ppf "@[<2>(ifused@ %a@ %a)@]" Ident.print id lam expr
  | Lregion (expr, _) ->
      fprintf ppf "@[<2>(region@ %a)@]" lam expr
  | Lexclave expr ->
      fprintf ppf "@[<2>(exclave@ %a)@]" lam expr
  | Lkindtemplate {ktmpl_params; ktmpl_body} ->
      let pr_params ppf params =
        List.iter (fun l -> fprintf ppf "%a@ " Layout_ident.print l) params
      in
      fprintf ppf "@[<2>(ktemplate@ %a%a)@]"
        pr_params ktmpl_params
        lfunction ktmpl_body
  | Lkindinstantiate {kinst_func; kinst_args; kinst_result_layout = _;
                      kinst_mode = _; kinst_loc = _} ->
      let lams ppf largs =
        List.iter (fun l -> fprintf ppf "@ %a" layout l) largs in
      fprintf ppf "@[<2>(kinstantiate@ %a%a)@]"
        lam kinst_func lams kinst_args
  | Ltemplate {kind; params; return; body; attr; ret_mode; mode} ->
      fprintf ppf "@[<2>(template%s%a@ %a%a%a)@]"
        (locality_kind mode) (function_params kind) params
        function_attribute attr return_kind (ret_mode, return) lam body
  | Linstantiate ap ->
      let lams ppf largs =
        List.iter (fun l -> fprintf ppf "@ %a" lam l) largs in
      let form = apply_kind "instantiate" ap.ap_region_close ap.ap_mode in
      fprintf ppf "@[<2>(%s@ %a%a%a%a%a%a)@]" form
        lam ap.ap_func lams ap.ap_args
        apply_tailcall_attribute ap.ap_tailcall
        apply_inlined_attribute ap.ap_inlined
        apply_specialised_attribute ap.ap_specialised
        apply_probe ap.ap_probe

and sequence ppf = function
  | Lsequence(l1, l2) ->
      fprintf ppf "%a@ %a" sequence l1 sequence l2
  | l ->
      lam ppf l

and function_params kind ppf params =
  match kind with
  | Curried {nlocal} ->
      fprintf ppf "@ {nlocal = %d}" nlocal;
      List.iter (fun (p : Lambda.lparam) ->
          let { unbox_param } = p.attributes in
          fprintf ppf "@ %a%a%s%a%s"
            Ident.print p.name debug_uid p.debug_uid (locality_kind p.mode)
            layout_annotation p.layout
            (if unbox_param then "[@unboxable]" else "")
        ) params
  | Tupled ->
      fprintf ppf " (";
      let first = ref true in
      List.iter
        (fun (p : Lambda.lparam) ->
           let { unbox_param } = p.attributes in
           if !first then first := false else fprintf ppf ",@ ";
           Ident.print ppf p.name;
           debug_uid ppf p.debug_uid;
           Format.fprintf ppf "%s" (locality_kind p.mode);
           layout_annotation ppf p.layout;
           if unbox_param then Format.fprintf ppf "[@unboxable]"
        )
        params;
      fprintf ppf ")"

and lfunction ppf {kind; params; return; body; attr; ret_mode; mode} =
  fprintf ppf "@[<2>(function%s%a@ %a%a%a)@]"
    (locality_kind mode) (function_params kind) params
    function_attribute attr return_kind (ret_mode, return) lam body

let structured_constant = struct_const

let lambda = lam

let program ppf { code } = lambda ppf code
