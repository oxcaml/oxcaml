(* What the array kinds of [Lambda] say about the elements of an array: the
   layout of the result of a load, and which classes the value components of an
   ignorable product may have. The expected output is in
   [array_kind_test.expected]. *)

let value_class ~null ~ooh_block ~heap_block =
  Scannable.Class.create ~may_be_tagged_int:true ~may_be_null:null
    ~may_be_ooh_block:ooh_block ~may_be_heap_block:heap_block

let any = Lambda.any_value_class

let any_non_null = Lambda.any_non_null_value_class

let int = Lambda.tagged_int_class

let int_or_null = Lambda.tagged_int_or_null_class

let gc_ignorable = value_class ~null:false ~ooh_block:true ~heap_block:false

let gc_ignorable_or_null = Lambda.gc_ignorable_or_null_class

let scannable cls : Lambda.scannable_product_element_kind = Pvalue_scannable cls

let ignorable cls : Lambda.ignorable_product_element_kind =
  Pvalue_ignorable (Lambda.Gc_ignorable_class.create cls)

let loads : Lambda.array_ref_kind list =
  [ Pvaluearray_ref any;
    Pvaluearray_ref any_non_null;
    Pvaluearray_ref int;
    Pvaluearray_ref int_or_null;
    Pvaluearray_ref gc_ignorable;
    Pvaluearray_ref gc_ignorable_or_null;
    Pgenarray_ref Lambda.alloc_heap;
    Pgcscannableproductarray_ref [scannable int; scannable any_non_null];
    Pgcscannableproductarray_ref [scannable any; scannable int];
    Pgcignorableproductarray_ref [ignorable int; ignorable int_or_null];
    Pgcignorableproductarray_ref [ignorable int; ignorable gc_ignorable];
    Pgcignorableproductarray_ref
      [ignorable int; Punboxedfloat_ignorable Unboxed_float64] ]

(* [Lambda.Gc_ignorable_class.create] on the class, or the message of its fatal
   error. A fatal error prints its message on the error formatter. *)
let create_gc_ignorable_class cls =
  let buffer = Buffer.create 100 in
  let out_functions =
    Format.pp_get_formatter_out_functions Format.err_formatter ()
  in
  Format.pp_set_formatter_output_functions Format.err_formatter
    (fun s pos len -> Buffer.add_substring buffer s pos len)
    ignore;
  Fun.protect
    ~finally:(fun () ->
      Format.pp_set_formatter_out_functions Format.err_formatter out_functions)
    (fun () ->
      match Lambda.Gc_ignorable_class.create cls with
      | cls ->
        Format.asprintf "%a" Scannable.Class.print (cls :> Scannable.Class.t)
      | exception Misc.Fatal_error -> String.trim (Buffer.contents buffer))

let () =
  (* [Lambda.primitive_result_layout] is not available in bytecode. *)
  Clflags.set_target Native;
  print_endline "Layout of the result of a load, by the kind of the load";
  List.iter
    (fun kind ->
      Format.printf "@.%a@.  %a@." Printlambda.array_ref_kind kind
        Printlambda.layout
        (Lambda.primitive_result_layout
           (Parrayrefu (kind, Ptagged_int_index, Mutable))))
    loads;
  print_endline "\nGc_ignorable_class.create, by class";
  List.iter
    (fun cls ->
      Format.printf "@.%a@.  %s@." Scannable.Class.print cls
        (create_gc_ignorable_class cls))
    [any; any_non_null; int; int_or_null; gc_ignorable; gc_ignorable_or_null]
