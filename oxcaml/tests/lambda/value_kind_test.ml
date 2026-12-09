(* What [Lambda.value_kind] means to its users: how [-dlambda] prints a kind,
   alone and as the kind of a parameter and of a result, which Flambda 2 kind it
   converts to, when two kinds are equal, what their join is, and which layout a
   store through an index gives a value of that kind in native code. The
   expected output is in [value_kind_test.expected].

   Most kinds are built with the helpers of [Lambda] only, and so do not depend
   on how kinds are represented. The exceptions are [or_null] and the kinds that
   only the record can express, at the end of the table. *)

module K = Flambda2_kinds.Flambda_kind.With_subkind

let or_null (kind : Lambda.value_kind) : Lambda.value_kind =
  { kind with null = true }

let of_class ?(tagged_int = true) ~null ~ooh_block ~heap_block () =
  Lambda.value_kind_of_scannable_class
    (Scannable.Class.create ~may_be_tagged_int:tagged_int ~may_be_null:null
       ~may_be_ooh_block:ooh_block ~may_be_heap_block:heap_block)

let variant consts non_consts = Lambda.variant_value_kind ~consts ~non_consts

let fields kinds = Lambda.Constructor_shape_uniform kinds

let unknown_fields = Lambda.Constructor_shape_undetermined

(* Classes: nothing is known about the shape of a block. *)

let any = Lambda.generic_value

let any_non_null = of_class ~null:false ~ooh_block:true ~heap_block:true ()

let int = of_class ~null:false ~ooh_block:false ~heap_block:false ()

let int_or_null = of_class ~null:true ~ooh_block:false ~heap_block:false ()

let gc_ignorable = of_class ~null:false ~ooh_block:true ~heap_block:false ()

let gc_ignorable_or_null =
  of_class ~null:true ~ooh_block:true ~heap_block:false ()

(* A class without the tagged integers: only blocks that the GC manages. *)
let heap_block =
  of_class ~tagged_int:false ~null:false ~ooh_block:false ~heap_block:true ()

(* Blocks of a known shape. *)

let float = Lambda.block_value_kind (Pboxedfloatval Boxed_float64)

let int64 = Lambda.block_value_kind (Pboxedintval Boxed_int64)

let int_array =
  Lambda.block_value_kind (Parrayval (Pvaluearray Lambda.tagged_int_class))

(* An array whose elements are any values but null. *)
let non_null_array =
  Lambda.block_value_kind
    (Parrayval (Pvaluearray Lambda.any_non_null_value_class))

(* An array whose elements are any values. *)
let any_array =
  Lambda.block_value_kind (Parrayval (Pvaluearray Lambda.any_value_class))

let float_array = Lambda.block_value_kind (Parrayval Pfloatarray)

(* Variants. [Typeopt] lists the constructors of a variant type from the last to
   the first, so the lists of a kind are usually in descending order. *)

let bool = variant [0; 1] []

let option = variant [0] [0, fields [any]]

let pair = variant [] [0, fields [int; any]]

(* [pair] with a second field that is not null. *)
let pair_of_non_null = variant [] [0, fields [int; any_non_null]]

let triple = variant [] [0, fields [int; any; any]]

let float_pair = variant [] [Obj.double_array_tag, fields [float; float]]

let float_triple =
  variant [] [Obj.double_array_tag, fields [float; float; float]]

let floats_of_unknown_length = variant [] [Obj.double_array_tag, unknown_fields]

(* A constant constructor next to a float record. [Lambda] rules this kind out,
   and [Lambda.join_value_kind] does not build it. What the conversion to
   Flambda 2 gives for it is recorded here, not promised. *)
let constant_or_float_pair =
  variant [0] [Obj.double_array_tag, fields [float; float]]

(* [type t = A | B | C of int] *)
let a_b_c = variant [1; 0] [0, fields [int]]

let a_b_c_ascending = variant [0; 1] [0, fields [int]]

(* [type t = D of int | E of int * int] with no, one and two constant
   constructors. *)
let d_e = variant [] [1, fields [int; int]; 0, fields [int]]

let d_e_ascending = variant [] [0, fields [int]; 1, fields [int; int]]

let c_d_e = variant [0] [1, fields [int; int]; 0, fields [int]]

let b_c_d_e = variant [1; 0] [1, fields [int; int]; 0, fields [int]]

(* [type t = D' of float | E of int * int]: [d_e] with another field. *)
let d'_e = variant [] [1, fields [int; int]; 0, fields [float]]

(* One block with the tag of [E]. *)
let f = variant [] [1, fields [int]]

(* The kind without values. *)
let no_constructors = variant [] []

(* Kinds that the helpers do not build. *)

let with_blocks_at location (kind : Lambda.value_kind) : Lambda.value_kind =
  match kind.blocks with
  | No_blocks -> kind
  | Blocks { shape; location = _ } ->
    { kind with blocks = Blocks { shape; location } }

let ooh_float = with_blocks_at Ooh float

let heap_float = with_blocks_at Heap float

let int_or_float : Lambda.value_kind =
  { float with tagged_ints = Any_tagged_int }

let bool_or_block : Lambda.value_kind =
  { bool with blocks = Blocks { shape = None; location = Ooh_or_heap } }

let ooh_option = with_blocks_at Ooh option

let kinds =
  [ "any", any;
    "any_non_null", any_non_null;
    "int", int;
    "int_or_null", int_or_null;
    "gc_ignorable", gc_ignorable;
    "gc_ignorable_or_null", gc_ignorable_or_null;
    "heap_block", heap_block;
    "float", float;
    "float_or_null", or_null float;
    "int64", int64;
    "int_array", int_array;
    "non_null_array", non_null_array;
    "any_array", any_array;
    "float_array", float_array;
    "bool", bool;
    "option", option;
    "option_or_null", or_null option;
    "pair", pair;
    "pair_of_non_null", pair_of_non_null;
    "triple", triple;
    "float_pair", float_pair;
    "float_triple", float_triple;
    "floats_of_unknown_length", floats_of_unknown_length;
    "constant_or_float_pair", constant_or_float_pair;
    "a_b_c", a_b_c;
    "a_b_c_ascending", a_b_c_ascending;
    "a_b_c_or_null", or_null a_b_c;
    "d_e", d_e;
    "d_e_ascending", d_e_ascending;
    "c_d_e", c_d_e;
    "b_c_d_e", b_c_d_e;
    "d'_e", d'_e;
    "f", f;
    "no_constructors", no_constructors;
    "ooh_float", ooh_float;
    "heap_float", heap_float;
    "int_or_float", int_or_float;
    "bool_or_block", bool_or_block;
    "ooh_option", ooh_option;
    "ooh_option_or_null", or_null ooh_option ]

let pairs =
  [ (* Kinds that differ only in whether they may be null. *)
    "int", "int_or_null";
    "float", "float_or_null";
    "option", "option_or_null";
    (* Two classes. The last two pairs differ only in whether the GC manages the
       blocks, and in null. *)
    "int", "gc_ignorable";
    "int", "gc_ignorable_or_null";
    "gc_ignorable", "any_non_null";
    "gc_ignorable_or_null", "any_non_null";
    (* A class against a block of known shape. *)
    "int", "float";
    "int_or_null", "float";
    "gc_ignorable", "int_array";
    (* A class against a variant. *)
    "int", "bool";
    "int", "option";
    "any_non_null", "pair";
    (* Two blocks of different shapes. *)
    "float", "int64";
    "int_array", "float_array";
    (* Two arrays of values whose elements are of different classes. *)
    "non_null_array", "any_array";
    "int_array", "non_null_array";
    "float", "pair";
    "float_or_null", "int64";
    (* Variants with different constructors. *)
    "bool", "option";
    "bool", "pair";
    "option", "pair";
    "pair", "triple";
    (* Variants whose fields differ only in whether they may be null. *)
    "pair", "pair_of_non_null";
    (* Variants that share a tag whose blocks differ. *)
    "d_e", "d'_e";
    "d_e", "f";
    (* A float record against itself, against another float record, and against
       a variant. *)
    "float_pair", "float_pair";
    "float_pair", "float_triple";
    "float_pair", "floats_of_unknown_length";
    "float_pair", "bool";
    "float_pair", "option";
    "float_pair", "pair";
    "float_pair", "d_e";
    (* Variants whose lists of constructors are not in ascending order. *)
    "a_b_c", "a_b_c";
    "a_b_c", "a_b_c_ascending";
    "a_b_c", "a_b_c_or_null";
    "a_b_c_ascending", "a_b_c_or_null";
    "d_e", "d_e";
    "d_e", "d_e_ascending";
    "bool", "d_e";
    "a_b_c", "d_e";
    "c_d_e", "d_e";
    "c_d_e", "b_c_d_e";
    (* No constructors at all. *)
    "no_constructors", "no_constructors";
    "no_constructors", "int";
    "no_constructors", "bool";
    "no_constructors", "pair";
    "no_constructors", "option";
    "no_constructors", "a_b_c";
    "no_constructors", "float_pair";
    (* Kinds that differ only in whether the GC manages their blocks. *)
    "ooh_float", "heap_float";
    "float", "ooh_float";
    "option", "ooh_option";
    "ooh_option", "ooh_option_or_null";
    (* A class without the tagged integers, and kinds that the helpers do not
       build, against other kinds. *)
    "heap_block", "int";
    "heap_block", "heap_float";
    "int_or_float", "float";
    "int_or_float", "int";
    "bool_or_block", "bool";
    "bool_or_block", "option";
    "ooh_float", "ooh_option";
    "ooh_option", "pair" ]

(* [-dlambda] prints a constructor whose fields are not known like a constructor
   with one field of any value. So these joins, which give up the fields of a
   constructor, are also compared with the kind that they must be. *)
let joins_with_unknown_fields =
  [ "option", "pair", variant [0] [0, unknown_fields];
    "pair", "triple", variant [] [0, unknown_fields] ]

(* The kinds of the values that are stored through an index or a pointer. *)
let stored =
  [ "any";
    "any_non_null";
    "int_or_null";
    "gc_ignorable";
    "float";
    "float_or_null";
    "option_or_null";
    "int_or_float";
    "bool_or_block" ]

let to_string print x =
  let buffer = Buffer.create 100 in
  let ppf = Format.formatter_of_buffer buffer in
  Format.pp_set_margin ppf 10_000;
  print ppf x;
  Format.pp_print_flush ppf ();
  Buffer.contents buffer

let lambda_syntax = to_string Printlambda.value_kind

let layout_for_store kind externality =
  to_string Printlambda.layout
    (Lambda.layout_of_mixed_block_element_for_idx_set externality (Value kind))

(* A function with one parameter of this kind that returns it, as [-dlambda]
   prints it. *)
let lambda_function kind =
  let layout = Lambda.Pvalue kind in
  let x = Ident.create_local "x" in
  to_string Printlambda.lambda
    (Lambda.lfunction
       ~kind:(Curried { nlocal = 0 })
       ~params:
         [ { name = x;
             debug_uid = Lambda.debug_uid_none;
             layout;
             attributes = Lambda.default_param_attribute;
             mode = Lambda.alloc_heap
           } ]
       ~return:layout ~body:(Lvar x) ~attr:Lambda.default_function_attribute
       ~loc:Loc_unknown ~mode:Lambda.alloc_heap ~ret_mode:Lambda.not_alloc_stack)

(* [Misc.fatal_errorf] prints its message on [Format.err_formatter] before it
   raises. The message is the result here. *)
let flambda_kind kind =
  let message = Buffer.create 100 in
  let saved = Format.pp_get_formatter_out_functions Format.err_formatter () in
  Format.pp_set_formatter_output_functions Format.err_formatter
    (fun s pos len -> Buffer.add_substring message s pos len)
    ignore;
  Fun.protect
    ~finally:(fun () ->
      Format.pp_set_formatter_out_functions Format.err_formatter saved)
    (fun () ->
      match
        K.from_lambda_value_kind kind
          ~machine_width:Target_system.Machine_width.Sixty_four
      with
      | kind ->
        Misc.Colours.without_colours ~f:(fun () -> to_string K.print kind)
      | exception Misc.Fatal_error -> String.trim (Buffer.contents message))

let () =
  Clflags.unique_ids := false;
  (* Which externalities let the GC ignore a value depends on the target:
     [External64] does in native code on a 64-bit machine. *)
  Clflags.set_target Native;
  print_endline "Kinds";
  List.iter
    (fun (name, kind) ->
      Printf.printf "\n%s\n  -dlambda:  %s\n  function:  %s\n  Flambda 2: %s\n"
        name (lambda_syntax kind) (lambda_function kind) (flambda_kind kind))
    kinds;
  Printf.printf "\nThe kind of every class has that class: %b\n"
    (List.for_all
       (fun cls ->
         Scannable.Class.equal cls
           (Lambda.scannable_class_of_value_kind
              (Lambda.value_kind_of_scannable_class cls)))
       Scannable.Class.all);
  print_endline "\nEquality and join";
  List.iter
    (fun (name1, name2) ->
      let kind1 = List.assoc name1 kinds in
      let kind2 = List.assoc name2 kinds in
      Printf.printf "\n%s, %s\n  equal: %b\n" name1 name2
        (Lambda.equal_value_kind kind1 kind2);
      let join = lambda_syntax (Lambda.join_value_kind kind1 kind2) in
      let join_swapped = lambda_syntax (Lambda.join_value_kind kind2 kind1) in
      if String.equal join join_swapped
      then Printf.printf "  join, in either order: %s\n" join
      else
        Printf.printf "  join:          %s\n  join, swapped: %s\n" join
          join_swapped)
    pairs;
  print_endline "\nJoins that give up the fields of a constructor";
  List.iter
    (fun (name1, name2, expected) ->
      let kind1 = List.assoc name1 kinds in
      let kind2 = List.assoc name2 kinds in
      Printf.printf
        "\n%s, %s\n  the join has unknown fields, in either order: %b\n" name1
        name2
        (Lambda.equal_value_kind (Lambda.join_value_kind kind1 kind2) expected
        && Lambda.equal_value_kind (Lambda.join_value_kind kind2 kind1) expected
        ))
    joins_with_unknown_fields;
  print_endline
    "\n\
     Layout of a value stored through an index, by the externality of its type";
  List.iter
    (fun name ->
      let kind = List.assoc name kinds in
      Printf.printf
        "\n%s\n  internal:   %s\n  external64: %s\n  external:   %s\n" name
        (layout_for_store kind Internal)
        (layout_for_store kind External64)
        (layout_for_store kind External))
    stored
