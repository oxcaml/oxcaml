(* Checks which uses of the types of words [Cmm_invariants.check_machtypes]
   accepts and which it rejects. *)

open Cmm

let dbg = Debuginfo.none

let heap_block_class =
  Scannable.Class.create ~may_be_tagged_int:false ~may_be_null:false
    ~may_be_ooh_block:false ~may_be_heap_block:true

let heap_val = machtype_of_scannable_class heap_block_class

let gc_ignorable_val = machtype_of_scannable_class gc_ignorable_value_class

type var =
  { param : Backend_var.With_provenance.t * machtype;
    use : expression
  }

let var name ty =
  let var = Backend_var.create_local name in
  { param = Backend_var.With_provenance.create var, ty; use = Cvar var }

let func ~args ~returns body =
  { fun_name = global_symbol ~ty:typ_code_pointer "f";
    fun_args = List.map (fun var -> var.param) args;
    fun_body = body;
    fun_codegen_options = [];
    fun_poll = Default_poll;
    fun_dbg = dbg;
    fun_ret_type = returns
  }

let if_ cond ifso ifnot =
  Cifthenelse
    ( cond,
      dbg,
      Branch_annotations.default,
      ifso,
      dbg,
      Branch_annotations.default,
      ifnot,
      dbg )

let cast ty arg = Cop (Cword_cast ty, [arg], dbg)

let load memory_chunk addr =
  Cop
    ( Cload { memory_chunk; mutability = Mutable; is_atomic = false },
      [addr],
      dbg )

(* Passes [arg] to a handler whose parameter has type [ty]. *)
let used_at ty arg =
  let label = Lambda.next_raise_count () in
  let param = var "param" ty in
  Ccatch
    ( Normal,
      [ { label;
          params = [param.param];
          body = Cconst_int (0, dbg);
          dbg;
          is_cold = false
        } ],
      Cexit (Lbl label, [arg], []) )

let accepted = ref 0

let accept what fundecl =
  match Cmm_invariants.check_machtypes fundecl with
  | () -> incr accepted
  | exception (Cmm_invariants.Error _ as exn) ->
    Format.printf "WRONGLY REJECTED: %s@.%a@." what Location.report_exception
      exn

let reject what fundecl =
  match Cmm_invariants.check_machtypes fundecl with
  | () -> Format.printf "WRONGLY ACCEPTED: %s@." what
  | exception (Cmm_invariants.Error _ as exn) ->
    Format.printf "%s:@.%a@." what Location.report_exception exn

let cond = var "cond" typ_naked_int

let any = var "any" typ_val

let tagged = var "tagged" typ_tagged_int

let heap = var "heap" heap_val

let static = var "static" typ_static_block

let ignorable = var "ignorable" gc_ignorable_val

let data = var "data" typ_out_of_heap_data_pointer

let addr = var "addr" typ_addr

let naked = var "naked" typ_naked_int

let code = var "code" typ_code_pointer

let float = var "float" typ_float

(* Unboxed products of two words. *)
let pair = var "pair" (Array.append typ_val typ_val)

let mixed_pair = var "mixed_pair" (Array.append typ_val typ_naked_int)

(* An unboxed product of three words, the last of which is a value. *)
let vector_and_value = var "vector_and_value" (Array.append typ_vec128 typ_val)

(* Joins *)

let () =
  let join ~returns x y =
    func ~args:[cond; x; y] ~returns (if_ cond.use x.use y.use)
  in
  accept "a value joined with a value that the GC can ignore is a value"
    (join ~returns:typ_val any ignorable);
  accept "a heap value joined with a tagged integer is a value"
    (join ~returns:typ_val heap tagged);
  accept "the join of two values can be used at any class of value"
    (join ~returns:typ_tagged_int any tagged);
  accept
    "a static block joined with a pointer outside the heap is such a pointer"
    (join ~returns:typ_out_of_heap_data_pointer static data);
  accept "a heap value joined with a pointer outside the heap is an address"
    (func ~args:[cond; heap; data] ~returns:typ_naked_int
       (load Word_int (if_ cond.use heap.use data.use)));
  reject "a heap value joined with a pointer outside the heap is not a value"
    (join ~returns:typ_val heap data);
  reject "a value joined with a naked integer" (join ~returns:typ_val any naked);
  reject "a tagged integer joined with a naked integer"
    (join ~returns:typ_naked_int tagged naked);
  reject "a value joined with a code pointer" (join ~returns:typ_val any code);
  reject "a naked integer joined with a pointer outside the heap"
    (join ~returns:typ_naked_int naked data)

(* Uses at another type *)

let () =
  let use x ~at = func ~args:[x] ~returns:typ_naked_int (used_at at x.use) in
  accept "a static block used as a pointer outside the heap"
    (use static ~at:typ_out_of_heap_data_pointer);
  accept "a value that the GC can ignore used as a pointer outside the heap"
    (use ignorable ~at:typ_out_of_heap_data_pointer);
  accept "a heap value used as an address" (use heap ~at:typ_addr);
  accept "a pointer outside the heap used as an address" (use data ~at:typ_addr);
  accept "a value used as a tagged integer" (use any ~at:typ_tagged_int);
  accept "a tagged integer used as a heap value" (use tagged ~at:heap_val);
  reject "a pointer outside the heap used as a value" (use data ~at:typ_val);
  reject "a pointer outside the heap used as a static block"
    (use data ~at:typ_static_block);
  reject "an address used as a value" (use addr ~at:typ_val);
  reject "a heap value used as a pointer outside the heap"
    (use heap ~at:typ_out_of_heap_data_pointer);
  reject "an address used as a pointer outside the heap"
    (use addr ~at:typ_out_of_heap_data_pointer);
  reject "a naked integer used as a value" (use naked ~at:typ_val);
  reject "a naked integer used as a tagged integer"
    (use naked ~at:typ_tagged_int);
  reject "a tagged integer used as a naked integer"
    (use tagged ~at:typ_naked_int);
  reject "a naked integer used as an address"
    (func ~args:[naked] ~returns:typ_naked_int (load Word_int naked.use));
  reject "a code pointer used as a value" (use code ~at:typ_val)

(* Casts *)

let () =
  let cast_of x ty = func ~args:[x] ~returns:[| ty |] (cast ty x.use) in
  accept "a value cast to a naked integer" (cast_of any (Naked_int Int64));
  accept "a pointer outside the heap cast to a naked integer"
    (cast_of data (Naked_int Int64));
  accept "a code pointer cast to a naked integer"
    (cast_of code (Naked_int Int64));
  accept "a naked integer cast to a tagged integer"
    (cast_of naked (Val tagged_int_class));
  accept "a naked integer cast to a pointer outside the heap"
    (cast_of naked Out_of_heap_data_pointer);
  accept "a naked integer cast to a value that the GC can ignore"
    (cast_of naked (Val gc_ignorable_value_class));
  (* No [Cword_cast] gives a word a type that may point into the heap. *)
  reject "a naked integer cast to a value" (cast_of naked (Val any_value_class));
  reject "a naked integer cast to a heap value"
    (cast_of naked (Val heap_block_class));
  reject "a pointer outside the heap cast to a value"
    (cast_of data (Val any_value_class));
  reject "a value cast to a pointer outside the heap"
    (cast_of any Out_of_heap_data_pointer);
  reject "a naked integer cast to an address" (cast_of naked Addr);
  (* The target is checked even if the argument does not return. *)
  reject "a raise cast to a value"
    (func ~args:[any] ~returns:typ_val
       (cast (Val any_value_class)
          (Cop (Craise Lambda.Raise_notrace, [any.use], dbg))))

(* Arithmetic and comparisons *)

let () =
  let binop op ~returns x y =
    func ~args:[x; y] ~returns (Cop (op, [x.use; y.use], dbg))
  in
  accept "naked integers are added"
    (binop Caddi ~returns:typ_naked_int naked naked);
  reject "tagged integers are added without a cast"
    (binop Caddi ~returns:typ_naked_int tagged tagged);
  accept "tagged integers are added after a cast"
    (func ~args:[tagged] ~returns:typ_tagged_int
       (cast (Val tagged_int_class)
          (Cop
             ( Caddi,
               [cast (Naked_int Int64) tagged.use; Cconst_int (2, dbg)],
               dbg ))));
  accept "an offset is added to a static block"
    (binop Cadda ~returns:typ_out_of_heap_data_pointer static naked);
  reject "an offset added to a heap value is not a pointer outside the heap"
    (binop Cadda ~returns:typ_out_of_heap_data_pointer heap naked);
  accept "an offset added to a heap value is an address"
    (binop Cadda ~returns:typ_addr heap naked);
  accept "values are compared"
    (binop (Ccmpi Ceq) ~returns:typ_naked_int any tagged);
  accept "a value is compared with a tagged constant"
    (func ~args:[any] ~returns:typ_naked_int
       (Cop (Ccmpi Ceq, [any.use; Cconst_tagged_int (0, dbg)], dbg)));
  reject "a value is compared with a naked integer"
    (binop (Ccmpi Ceq) ~returns:typ_naked_int any naked);
  (* A projection has the type of the component that it projects, as its
     register does, and not the type that its layout declares. *)
  let sum_of_projection ~returns ~layout components =
    Cop
      ( Cadda,
        [ Cop (Ctuple_field (0, layout), [Ctuple components], dbg);
          Cconst_int (8, dbg) ],
        dbg )
    |> func ~args:[any; data] ~returns
  in
  accept
    "an offset is added to a pointer outside the heap that is projected from a \
     tuple with a float"
    (sum_of_projection ~returns:typ_out_of_heap_data_pointer
       ~layout:[| typ_out_of_heap_data_pointer; typ_float |]
       [data.use; Cconst_float (0., dbg)]);
  reject
    "an offset added to a value that is projected as a static block is not a \
     pointer outside the heap"
    (sum_of_projection ~returns:typ_out_of_heap_data_pointer
       ~layout:[| typ_static_block |] [any.use]);
  accept
    "an offset added to a value that is projected as a static block is an \
     address"
    (sum_of_projection ~returns:typ_addr ~layout:[| typ_static_block |] [any.use])

(* Allocations *)

let () =
  let alloc ?(mode = Alloc_mode.Heap) ?(kind = Alloc_block_kind_other) header
      fields =
    func
      ~args:[any; naked; addr; float; data; pair; mixed_pair; vector_and_value]
      ~returns:typ_val
      (Cop (Calloc (mode, kind), Cconst_natint (header, dbg) :: fields, dbg))
  in
  (* The headers of blocks of two fields. *)
  let block = Cmm_helpers.block_header 0 2 in
  let mixed_block =
    Cmm_helpers.black_mixed_block_header 0 2 ~scannable_prefix_len:1
  in
  let abstract_block = Cmm_helpers.block_header Obj.abstract_tag 2 in
  accept "values are the fields of a block" (alloc block [any.use; any.use]);
  reject "a naked integer is a field of a block that the GC scans"
    (alloc block [any.use; naked.use]);
  accept
    "a naked integer is a field after the scannable prefix of a mixed block"
    (alloc mixed_block [any.use; naked.use]);
  reject "a naked integer is a field in the scannable prefix of a mixed block"
    (alloc mixed_block [naked.use; naked.use]);
  accept "naked integers are the fields of a block that the GC does not scan"
    (alloc abstract_block [naked.use; naked.use]);
  reject "a block has fewer fields than its header says" (alloc block [any.use]);
  reject "a block has more fields than its header says"
    (alloc abstract_block [naked.use; naked.use; naked.use]);
  reject "the scannable prefix of a mixed block is longer than the block"
    (alloc
       (Cmm_helpers.black_mixed_block_header 0 1 ~scannable_prefix_len:2)
       [any.use]);
  (* The GC does not see a field that it does not scan, so such a field must not
     be a word that the GC has to update. *)
  reject "a value is a field after the scannable prefix of a mixed block"
    (alloc mixed_block [any.use; any.use]);
  accept
    "a tagged integer is a field after the scannable prefix of a mixed block"
    (alloc mixed_block [any.use; Cconst_tagged_int (0, dbg)]);
  reject "a value is a field of a block that the GC does not scan"
    (alloc abstract_block [any.use; naked.use]);
  reject "an address is a field of a block that the GC does not scan"
    (alloc abstract_block [addr.use; naked.use]);
  (* The header is checked for every kind of allocation. *)
  let boxed_float = Cmm_helpers.block_header Obj.double_tag 1 in
  accept "a float is the field of a boxed float"
    (alloc ~kind:Alloc_block_kind_float boxed_float [float.use]);
  reject "the header of a boxed float says that the GC scans its field"
    (alloc ~kind:Alloc_block_kind_float
       (Cmm_helpers.block_header 0 1)
       [float.use]);
  reject "a boxed float has more fields than its header says"
    (alloc ~kind:Alloc_block_kind_float boxed_float [float.use; float.use]);
  let boxed_int64 = Alloc_block_kind_boxed_int Boxed_int64 in
  let custom_block = Cmm_helpers.block_header Obj.custom_tag 2 in
  accept "a naked integer is the payload of a boxed integer"
    (alloc ~kind:boxed_int64 custom_block [data.use; naked.use]);
  reject "a value is the payload of a boxed integer"
    (alloc ~kind:boxed_int64 custom_block [data.use; any.use]);
  reject
    "a naked integer is a field of a closure whose header is that of a block \
     of values"
    (alloc ~kind:Alloc_block_kind_closure block [any.use; naked.use]);
  (* An argument that occupies several words initializes as many fields. *)
  accept "a pair of values is the two fields of a block"
    (alloc block [pair.use]);
  accept "a value and a naked integer are the two fields of a mixed block"
    (alloc mixed_block [mixed_pair.use]);
  reject "a pair of values is the two fields of a mixed block"
    (alloc mixed_block [pair.use]);
  reject "a value and a naked integer are the two fields of a block"
    (alloc block [mixed_pair.use]);
  (* The error names the word of the argument, not its component. *)
  reject "a value is the third word of a field that the GC does not scan"
    (alloc (Cmm_helpers.block_header Obj.abstract_tag 3) [vector_and_value.use]);
  (* Only a block with the header of a closure has fields that are not
     checked. *)
  accept "a naked integer is a field of a closure"
    (alloc ~kind:Alloc_block_kind_closure
       (Cmm_helpers.block_header Obj.closure_tag 2)
       [naked.use; any.use]);
  reject "a block has an infix header"
    (alloc ~kind:Alloc_block_kind_closure
       (Cmm_helpers.block_header Obj.infix_tag 2)
       [naked.use; any.use]);
  (* The GC does not scan the fields of a continuation as values. *)
  let continuation = Cmm_helpers.block_header Obj.cont_tag 2 in
  accept "tagged integers are the two fields of a continuation"
    (alloc continuation
       [Cconst_tagged_int (0, dbg); Cconst_tagged_int (0, dbg)]);
  reject "a value is a field of a continuation"
    (alloc continuation [Cconst_tagged_int (0, dbg); any.use]);
  reject "a closure has the header of a continuation"
    (alloc ~kind:Alloc_block_kind_closure continuation [naked.use; naked.use]);
  reject "a continuation has one field"
    (alloc (Cmm_helpers.block_header Obj.cont_tag 1) [naked.use]);
  reject "a continuation is allocated in a local region"
    (alloc ~mode:Alloc_mode.Local continuation
       [Cconst_tagged_int (0, dbg); Cconst_tagged_int (0, dbg)]);
  (* The GC reads the field of a forwarding block as a value, whatever the
     header says. A lazy block becomes a forwarding block. *)
  accept "a value is the field of a forwarding block"
    (alloc (Cmm_helpers.block_header Obj.forward_tag 1) [any.use]);
  accept "a value is the field of a lazy block"
    (alloc (Cmm_helpers.block_header Obj.lazy_tag 1) [any.use]);
  reject
    "a naked integer is the field of a forwarding block whose header says that \
     the GC does not scan it"
    (alloc
       (Cmm_helpers.black_mixed_block_header Obj.forward_tag 1
          ~scannable_prefix_len:0)
       [naked.use]);
  reject "a forwarding block has two fields"
    (alloc (Cmm_helpers.block_header Obj.forward_tag 2) [any.use; any.use]);
  reject "a lazy block has two fields"
    (alloc (Cmm_helpers.block_header Obj.lazy_tag 2) [any.use; any.use])

(* Atomic operations *)

let () =
  let atomic op size x = Cop (Catomic { op; size }, [x.use; addr.use], dbg) in
  accept "a tagged integer is exchanged with the contents of an atomic"
    (func ~args:[tagged; addr] ~returns:typ_tagged_int
       (atomic Exchange (Word_val tagged_int_class) tagged));
  accept "a naked integer is added to the contents of an atomic"
    (func ~args:[naked; addr] ~returns:typ_naked_int
       (atomic Fetch_and_add Sixtyfour naked));
  reject "a tagged integer is added to the contents of an atomic"
    (func ~args:[tagged; addr] ~returns:typ_tagged_int
       (atomic Fetch_and_add (Word_val tagged_int_class) tagged))

(* Raises *)

(* Raises [exn] with [extra_args] in the scope of an exception handler that
   takes an extra argument of type [extra_param]. *)
let raise_in_try ~extra_param ~exn extra_args =
  let handler_exn = var "handler_exn" typ_val in
  let handler_extra = var "handler_extra" extra_param in
  let handler = Lambda.next_raise_count () in
  let body = Lambda.next_raise_count () in
  Ccatch
    ( Exn_handler,
      [ { label = handler;
          params = [handler_exn.param; handler_extra.param];
          body = Cconst_int (0, dbg);
          dbg;
          is_cold = false
        } ],
      Ccatch
        ( Normal,
          [ { label = body;
              params = [];
              body = Cop (Craise Lambda.Raise_notrace, exn :: extra_args, dbg);
              dbg;
              is_cold = false
            } ],
          Cexit (Lbl body, [], [Push handler]) ) )

let () =
  let raise_in_try ~extra_param extra_args =
    let exn = var "exn" typ_val in
    func ~args:(exn :: extra_args) ~returns:typ_naked_int
      (raise_in_try ~extra_param ~exn:exn.use
         (List.map (fun arg -> arg.use) extra_args))
  in
  accept "a raise passes a naked integer to a handler that takes one"
    (raise_in_try ~extra_param:typ_naked_int [naked]);
  reject "a raise passes a value to a handler that takes a naked integer"
    (raise_in_try ~extra_param:typ_naked_int [any]);
  reject "a raise passes a naked integer to a handler that takes a value"
    (raise_in_try ~extra_param:typ_val [naked]);
  reject "a raise passes no argument to a handler that takes one"
    (raise_in_try ~extra_param:typ_naked_int []);
  reject "a raise passes two arguments to a handler that takes one"
    (raise_in_try ~extra_param:typ_naked_int [naked; any])

(* A violation in a construct with no location is reported at the location of
   the function. *)

let () =
  let fun_dbg =
    Debuginfo.from_location
      (Debuginfo.Scoped_location.of_location
         ~scopes:Debuginfo.Scoped_location.empty_scopes
         (Location.in_file "located.ml"))
  in
  reject "a value joined with a naked integer, in a function with a location"
    { (func ~args:[cond; any; naked] ~returns:typ_val
         (if_ cond.use any.use naked.use))
      with
      fun_dbg
    }

(* Integers narrower than a word *)

let () =
  let const n = Cconst_int (n, dbg) in
  let extend from arg =
    Cop (Cextend_int { from; signedness = Signed }, [arg], dbg)
  in
  let store chunk value =
    Csequence (Cop (Cstore (chunk, Assignment), [data.use; value], dbg), const 0)
  in
  let apply ~result_type callee arg =
    Cop
      ( Capply
          { result_type; region = Rc_normal; callees = None; returns = true },
        [callee; arg],
        dbg )
  in
  let extcall ty_args arg =
    Cop
      ( Cextcall
          { func = "f";
            ty = typ_naked_int;
            ty_args;
            alloc = false;
            builtin = false;
            returns = true;
            effects = Arbitrary_effects;
            coeffects = Has_coeffects
          },
        [arg],
        dbg )
  in
  let alloc kind header fields =
    Csequence
      ( Cop
          ( Calloc (Alloc_mode.Heap, kind),
            Cconst_natint (header, dbg) :: fields,
            dbg ),
        const 0 )
  in
  (* An 8-bit integer: a byte that is loaded and not extended. *)
  let int8 = load Byte_signed data.use in
  let typ_int8 = [| Naked_int (Narrow Int8) |] in
  let args = [cond; data; code; naked; any] in
  let func_int = func ~args ~returns:typ_naked_int in
  accept "a byte is loaded and extended" (func_int (extend Int8 int8));
  accept "an 8-bit integer is stored" (func_int (store Byte_signed int8));
  accept "the low 8 bits of a word are stored"
    (func_int (store Byte_signed naked.use));
  accept "the low 8 bits of a 16-bit integer are extended"
    (func_int (extend Int8 (load Sixteen_signed data.use)));
  reject "an 8-bit integer is extended from 16 bits"
    (func_int (extend Int16 int8));
  reject "an 8-bit integer is stored as a 16-bit integer"
    (func_int (store Sixteen_signed int8));
  reject "an 8-bit integer is cast to a word"
    (func_int (cast (Naked_int Int64) int8));
  reject "a word is cast to an 8-bit integer"
    (func_int (extend Int8 (cast (Naked_int (Narrow Int8)) naked.use)));
  (* An 8-bit integer can be carried to where it is extended. *)
  accept "an 8-bit integer is joined with a word, and then extended"
    (func_int (extend Int8 (if_ cond.use int8 naked.use)));
  reject "an 8-bit integer joined with a word is not a word"
    (func_int (if_ cond.use int8 naked.use));
  accept "an 8-bit integer is bound, and then extended"
    (let bound = var "bound" typ_int8 in
     func_int (Clet (fst bound.param, int8, extend Int8 bound.use)));
  accept "an 8-bit integer is passed to a handler that takes one"
    (func_int (used_at typ_int8 int8));
  accept "an 8-bit integer is raised to a handler that takes one"
    (func_int (raise_in_try ~extra_param:typ_int8 ~exn:any.use [int8]));
  let csel ty ifso ifnot = Cop (Ccsel ty, [cond.use; ifso; ifnot], dbg) in
  let opaque ty arg = Cop (Copaque ty, [arg], dbg) in
  accept "an 8-bit integer is selected, and then extended"
    (func_int (extend Int8 (csel typ_int8 int8 int8)));
  reject "an 8-bit integer is selected as a word"
    (func_int (csel typ_naked_int int8 naked.use));
  accept "an 8-bit integer is made opaque, and then extended"
    (func_int (extend Int8 (opaque typ_int8 int8)));
  reject "an 8-bit integer is made opaque as a word"
    (func_int (opaque typ_naked_int int8));
  (* It cannot cross a call. *)
  reject "a function returns an 8-bit integer"
    (func ~args ~returns:typ_int8 int8);
  reject "a function takes an 8-bit integer"
    (func ~args:(var "int8" typ_int8 :: args) ~returns:typ_naked_int (const 0));
  reject "a call returns an 8-bit integer"
    (func_int (extend Int8 (apply ~result_type:typ_int8 code.use naked.use)));
  (* Everything else reads a whole word, so the integer is first extended. *)
  let apply = apply ~result_type:typ_naked_int in
  List.iter
    (fun (what, use) ->
      reject ("an 8-bit integer is " ^ what) (func_int (use int8));
      accept
        ("an 8-bit integer is extended, and then " ^ what)
        (func_int (use (extend Int8 int8))))
    [ "the result of a function", Fun.id;
      ("an operand of an addition", fun x -> Cop (Caddi, [x; const 1], dbg));
      ("compared", fun x -> Cop (Ccmpi Ceq, [x; const 0], dbg));
      ("the condition of an if-then-else", fun x -> if_ x (const 1) (const 2));
      "the argument of a continuation", used_at typ_naked_int;
      ( "raised to a handler that takes a word",
        fun x -> raise_in_try ~extra_param:typ_naked_int ~exn:any.use [x] );
      ( "raised to a handler that is not known",
        fun x ->
          (* The handler of the raise is the one that is installed where an exit
             to [label] is. There is no such exit. *)
          let label = Lambda.next_raise_count () in
          Ccatch
            ( Normal,
              [ { label;
                  params = [];
                  body = Cop (Craise Lambda.Raise_notrace, [any.use; x], dbg);
                  dbg;
                  is_cold = false
                } ],
              const 0 ) );
      ( "the argument of a direct call",
        apply (Cconst_symbol (global_symbol ~ty:typ_code_pointer "g", dbg)) );
      "the argument of an indirect call", apply code.use;
      "stored as a word", store Word_int;
      ( "a field of a new block",
        fun x ->
          alloc Alloc_block_kind_other
            (Cmm_helpers.block_header Obj.abstract_tag 1)
            [x] );
      ( "a slot of a new closure",
        fun x ->
          alloc Alloc_block_kind_closure
            (Cmm_helpers.black_closure_header 3)
            [ code.use;
              Cconst_natint
                ( Cmm_helpers.pack_closure_info ~arity:1 ~startenv:3
                    ~is_last:true,
                  dbg );
              x ] );
      "the argument of a C function that takes an 8-bit integer", extcall [XInt8];
      "the argument of a C function that takes words", extcall [] ]

let () = Format.printf "accepted: %d@." !accepted
