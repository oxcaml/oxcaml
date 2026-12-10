(* Checks which uses of the types of words [Cmm_invariants.check_machtypes]
   accepts and which it rejects. *)

open Cmm

let dbg = Debuginfo.none

let heap_val = typ_of_scannable_class heap_block_class

let gc_ignorable_val = typ_of_scannable_class gc_ignorable_value_class

type var =
  { param : Backend_var.With_provenance.t * typ;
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

let int8 = var "int8" [| Naked_int Int8 |]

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
  reject "a pointer outside the heap cast to a value"
    (cast_of data (Val any_value_class));
  reject "a value cast to a pointer outside the heap"
    (cast_of any Out_of_heap_data_pointer);
  reject "a naked integer cast to an address" (cast_of naked Addr)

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
    (binop (Ccmpi Ceq) ~returns:typ_naked_int any naked)

(* Allocations *)

let () =
  let alloc header fields =
    func ~args:[any; naked] ~returns:typ_val
      (Cop
         ( Calloc (Alloc_mode.Heap, Alloc_block_kind_other),
           Cconst_natint (header, dbg) :: fields,
           dbg ))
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
    (alloc abstract_block [naked.use; naked.use; naked.use])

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

let () =
  (* Raises [exn] with [extra_arg] in the scope of an exception handler that
     takes an extra argument of type [extra_param]. *)
  let raise_in_try ~extra_param extra_arg =
    let exn = var "exn" typ_val in
    let handler_exn = var "handler_exn" typ_val in
    let handler_extra = var "handler_extra" extra_param in
    let handler = Lambda.next_raise_count () in
    let body = Lambda.next_raise_count () in
    func ~args:[exn; extra_arg] ~returns:typ_naked_int
      (Ccatch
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
                   body =
                     Cop
                       ( Craise Lambda.Raise_notrace,
                         [exn.use; extra_arg.use],
                         dbg );
                   dbg;
                   is_cold = false
                 } ],
               Cexit (Lbl body, [], [Push handler]) ) ))
  in
  accept "a raise passes a naked integer to a handler that takes one"
    (raise_in_try ~extra_param:typ_naked_int naked);
  reject "a raise passes a value to a handler that takes a naked integer"
    (raise_in_try ~extra_param:typ_naked_int any);
  reject "a raise passes a naked integer to a handler that takes a value"
    (raise_in_try ~extra_param:typ_val naked);
  reject "a raise passes an 8-bit integer to a handler that takes a word"
    (raise_in_try ~extra_param:typ_naked_int int8)

(* Integers narrower than a word *)

let () =
  let const n = Cconst_int (n, dbg) in
  let extend from arg =
    Cop (Cextend_int { from; signedness = Signed }, [arg], dbg)
  in
  let store chunk value =
    Csequence (Cop (Cstore (chunk, Assignment), [data.use; value], dbg), const 0)
  in
  let apply callee arg =
    Cop
      ( Capply
          { result_type = typ_naked_int;
            region = Rc_normal;
            callees = None;
            returns = true
          },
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
  let func =
    func ~args:[cond; data; code; naked; int8] ~returns:typ_naked_int
  in
  accept "a byte is loaded and extended"
    (func (extend Int8 (load Byte_signed data.use)));
  accept "an 8-bit integer is stored" (func (store Byte_signed int8.use));
  accept "the low 8 bits of a word are stored"
    (func (store Byte_signed naked.use));
  accept "the low 8 bits of a 16-bit integer are extended"
    (func (extend Int8 (load Sixteen_signed data.use)));
  accept "an 8-bit integer joined with a word is an 8-bit integer"
    (func (extend Int8 (if_ cond.use int8.use naked.use)));
  reject "an 8-bit integer is extended from 16 bits"
    (func (extend Int16 int8.use));
  reject "an 8-bit integer is stored as a 16-bit integer"
    (func (store Sixteen_signed int8.use));
  reject "an 8-bit integer is cast to a word"
    (func (cast (Naked_int Int64) int8.use));
  (* Everything else reads a whole word, so the integer is first extended. *)
  List.iter
    (fun (what, use) ->
      reject ("an 8-bit integer is " ^ what) (func (use int8.use));
      accept
        ("an 8-bit integer is extended, and then " ^ what)
        (func (use (extend Int8 int8.use))))
    [ "the result of a function", Fun.id;
      ("an operand of an addition", fun x -> Cop (Caddi, [x; const 1], dbg));
      ("compared", fun x -> Cop (Ccmpi Ceq, [x; const 0], dbg));
      ("the condition of an if-then-else", fun x -> if_ x (const 1) (const 2));
      "the argument of a continuation", used_at typ_naked_int;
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
            [code.use; const 0; x] );
      "the argument of a C function that takes an 8-bit integer", extcall [XInt8];
      "the argument of a C function that takes words", extcall [] ]

let () = Format.printf "accepted: %d@." !accepted
