(* Checks how [Llvmize] treats registers that hold a join of words of different
   types. LLVM relocates a [Derived_heap_pointer] register at a statepoint as if
   it were derived from a value, so a register that holds either a heap value or
   a pointer outside the heap must not be live across one. A register that holds
   either a tagged integer or a static block is a pointer that LLVM leaves
   alone. *)

open Cmm

let dbg = Debuginfo.none

type var =
  { param : Backend_var.With_provenance.t * typ;
    use : expression
  }

let var name ty =
  let var = Backend_var.create_local name in
  { param = Backend_var.With_provenance.create var, ty; use = Cvar var }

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

(* A call at which the GC can run. *)
let call =
  Cop
    ( Capply
        { result_type = typ_val;
          region = Rc_normal;
          callees = None;
          returns = true
        },
      [Cconst_symbol (global_symbol ~ty:typ_code_pointer "g", dbg)],
      dbg )

let load addr =
  Cop
    ( Cload { memory_chunk = Word_int; mutability = Mutable; is_atomic = false },
      [addr],
      dbg )

let func name ~args ~returns body =
  { fun_name = global_symbol ~ty:typ_code_pointer name;
    fun_args = List.map (fun var -> var.param) args;
    fun_body = body;
    fun_codegen_options = [];
    fun_poll = Default_poll;
    fun_dbg = dbg;
    fun_ret_type = returns
  }

module Selection = Cfg_selectgen.Make (Cfg_selection)

let select fundecl =
  Selection.emit_fundecl ~future_funcnames:Misc.Stdlib.String.Set.empty fundecl

let has_register_of_type (cfg_with_layout : Cfg_with_layout.t) (ty : Reg_type.t)
    =
  let found = ref false in
  Cfg_with_layout.iter_instructions cfg_with_layout
    ~instruction:(fun (instr : Cfg.basic Cfg.instruction) ->
      if Array.exists (fun (reg : Reg.t) -> Reg_type.equal reg.typ ty) instr.res
      then found := true)
    ~terminator:(fun _ -> ());
  !found

(* Selects instructions for [fundecl], whose join must be in a register of type
   [join], and reports whether [Llvmize] accepts them. *)
let llvmize fundecl ~(join : Reg_type.t) =
  let cfg_with_layout = select fundecl in
  if not (has_register_of_type cfg_with_layout join)
  then
    Misc.fatal_errorf "%s: no register of type %s" fundecl.fun_name.sym_name
      (Reg_type.to_string join);
  match Llvmize.cfg cfg_with_layout with
  | () -> true
  | exception Misc.Fatal_error -> false

let accept what fundecl ~join =
  if not (llvmize fundecl ~join)
  then Printf.printf "WRONGLY REJECTED: %s\n" what

let reject what fundecl ~join =
  if llvmize fundecl ~join then Printf.printf "WRONGLY ACCEPTED: %s\n" what

let cond = var "cond" typ_naked_int

let heap = var "heap" (typ_of_scannable_class heap_block_class)

let data = var "data" typ_out_of_heap_data_pointer

let tagged = var "tagged" typ_tagged_int

let static = var "static" typ_static_block

let run () =
  let bound name defining_expr body =
    let var = var name typ_void in
    Clet (fst var.param, defining_expr, body var.use)
  in
  let heap_or_data name body =
    func name ~args:[cond; heap; data] ~returns:typ_naked_int
      (bound "join" (if_ cond.use heap.use data.use) body)
  in
  let join : Reg_type.t = Derived_heap_pointer in
  accept "a heap value or a pointer outside the heap that is used before a call"
    (heap_or_data "used_before_call" (fun join ->
         bound "word" (load join) (fun word -> Csequence (call, word))))
    ~join;
  reject "a heap value or a pointer outside the heap that is live across a call"
    (heap_or_data "live_across_call" (fun join -> Csequence (call, load join)))
    ~join;
  let join : Reg_type.t = Out_of_heap_val in
  accept "a tagged integer or a static block that is live across a call"
    (func "ignorable_live_across_call" ~args:[cond; tagged; static]
       ~returns:(typ_of_scannable_class gc_ignorable_value_class)
       (bound "join" (if_ cond.use tagged.use static.use) (fun join ->
            Csequence (call, join))))
    ~join;
  let module Type = Llvm_ir.Type in
  if not (Type.equal (Type.of_reg_type join) Type.ptr)
  then
    print_endline
      "a register that holds a tagged integer or a static block is not an LLVM \
       [ptr]"

let () =
  (* [Llvmize] only supports amd64 without stack checks. *)
  if String.equal Config.architecture "amd64" && Config.no_stack_checks
  then (
    Clflags.llvm_backend := true;
    let output_prefix = Filename.temp_file "llvmize_reg_types" "" in
    Llvmize.init ~output_prefix ~ppf_dump:Format.std_formatter;
    Fun.protect run ~finally:(fun () ->
        Llvmize.close_out ();
        List.iter Sys.remove [output_prefix; output_prefix ^ ".ll"]));
  print_endline "OK"
