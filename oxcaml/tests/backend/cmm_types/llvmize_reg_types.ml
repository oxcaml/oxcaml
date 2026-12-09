(* Checks how [Llvmize] treats a register that holds a join of a tagged integer
   and a static block. Such a register is an [Out_of_heap_val]: the GC ignores
   it, so it is a pointer that LLVM leaves alone at a statepoint, and it can be
   live across one. *)

open Cmm

let dbg = Debuginfo.none

type var =
  { param : Backend_var.With_provenance.t * machtype;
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

let cond = var "cond" typ_naked_int

let tagged = var "tagged" typ_tagged_int

let static = var "static" typ_static_block

let run () =
  let join = var "join" typ_void in
  let fundecl =
    { fun_name = global_symbol ~ty:typ_code_pointer "ignorable_live_across_call";
      fun_args = [cond.param; tagged.param; static.param];
      fun_body =
        Clet
          ( fst join.param,
            if_ cond.use tagged.use static.use,
            Csequence (call, join.use) );
      fun_codegen_options = [];
      fun_poll = Default_poll;
      fun_dbg = dbg;
      fun_ret_type = machtype_of_scannable_class gc_ignorable_value_class
    }
  in
  let cfg_with_layout = select fundecl in
  if not (has_register_of_type cfg_with_layout Out_of_heap_val)
  then print_endline "the join is not in an [Out_of_heap_val] register";
  (* [Llvmize.cfg] stops with a fatal error on a function that it rejects. *)
  Llvmize.cfg cfg_with_layout;
  let module Type = Llvm_ir.Type in
  if not (Type.equal (Type.of_reg_type Out_of_heap_val) Type.ptr)
  then print_endline "an [Out_of_heap_val] register is not an LLVM [ptr]"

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
