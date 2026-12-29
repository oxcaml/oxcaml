(* Checks the instructions that [Llvmize] emits for [Reinterpret_cast]. LLVM
   only accepts a [bitcast] between types of the same size, and not between an
   integer and a pointer. *)

open Cmm

let dbg = Debuginfo.none

(* A function that applies [cast] to its argument. *)
let fundecl ~arg ~returns (cast : reinterpret_cast) =
  let var = Backend_var.create_local "arg" in
  { fun_name = global_symbol ~ty:typ_code_pointer "f";
    fun_args = [Backend_var.With_provenance.create var, arg];
    fun_body = Cop (Creinterpret_cast cast, [Cvar var], dbg);
    fun_codegen_options = [];
    fun_poll = Default_poll;
    fun_dbg = dbg;
    fun_ret_type = returns
  }

module Selection = Cfg_selectgen.Make (Cfg_selection)

(* The lines of the LLVM IR that [Llvmize] writes for [fundecl]. *)
let llvm_ir fundecl =
  let output_prefix = Filename.temp_file "reinterpret_casts" "" in
  let llvm_ir_file = output_prefix ^ ".ll" in
  Fun.protect
    ~finally:(fun () ->
      Llvmize.close_out ();
      List.iter
        (fun file -> if Sys.file_exists file then Sys.remove file)
        [output_prefix; llvm_ir_file])
    (fun () ->
      Llvmize.init ~output_prefix ~ppf_dump:Format.std_formatter;
      Llvmize.begin_assembly ~sourcefile:None;
      Llvmize.cfg
        (Selection.emit_fundecl ~future_funcnames:Misc.Stdlib.String.Set.empty
           fundecl);
      Llvmize.end_assembly ();
      In_channel.with_open_text llvm_ir_file In_channel.input_lines)

type llvm_type =
  | Bits of int
  | Pointer

let llvm_type words =
  match words with
  | ["i32"] | ["float"] -> Some (Bits 32)
  | ["i64"] | ["double"] -> Some (Bits 64)
  | "ptr" :: _ -> Some Pointer
  | _ -> None

(* The types that a [bitcast] instruction converts from and to. *)
let bitcast_types line =
  let words =
    List.filter
      (fun word -> not (String.equal word ""))
      (String.split_on_char ' ' line)
  in
  match words with
  | _result :: "=" :: "bitcast" :: rest -> (
    let rec split from words =
      match words with
      | _arg :: "to" :: to_ -> Some (List.rev from, to_)
      | word :: words -> split (word :: from) words
      | [] -> None
    in
    match split [] rest with
    | Some (from, to_) -> Some (llvm_type from, llvm_type to_)
    | None -> Some (None, None))
  | _ -> None

let check name ~arg ~returns cast =
  List.iter
    (fun line ->
      match bitcast_types line with
      | None -> ()
      | Some (Some (Bits from), Some (Bits to_)) when from = to_ -> ()
      | Some _ -> Printf.printf "%s: invalid%s\n" name line)
    (llvm_ir (fundecl ~arg ~returns cast))

let () =
  (* [Llvmize] only supports amd64 without stack checks. *)
  if String.equal Config.architecture "amd64" && Config.no_stack_checks
  then (
    Oxcaml_flags.Experimental.set_enabled Feature_llvm_backend ~enabled:true;
    (* [Llvmize] names the module's symbols after the current unit. *)
    Env.set_current_unit
      (Unit_info.make_dummy ~input_name:"reinterpret_casts.ml"
         (Compilation_unit.of_string "Reinterpret_casts"));
    Oxcaml_flags.keep_llvmir := true;
    check "Float_of_int64" ~arg:typ_int ~returns:typ_float Float_of_int64;
    check "Int64_of_float" ~arg:typ_float ~returns:typ_int Int64_of_float;
    check "Float32_of_int32" ~arg:typ_int ~returns:typ_float32 Float32_of_int32;
    check "Int32_of_float32" ~arg:typ_float32 ~returns:typ_int Int32_of_float32;
    check "Float_of_float32" ~arg:typ_float32 ~returns:typ_float
      Float_of_float32;
    check "Float32_of_float" ~arg:typ_float ~returns:typ_float32
      Float32_of_float;
    check "Int64_of_value" ~arg:typ_val ~returns:typ_int Int64_of_value;
    check "Value_of_int64" ~arg:typ_int ~returns:typ_val Value_of_int64);
  print_endline "OK"
