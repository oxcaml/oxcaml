(**********************************************************************************
 *                             MIT License                                        *
 *                                                                                *
 *                                                                                *
 * Copyright (c) 2023 Jane Street Group LLC                                       *
 *                                                                                *
 * Permission is hereby granted, free of charge, to any person obtaining a copy   *
 * of this software and associated documentation files (the "Software"), to deal  *
 * in the Software without restriction, including without limitation the rights   *
 * to use, copy, modify, merge, publish, distribute, sublicense, and/or sell      *
 * copies of the Software, and to permit persons to whom the Software is          *
 * furnished to do so, subject to the following conditions:                       *
 *                                                                                *
 * The above copyright notice and this permission notice shall be included in all *
 * copies or substantial portions of the Software.                                *
 *                                                                                *
 * THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR     *
 * IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,       *
 * FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE    *
 * AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER         *
 * LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,  *
 * OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE  *
 * SOFTWARE.                                                                      *
 *                                                                                *
 **********************************************************************************)

open Printf
open Misc
open Config

module CU = Compilation_unit

(* Eta-expansion gives [create_process] and [waitpid] the unannotated types
   required by [Compiler_owee.Unix_intf.S]. *)
module Unix_for_owee = struct
  include Unix

  let create_process prog args stdin stdout stderr =
    Unix.create_process prog args stdin stdout stderr

  let waitpid flags pid = Unix.waitpid flags pid
end

let make_cached_generic_functions unix ~ppf_dump ~id genfns =
  let name = Generic_fns.Partition.name id in
  Location.input_name := name; (* set name of "current" input *)
  let startup_comp_unit = Generic_fns.Partition.to_cu id in
  let startup_unit_info =
    Unit_info.make_dummy ~input_name:name startup_comp_unit
  in
  Compilenv.reset startup_unit_info;
  Emit.begin_assembly unix;
  Asmgen.emit_codegen_variant_guard_reference ();
  let compile_phrase p = Asmgen.compile_phrase ~ppf_dump p in
  Profile.record_call "genfns" (fun () ->
    List.iter compile_phrase (
      Generic_fns.compile ~cache:true ~shared:true genfns));
 Emit.end_assembly ()

let cached_generic_functions unix ~ppf_dump ~id output_name genfns =
  Profile.record_call output_name (fun () ->
    let startup = output_name ^ ext_asm in
    Profile.record_call "compile_unit" (fun () ->
      let obj_filename = output_name ^ ext_obj in
      Asmgen.compile_unit unix ~output_prefix:output_name
        ~asm_filename:startup ~keep_asm:false
        ~obj_filename
        ~may_reduce_heap:true
        ~ppf_dump
        (fun () ->
          make_cached_generic_functions unix ~ppf_dump ~id genfns);
      obj_filename
    );
  )

let generate filename =
  let unix = (module Unix_for_owee : Compiler_owee.Unix_intf.S) in
  Clflags.set_target Clflags.Target.Native;
  Clflags.use_linscan := true;
  Clflags.function_sections := Config.function_sections;
  Compmisc.init_path ();
  let file_prefix = Filename.remove_extension filename ^ ext_lib in
  let genfns_partitions = Generic_fns.Cache.all () in
  let objects = ref [] in
  let temporary_files = ref [] in
  Fun.protect
    ~finally:(fun () -> List.iter remove_file !temporary_files)
    (fun () ->
       Hashtbl.iter (fun name partition ->
         let output_name = Filename.temp_file ("cached-generated-" ^ Generic_fns.Partition.to_string name) "" in
         temporary_files := output_name :: !temporary_files;
         let obj =
           cached_generic_functions
             unix ~ppf_dump:Format.std_formatter ~id:name output_name partition
         in
         temporary_files := obj :: !temporary_files;
         objects := obj :: !objects
       ) genfns_partitions;
       if Ccomp.create_archive file_prefix !objects <> 0
       then begin
         remove_file file_prefix;
         Location.input_name := file_prefix;
         raise (Linkenv.Error (Archiver_error file_prefix))
       end)

let arg_usage =
  Printf.sprintf
    "%s [options] FILE : Generate the archive of cached generic functions \
     FILE (with the extension of archives) for a codegen variant: the one \
     that -codegen-variant names, and base without that option"
    Sys.argv.(0)

(* The variant that -codegen-variant names is the archive to generate. *)
let named_codegen_variant = ref None

let set_codegen_variant name =
  match Codegen_variant.of_string name with
  | Some variant -> named_codegen_variant := Some variant
  | None ->
    raise (Arg.Bad (Printf.sprintf "unknown codegen variant %S" name))

(* An archive is for one codegen variant: its members refer to the
   link-time guards of that variant
   ([Asmgen.emit_codegen_variant_guard_reference]), so the linker refuses
   the archive in a program built for another one. *)
let arg_spec =
  [ ( "-codegen-variant",
      Arg.String set_codegen_variant,
      "<name>  Generate the archive for the named codegen variant (e.g. \
       base or fp)" ) ]

(* The output file is only recorded during parsing and the generation runs
   once parsing is complete, so the option takes effect regardless of
   whether it appears before or after FILE. *)
let output_file = ref None

let set_output_file filename =
  match !output_file with
  | None -> output_file := Some filename
  | Some _ -> raise (Arg.Bad "only one FILE may be given")

let main () =
  Memtrace.trace_if_requested ~context:"ocamlopt" ();
  (try
     Arg.parse_expand arg_spec set_output_file arg_usage;
     Option.iter Codegen_variant.apply !named_codegen_variant;
     match !output_file with
     | None ->
       prerr_endline arg_usage;
       exit 2
     | Some filename -> generate filename
   with
   | Compenv.Exit_with_status status -> exit status
   | exn ->
     Location.report_exception Format.err_formatter exn;
     exit 2);
  exit 0

let _ = main ()
