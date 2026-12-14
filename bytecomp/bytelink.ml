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

(* Link a set of .cmo files and produce a bytecode executable. *)

open Misc
open Config
open Cmo_format

module String = Misc.Stdlib.String
module CU = Compilation_unit

module Dep = struct
  type t = CU.t * CU.t
  let compare (cu1, cu2) (cu1', cu2') =
    let c = CU.compare cu1 cu1' in
    if c <> 0 then c else CU.compare cu2 cu2'
end

module DepSet = Set.Make (Dep)

type error =
  | File_not_found of filepath
  | Not_an_object_file of filepath
  | Wrong_object_name of filepath
  | Symbol_error of filepath * Symtable.error
  | Inconsistent_import of CU.Name.t * filepath * filepath
  | Pending_imports of filepath * CU.Name.t
  | Recorded_cmi_not_found of CU.Name.t * filepath
  | Persistent_deps_when_linking
  | Custom_runtime
  | File_exists of filepath
  | Cannot_open_dll of filepath
  | Camlheader of string * filepath
  | Link_error of Linkdeps.error
  | Needs_custom_runtime of string

exception Error of error

type link_action =
    Link_object of string * compilation_unit_descr
      (* Name of .cmo file and descriptor of the unit *)
  | Link_archive of string * compilation_unit_descr list
      (* Name of .cma file and descriptors of the units to be linked. *)

(* Add C objects and options from a library descriptor *)
(* Ignore them if -noautolink or -use-runtime or -use-prim was given *)

let lib_ccobjs = ref []
let lib_ccopts = ref []
let lib_dllibs = ref []

let add_ccobjs obj_name origin l =
  if not !Clflags.no_auto_link then begin
    if
      String.length !Clflags.use_runtime = 0
      && String.length !Clflags.use_prims = 0
    then begin
      if l.lib_custom then Clflags.custom_runtime := true;
      lib_ccobjs := l.lib_ccobjs @ !lib_ccobjs;
      let replace_origin =
        Misc.replace_substring ~before:"$CAMLORIGIN" ~after:origin
      in
      lib_ccopts := List.map replace_origin l.lib_ccopts @ !lib_ccopts;
    end else if l.lib_custom then
      raise(Error(Needs_custom_runtime obj_name));
    lib_dllibs := l.lib_dllibs @ !lib_dllibs
  end

(* A note on ccobj ordering:
   - Clflags.ccobjs is in reverse order w.r.t. what was given on the
        ocamlc command line;
   - l.lib_ccobjs is also in reverse order w.r.t. what was given on the
        ocamlc -a command line when the library was created;
   - Clflags.ccobjs is reversed just before calling the C compiler for the
        custom link;
   - .cma files on the command line of ocamlc are scanned right to left;
   - Before linking, we add lib_ccobjs after Clflags.ccobjs.
   Thus, for ocamlc a.cma b.cma obj1 obj2
   where a.cma was built with ocamlc -i ... obja1 obja2
     and b.cma was built with ocamlc -i ... objb1 objb2
   lib_ccobjs starts as [],
   becomes objb2 objb1 when b.cma is scanned,
   then obja2 obja1 objb2 objb1 when a.cma is scanned.
   Clflags.ccobjs was initially obj2 obj1.
   and is set to obj2 obj1 obja2 obja1 objb2 objb1.
   Finally, the C compiler is given objb1 objb2 obja1 obja2 obj1 obj2,
   which is what we need.  (If b depends on a, a.cma must appear before
   b.cma, but b's C libraries must appear before a's C libraries.)
*)

(* First pass: determine which units are needed *)

let required compunit =
  Symtable.required_compunits compunit.cu_reloc
    @ compunit.cu_required_compunits

let provided compunit =
  List.filter_map (fun (rel, _pos) ->
  match rel with
    | Reloc_setcompunit cu -> Some cu
    | _ -> None) compunit.cu_reloc

let linkdeps_unit ldeps ~filename compunit =
  let requires = required compunit in
  (* [requires] contains pack submodules *)
  let provides = provided compunit in
  let compunit = compunit.cu_name in
  Linkdeps.add ldeps ~filename ~compunit ~requires ~provides

let scan_file ldeps obj_name tolink =
  let file_name =
    try
      Load_path.find obj_name
    with Not_found ->
      raise(Error(File_not_found obj_name)) in
  let ic = open_in_bin file_name in
  try
    let buffer = really_input_string ic (String.length cmo_magic_number) in
    if buffer = cmo_magic_number then begin
      (* This is a .cmo file. It must be linked in any case.
         Read the relocation information to see which modules it
         requires. *)
      let compunit_pos = input_binary_int ic in  (* Go to descriptor *)
      seek_in ic compunit_pos;
      let compunit = (input_value ic : compilation_unit_descr) in
      close_in ic;
      linkdeps_unit ldeps ~filename:obj_name compunit;
      Link_object(file_name, compunit) :: tolink
    end
    else if buffer = cma_magic_number then begin
      (* This is an archive file. Each unit contained in it will be linked
         in only if needed. *)
      let pos_toc = input_binary_int ic in    (* Go to table of contents *)
      seek_in ic pos_toc;
      let toc = (input_value ic : library) in
      close_in ic;
      add_ccobjs obj_name (Filename.dirname file_name) toc;
      let required =
        List.fold_right
          (fun compunit reqd ->
             let name = compunit.cu_name in
            if compunit.cu_force_link
            || !Clflags.link_everything
            || Linkdeps.required ldeps name
            then begin
              linkdeps_unit ldeps ~filename:obj_name compunit;
              compunit :: reqd
            end else
              reqd)
          toc.lib_units [] in
      Link_archive(file_name, required) :: tolink
    end
    else raise(Error(Not_an_object_file file_name))
  with
    End_of_file -> close_in ic; raise(Error(Not_an_object_file file_name))
  | x -> close_in ic; raise x

(* Second pass: link in the required units *)

(* Consistency check between interfaces *)

module Consistbl = Consistbl.Make (CU.Name) (Unit)

let crc_interfaces = Consistbl.create ()
let interfaces = ref ([] : CU.Name.t list)
(* An import with a recorded location leaves the imports of its .cmi to be
   checked. Once they are, it stands for the imports in
   [resolved_pending_imports]: itself and the imports of its .cmi, none of
   which has a recorded location. Those left as they are have their location
   in [unresolved_pending_imports]. *)
let resolved_pending_imports
  : Import_info.t CU.Name.Map.t CU.Name.Tbl.t = CU.Name.Tbl.create 17
let unresolved_pending_imports : filepath CU.Name.Tbl.t = CU.Name.Tbl.create 17

(* An import with a CRC is preferred to an alias of the same name. *)
let add_import import imports =
  CU.Name.Map.update (Import_info.name import)
    (function
      | Some old when Option.is_some (Import_info.Intf.crc old) -> Some old
      | Some _ | None -> Some import)
    imports

(* The .cmi of an interface whose imports are left to be checked is loaded
   from its recorded location, or looked up in the load path under
   -ignore-persistent-deps. *)
let find_pending_cmi ~source name ~cmi_path =
  if !Clflags.ignore_persistent_deps
  then
    match Load_path.find_normalized (CU.Name.to_string name ^ ".cmi") with
    | filename -> filename
    | exception Not_found -> raise (Error (Pending_imports (source, name)))
  else
    match Load_path.resolve_manifest_location cmi_path with
    | Some filename when Sys.file_exists filename -> filename
    | Some _ | None -> raise (Error (Recorded_cmi_not_found (name, cmi_path)))

let rec check_interface ~resolve ~source import =
  let name = Import_info.name import in
  interfaces := name :: !interfaces;
  Option.iter
    (fun crc -> Consistbl.check crc_interfaces name () crc source)
    (Import_info.Intf.crc import);
  match
    Compilation_unit.Name.Found.cmi_path (Import_info.Intf.found import)
  with
  | None -> None
  | Some cmi_path when not resolve ->
    CU.Name.Tbl.replace unresolved_pending_imports name cmi_path;
    None
  | Some cmi_path ->
    match CU.Name.Tbl.find_opt resolved_pending_imports name with
    | Some _ as imports -> imports
    | None ->
      let source = find_pending_cmi ~source name ~cmi_path in
      let cmi = Cmi_format.read_cmi_lazy source in
      Consistbl.check crc_interfaces name () cmi.cmi_crc source;
      let self =
        Import_info.Intf.create_loaded
          (Compilation_unit.Name.Found.without_cmi_path name)
          ~crc:cmi.cmi_crc
      in
      let imports =
        Array.fold_left
          (fun imports import ->
            match check_interface ~resolve ~source import with
            | None -> add_import import imports
            | Some resolved ->
              CU.Name.Map.fold (fun _ -> add_import) resolved imports)
          (CU.Name.Map.singleton name self)
          cmi.cmi_crcs
      in
      CU.Name.Tbl.replace resolved_pending_imports name imports;
      Some imports

(* Checks the given imports, and returns them with those resolved replaced by
   what they stand for. *)
let check_interfaces ~resolve ~source imports =
  let resolved = Array.map (check_interface ~resolve ~source) imports in
  if Array.for_all Option.is_none resolved
  then imports
  else begin
    let add (names, by_name) import =
      let name = Import_info.name import in
      let names =
        if CU.Name.Map.mem name by_name then names else name :: names
      in
      names, add_import import by_name
    in
    let acc = ref ([], CU.Name.Map.empty) in
    Array.iteri
      (fun i import ->
        match resolved.(i) with
        | None -> acc := add !acc import
        | Some resolved ->
          acc := CU.Name.Map.fold (fun _ import acc -> add acc import)
                   resolved !acc)
      imports;
    let names, by_name = !acc in
    List.rev_map (fun name -> CU.Name.Map.find name by_name) names
    |> Array.of_list
  end

let check_consistency ~resolve file_name cu =
  try check_interfaces ~resolve ~source:file_name cu.cu_imports
  with Consistbl.Inconsistency {
      unit_name = name;
      inconsistent_source = user;
      original_source = auth;
    } ->
    raise(Error(Inconsistent_import(name, user, auth)))

let extract_crc_interfaces () =
  Consistbl.extract !interfaces crc_interfaces
  |> List.map (fun (name, crc) ->
       match crc, CU.Name.Tbl.find_opt unresolved_pending_imports name with
       | Some ((), crc), Some cmi_path ->
         Import_info.Intf.create_loaded
           (Compilation_unit.Name.Found.create name ~cmi_path) ~crc
       | _, _ -> Import_info.Intf.create name ~crc:(Option.map snd crc))

let clear_crc_interfaces () =
  Consistbl.clear crc_interfaces;
  interfaces := [];
  CU.Name.Tbl.reset resolved_pending_imports;
  CU.Name.Tbl.reset unresolved_pending_imports

(* Record compilation events *)

let debug_info = ref ([] : (int * Instruct.debug_event list * string list) list)

(* Link in a compilation unit *)

let link_compunit accu output_fun currpos_fun inchan file_name compunit =
  ignore
    (check_consistency ~resolve:true file_name compunit : Import_info.t array);
  seek_in inchan compunit.cu_pos;
  let code_block =
    Bigarray.Array1.create Bigarray.Char Bigarray.c_layout compunit.cu_codesize
  in
  match
    In_channel.really_input_bigarray inchan code_block 0 compunit.cu_codesize
  with
    | None -> raise End_of_file
    | Some () -> ();
  Symtable.patch_object code_block compunit.cu_reloc;
  if !Clflags.debug && compunit.cu_debug > 0 then begin
    seek_in inchan compunit.cu_debug;
    let debug_event_list : Instruct.debug_event list =
      Compression.input_value inchan in
    let debug_dirs : string list =
      Compression.input_value inchan in
    let file_path = Filename.dirname (Location.absolute_path file_name) in
    let debug_dirs =
      if List.mem file_path debug_dirs
      then debug_dirs
      else file_path :: debug_dirs in
    debug_info := (currpos_fun(), debug_event_list, debug_dirs) :: !debug_info
  end;
  output_fun code_block;
  let fold_primitive needs_stdlib name =
    if !Clflags.link_everything then
      Symtable.require_primitive name;
    (needs_stdlib || name = "%standard_library_default")
  in
  List.fold_left fold_primitive accu compunit.cu_primitives

(* Link in a .cmo file *)

let link_object accu output_fun currpos_fun file_name compunit =
  In_channel.with_open_bin file_name @@ fun inchan ->
    try link_compunit accu output_fun currpos_fun inchan file_name compunit
    with Symtable.Error msg -> raise(Error(Symbol_error(file_name, msg)))

(* Link in a .cma file *)

let link_archive accu output_fun currpos_fun file_name units_required =
  In_channel.with_open_bin file_name @@ fun inchan ->
    List.fold_left
      (fun accu cu ->
         let name =
           file_name ^ "(" ^ (CU.full_path_as_string cu.cu_name) ^ ")"
         in
         try
           link_compunit accu output_fun currpos_fun inchan name cu
         with Symtable.Error msg ->
           raise(Error(Symbol_error(name, msg))))
      accu units_required

(* Link in a .cmo or .cma file *)

let link_file output_fun currpos_fun accu = function
    Link_object(file_name, unit) ->
      link_object accu output_fun currpos_fun file_name unit
  | Link_archive(file_name, units) ->
      link_archive accu output_fun currpos_fun file_name units

let link_files output_fun currpos_fun =
  List.fold_left (link_file output_fun currpos_fun) false

(* Output the debugging information *)
(* Format is:
      <int32>          number of event lists
      <int32>          offset of first event list
      <output_value>   first event list
      ...
      <int32>          offset of last event list
      <output_value>   last event list *)

let output_debug_info oc =
  output_binary_int oc (List.length !debug_info);
  List.iter
    (fun (ofs, evl, debug_dirs) ->
      output_binary_int oc ofs;
      output_value oc evl;
      output_value oc debug_dirs)
    !debug_info;
  debug_info := []

(* Transform a file name into an absolute file name *)

let make_absolute file =
  if not (Filename.is_relative file) then file
  else Location.rewrite_absolute_path
         (Filename.concat (Sys.getcwd()) file)

type launch_method =
| Shebang_bin_sh of string
| Shebang_runtime
| Executable

(* See https://www.in-ulm.de/~mascheck/various/shebang/#origin for a deep
   dive into shebangs.
   - Whitespace (space or horizontal tab) delimits the interpreter from an
     optional argument
   - The path clearly must not contain a linefeed
   - A maximum length of 125 (128 less the #! and the newline) is picked as a
     portable maximum (it's actually Linux's prior to kernel v5.1), rather than
     actually probing the maximum length in configure *)
let invalid_for_shebang_line path =
  let invalid_char = function ' ' | '\t' | '\n' -> true | _ -> false in
  String.length path > 125 || String.exists invalid_char path

let find_bin_sh () =
  let output_file = Filename.temp_file "caml_bin_sh" "" in
  let result =
  try
    let run command args =
      let cmd =
        Filename.quote_command ~stdout:output_file command args
      in
      if !Clflags.verbose then
        Printf.eprintf "+ %s\n" cmd;
      (Sys.command cmd = 0)
    in
    (* While [command -v] and [command -p] are long-standing Posix commands,
       the ability to combine them as [command -p -v] is actually Posix Issue 7
       and so of course Solaris does not support it *)
    if run "command" ["-p"; "-v"; "sh"] ||
       run "sh" ["-c"; "PATH=\"`getconf PATH`\" command -v sh"] then
      In_channel.with_open_text output_file input_line
    else
      ""
  with Sys_error _
     | End_of_file -> ""
  in
  remove_file output_file;
  result

(* Writes the shell script version of the bytecode launcher to outchan *)
let write_sh_launcher outchan bin_sh bindir search runtime =
  let open struct type tag = DFE | F | FE end in
  let l tag fmt =
    let output s =
      match tag, search with
      | DFE, _
      | F, Config.Fallback
      | FE, (Config.Fallback | Config.Enable) ->
          output_string outchan (String.trim s);
          output_char outchan '\n'
      | _ ->
          ()
    in
    Printf.ksprintf output fmt
  in
  let runtime = Filename.quote runtime in
  let bin = Filename.quote (Filename.concat bindir "") in
  let exec =
    if search = Config.Disable then
      runtime
    else
      {|"$c"|}
  in
  let release =
    Printf.sprintf "%d.%d" Sys.ocaml_release.major Sys.ocaml_release.minor
  in
  (* Each of the three search modes requires a slightly different shell script.
     However, these shell scripts do have one very useful property: the script
     for Fallback adds lines to the script for Enable which adds lines to the
     script for Disable, but none of them change lines (apart from a trivial
     tweak to the exec line for the Disable script).
     The lines below are laid out to reflect this, with the tag letters
     D(isable), F(allback) and E(nable) for the lines in each script. If a line
     is emitted, it is first passed to String.trim, which allows indentation and
     a column-based layout to be used.

     The Disable script just needs to exec the runtime. The two searching modes
     do a few more calculations and will ultimately exec the contents of $c
     (which is why exec_arg above is set to the literal string {v "$c" v}).

     In the script itself:
     - $r is the name of the runtime ('ocamlrun', 'ocamlrund', etc.)
     - $d is calculated in the script as $(dirname "$0") - i.e. the directory
       containing the bytecode executable itself
     - $c will ultimately be the runtime to exec. If it is empty, then the
       script displays an error message. For Fallback, $c will be the first
       runtime to try (i.e. the runtime in bindir), and the bindir passed must
       end with a separator (which is ensured by Filename.concat above)

     The script tries up to three options:
     - exec $c, if it exists (prefer the runtime in bindir)
     - exec $d/$r, if it exists (prefer a runtime in the same directory
       as the bytecode executable)
     - otherwise try $(command -v "$r") (search PATH for the runtime)

     If the script fails to find an interpreter, $c will always be empty
       (since [command -v] will have returned an empty string) and an
       error message can be displayed. *)
  l DFE {|#!%s                                                     |} bin_sh;
  l  FE {|r=%s                                                     |} runtime;
  l  F  {|c=%s"$r"                                                 |} bin;
  l  F  {|if ! test -f "$c"; then                                  |};
  l  FE {|  d="$(dirname "$0" 2>/dev/null)"                        |};
  l  FE {|  test -z "$d" || d="${d%%/}/"                           |};
  l  FE {|  c="$(command -v "$d$r")"                               |};
  l  FE {|  test -n "$c" || c="$(command -v "$r")"                 |};
  l  F  {|fi                                                       |};
  l  FE {|if test -z "$c"; then                                    |};
  l  FE {|  echo 'This program requires an OCaml %s interpreter'>&2|} release;
  l  FE {|  echo "$r not found either alongside $0 or in \$PATH">&2|};
  l  FE {|else                                                     |};
  l DFE {|  exec %s "$0" "$@"                                      |} exec;
  l  FE {|fi                                                       |};
  l  FE {|exit 126                                                 |}

(* Writes the executable header to outchan and writes the RNTM section, if
   needed. Returns a toc_writer (i.e. Bytesections.init_record is always
   called) *)

let write_header outchan =
  let zinc_runtime_id, write_exe_launcher =
    let header =
      let header = "runtime-launch-info" in
      try Load_path.find header
      with Not_found -> raise (Error (File_not_found header))
    in
    let data =
      try In_channel.with_open_bin header In_channel.input_all
      with Sys_error msg -> raise (Error (Camlheader (msg, header)))
    in
    let zinc_runtime_id, offset =
      if String.length data < 2 then
        raise (Error (Camlheader ("corrupt header", header)))
      else if data.[0] = '\000' then
        None, 1
      else
        let zinc = Misc.RuntimeID.of_string (String.sub data 0 7) in
        if Option.fold ~none:false ~some:Misc.RuntimeID.is_zinc zinc then
          zinc, 7
        else
          raise (Error (Camlheader ("corrupt header", header)))
    in
    let write_exe_header outchan =
      let len = String.length data in
      Out_channel.output_substring outchan data offset (len - offset)
    in
    zinc_runtime_id, write_exe_header
  in
  let runtime, search =
    if String.length !Clflags.use_runtime > 0 then
      let runtime = !Clflags.use_runtime in
      if Filename.is_relative runtime then
        Filename.concat (Sys.getcwd ()) runtime, Config.Disable
      else
        make_absolute runtime, Config.Disable
    else
      let runtime =
        let runtime = "ocamlrun" ^ !Clflags.runtime_variant in
        let some = Misc.RuntimeID.ocamlrun !Clflags.runtime_variant in
        Option.fold ~none:runtime ~some zinc_runtime_id
      in
      let runtime =
        if !Clflags.search_method = Config.Disable then
          Filename.concat !Clflags.target_bindir runtime
        else
          runtime
      in
      runtime, !Clflags.search_method
  in
  (* Determine which method will be used for launching the executable:
     Executable: concatenate the bytecode image to the executable stub
     Shebang_runtime: #! line with the required runtime
     Shebang_bin_sh: #! for a shell script calling exec *)
  let launcher =
    match !Clflags.launch_method with
    | Config.Executable ->
        Executable
    | Config.Shebang sh ->
        if search <> Config.Disable || invalid_for_shebang_line runtime then
          let sh =
            match sh with
            | Some sh -> sh
            | None -> find_bin_sh ()
          in
          if sh = "" || invalid_for_shebang_line sh then
            Executable
          else
            Shebang_bin_sh sh
        else
          Shebang_runtime
  in
  (* Write the header *)
  match launcher with
  | Shebang_runtime ->
      assert (search = Config.Disable);
      (* Use the runtime directly *)
      Printf.fprintf outchan "#!%s\n" runtime;
      Bytesections.init_record outchan
  | Shebang_bin_sh bin_sh ->
      (* Use the shebang launcher *)
      write_sh_launcher outchan bin_sh !Clflags.target_bindir search runtime;
      Bytesections.init_record outchan
  | Executable ->
      (* Use the executable stub launcher *)
      write_exe_launcher outchan;
      (* The runtime name needs recording in RNTM *)
      let toc_writer = Bytesections.init_record outchan in
      (* stdlib/header.c determines which mode is needed based on whether the
         RNTM section contains an embedded NUL character. For Disable, the path
         is written verbatim (no extra NUL), otherwise the directory separator
         just before the basename is effectively turned into a NUL (for Enable,
         there is no dirname, so the string "begins" with a NUL character). *)
      if search = Disable then
        output_string outchan runtime
      else begin
        if search = Fallback then
          (* Ensure bindir does _not_ end up with a separator *)
          output_string outchan (Filename.(
            dirname (concat !Clflags.target_bindir current_dir_name)));
        output_char outchan '\000';
        output_string outchan runtime
      end;
      Bytesections.record toc_writer RNTM;
      toc_writer

(* Create a bytecode executable file *)

let link_bytecode ?final_name tolink exec_name standalone =
  let final_name = Option.value final_name ~default:exec_name in
  (* Avoid the case where the specified exec output file is the same as
     one of the objects to be linked *)
  List.iter (function
    | Link_object(file_name, _) when file_name = exec_name ->
      raise (Error (Wrong_object_name exec_name));
    | _ -> ()) tolink;
  (* Remove the output file if it exists to avoid permission problems (PR#8354),
     but don't risk removing a special file (PR#11302). *)
  Misc.remove_file exec_name;
  let outperm = if !Clflags.with_runtime then 0o777 else 0o666 in
  let outchan =
    open_out_gen [Open_wronly; Open_trunc; Open_creat; Open_binary]
                 outperm exec_name in
  Misc.try_finally
    ~always:(fun () -> close_out outchan)
    ~exceptionally:(fun () -> remove_file exec_name)
    (fun () ->
       let toc_writer =
         (* Write the header and set the path to the bytecode interpreter *)
         if standalone && !Clflags.with_runtime then
           write_header outchan
         else
           Bytesections.init_record outchan
       in
       (* The bytecode *)
       let start_code = pos_out outchan in
       Symtable.init();
       clear_crc_interfaces ();
       let (tocheck, sharedobjs) =
         let process_dllib ((~suffixed, name) as dllib) (tocheck, sharedobjs) =
           let resolved_name = Dll.extract_dll_name dllib in
           let partial_name =
             if suffixed then
               if String.starts_with ~prefix:"-l" name then
                 (~suffixed, "dll" ^ String.sub name 2 (String.length name - 2))
               else
                 dllib
             else
               (~suffixed:false, resolved_name)
           in
           (resolved_name::tocheck, partial_name::sharedobjs)
         in
         List.fold_right process_dllib !Clflags.dllibs ([], [])
       in
       let check_dlls = standalone && Config.target = Config.host in
       if check_dlls then begin
         (* Initialize the DLL machinery *)
         Dll.init_compile !Clflags.no_std_include;
         Dll.add_path (Load_path.get_path_list ());
         try Dll.open_dlls Dll.For_checking tocheck
         with Failure reason -> raise(Error(Cannot_open_dll reason))
       end;
       let output_fun buf =
         Out_channel.output_bigarray outchan buf 0 (Bigarray.Array1.dim buf)
       and currpos_fun () = pos_out outchan - start_code in
       let needs_stdlib =
         link_files output_fun currpos_fun tolink
       in
       if check_dlls then Dll.close_all_dlls();
       (* The final STOP instruction *)
       output_byte outchan Opcodes.opSTOP;
       output_byte outchan 0; output_byte outchan 0; output_byte outchan 0;
       Bytesections.record toc_writer CODE;
       (* DLL stuff *)
       if standalone then begin
         (* The extra search path for DLLs *)
         if !Clflags.dllpaths <> [] then begin
           output_string outchan (concat_null_terminated !Clflags.dllpaths);
           Bytesections.record toc_writer DLPT
         end;
         (* The names of the DLLs *)
         if sharedobjs <> [] then begin
           let output_sharedobj (~suffixed, name) =
             output_char outchan (if suffixed then '-' else ':');
             output_string outchan name;
             output_byte outchan 0
           in
           List.iter output_sharedobj sharedobjs;
           Bytesections.record toc_writer DLLS
         end
       end;
       (* The names of all primitives *)
       Symtable.output_primitive_names outchan;
       Bytesections.record toc_writer PRIM;
       (* The table of global data *)
       Emitcode.marshal_to_channel_with_possibly_32bit_compat
         ~filename:final_name ~kind:"bytecode executable"
         outchan (Symtable.initial_global_table());
       Bytesections.record toc_writer DATA;
       (* -custom executables don't need OSLD sections - the correct value is
          already included in the runtime. *)
       if standalone && needs_stdlib then begin
         (* OCaml Standard Library Default location *)
         let standard_library_default =
           Option.value
             ~default:Config.standard_library_default
             !Clflags.standard_library_default
         in
         output_string outchan standard_library_default;
         Bytesections.record toc_writer OSLD
       end;
       (* The map of global identifiers *)
       Symtable.output_global_map outchan;
       Bytesections.record toc_writer SYMB;
       (* CRCs for modules *)
       output_value outchan ((extract_crc_interfaces() |> Array.of_list));
       Bytesections.record toc_writer CRCS;
       (* Debug info *)
       if !Clflags.debug then begin
         output_debug_info outchan;
         Bytesections.record toc_writer DBUG
       end;
       (* The table of contents and the trailer *)
       Bytesections.write_toc_and_trailer toc_writer;
    )

(* Output a string as a C array of unsigned ints *)

let output_code_string_counter = ref 0

let output_code_string outchan code =
  let pos = ref 0 in
  let len = Bigarray.Array1.dim code in
  while !pos < len do
    let c1 = Char.code(Bigarray.Array1.get code !pos) in
    let c2 = Char.code(Bigarray.Array1.get code (!pos + 1)) in
    let c3 = Char.code(Bigarray.Array1.get code (!pos + 2)) in
    let c4 = Char.code(Bigarray.Array1.get code (!pos + 3)) in
    pos := !pos + 4;
    Printf.fprintf outchan "0x%02x%02x%02x%02x, " c4 c3 c2 c1;
    incr output_code_string_counter;
    if !output_code_string_counter >= 6 then begin
      output_char outchan '\n';
      output_code_string_counter := 0
    end
  done

(* Output a string as a C string *)

let output_data_string outchan data =
  let counter = ref 0 in
  for i = 0 to String.length data - 1 do
    Printf.fprintf outchan "%d, " (Char.code(data.[i]));
    incr counter;
    if !counter >= 12 then begin
      output_string outchan "\n";
      counter := 0
    end
  done

(* Output a debug stub *)

let output_cds_file outfile =
  Misc.remove_file outfile;
  let outchan =
    open_out_gen [Open_wronly; Open_trunc; Open_creat; Open_binary]
      0o777 outfile in
  Misc.try_finally
    ~always:(fun () -> close_out outchan)
    ~exceptionally:(fun () -> remove_file outfile)
    (fun () ->
       let toc_writer = Bytesections.init_record outchan in
       (* The map of global identifiers *)
       Symtable.output_global_map outchan;
       Bytesections.record toc_writer SYMB;
       (* Debug info *)
       output_debug_info outchan;
       Bytesections.record toc_writer DBUG;
       (* The table of contents and the trailer *)
       Bytesections.write_toc_and_trailer toc_writer;
    )

(* [c_string_literal_of_string s] returns the C literal string representation of
   [s], suitable for embedding in a C source file with type [char_os *]. The
   result includes the quote markers. *)
let c_string_literal_of_string s =
  let b = Buffer.create (String.length s * 2) in
  let utf16le = Bytes.create 4 in
  let escape u =
    match Uchar.to_int u with
      (* Characters with C escape sequences *)
    | 000 (* '\0' *) -> Buffer.add_string b "\\000"
    | 009 (* '\t' *) -> Buffer.add_string b "\\t"
    | 010 (* '\n' *) -> Buffer.add_string b "\\n"
    | 013 (* '\r' *) -> Buffer.add_string b "\\r"
    | 034 (* '\"' *) -> Buffer.add_string b "\\\""
    | 092 (* '\\' *) -> Buffer.add_string b "\\\\"
      (* Most C compilers will have no problem processing UTF-8 in the strings
         with the characters above converted to their C representations. On
         Windows, where the string is [wchar_t *], all characters for which
         iswprint returns 0 are escaped using the extended [\x] notation. *)
    | c when Config.target_win32 && (c < 32 (* ' ' *) || c >= 127) ->
        (* Convert u to UTF-16LE, allowing for surrogate pairs *)
        let len = Bytes.set_utf_16le_uchar utf16le 0 u in
        for i = 1 to len / 2 do
          Printf.bprintf b "\\x%04x" (Bytes.get_uint16_le utf16le ((i - 1) * 2))
        done
    | _ ->
        Buffer.add_utf_8_uchar b u
  in
  if Config.target_win32 then
    Buffer.add_char b 'L';
  Buffer.add_char b '"';
  Seq.iter escape (String.to_utf_8_seq s);
  Buffer.add_char b '"';
  Buffer.contents b

let emit_runtime_standard_library_default outchan =
  let stdlib =
    let default = Config.standard_library_default in
    Option.value ~default !Clflags.standard_library_default in
  let literal = c_string_literal_of_string stdlib in
  Printf.fprintf outchan
    "const char_os * caml_runtime_standard_library_default = %s;\n" literal

(* Output a bytecode executable as a C file *)

let link_bytecode_as_c tolink outfile with_main =
  let outchan = open_out outfile in
  Misc.try_finally
    ~always:(fun () -> close_out outchan)
    ~exceptionally:(fun () -> remove_file outfile)
    (fun () ->
       (* The bytecode *)
       output_string outchan
{|#ifdef __cplusplus
extern "C" {
#endif

#define CAML_INTERNALS
#define CAMLDLLIMPORT
#define CAML_INTERNALS_NO_PRIM_DECLARATIONS

#include <caml/mlvalues.h>
#include <caml/startup.h>
#include <caml/sys.h>
#include <caml/misc.h>

const enum caml_byte_program_mode caml_byte_program_mode = EMBEDDED;

static int caml_code[] = {
|};
       Symtable.init();
       clear_crc_interfaces ();
       let currpos = ref 0 in
       let output_fun code =
         output_code_string outchan code;
         currpos := !currpos + (Bigarray.Array1.dim code)
       and currpos_fun () = !currpos in
       ignore (link_files output_fun currpos_fun tolink);
       (* The final STOP instruction *)
       Printf.fprintf outchan "\n0x%x};\n" Opcodes.opSTOP;
       (* The table of global data *)
       output_string outchan {|
static char caml_data[] = {
|};
       output_data_string outchan
         (Marshal.to_string (Symtable.initial_global_table()) []);
       output_string outchan {|
};
|};
       (* The sections *)
       let sections : (string * Obj.t) array =
         [| Bytesections.Name.to_string SYMB,
            Symtable.data_global_map();
            Bytesections.Name.to_string CRCS,
            Obj.repr(extract_crc_interfaces() |> Array.of_list) |]
       in
       output_string outchan {|
static char caml_sections[] = {
|};
       output_data_string outchan
         (Marshal.to_string sections []);
       output_string outchan {|
};

|};
       emit_runtime_standard_library_default outchan;
       (* The table of primitives *)
       Symtable.output_primitive_table outchan;
       (* The entry point *)
       if with_main then begin
         output_string outchan {|
int main_os(int argc, char_os **argv)
{
  caml_startup_code(caml_code, sizeof(caml_code),
                    caml_data, sizeof(caml_data),
                    caml_sections, sizeof(caml_sections),
                    /* pooling */ 0,
                    (char_os const * const *) argv);
  caml_do_exit(0);
  return 0; /* not reached */
}
|}
       end else begin
         output_string outchan {|
void caml_startup(char_os const * const * argv)
{
  caml_startup_code(caml_code, sizeof(caml_code),
                    caml_data, sizeof(caml_data),
                    caml_sections, sizeof(caml_sections),
                    /* pooling */ 0,
                    argv);
}

value caml_startup_exn(char_os const * const * argv)
{
  return caml_startup_code_exn(caml_code, sizeof(caml_code),
                               caml_data, sizeof(caml_data),
                               caml_sections, sizeof(caml_sections),
                               /* pooling */ 0,
                               argv);
}

void caml_startup_pooled(char_os const * const * argv)
{
  caml_startup_code(caml_code, sizeof(caml_code),
                    caml_data, sizeof(caml_data),
                    caml_sections, sizeof(caml_sections),
                    /* pooling */ 1,
                    argv);
}

value caml_startup_pooled_exn(char_os const * const * argv)
{
  return caml_startup_code_exn(caml_code, sizeof(caml_code),
                               caml_data, sizeof(caml_data),
                               caml_sections, sizeof(caml_sections),
                               /* pooling */ 1,
                               argv);
}
|}
       end;
       output_string outchan {|
#ifdef __cplusplus
}
#endif
|};
    );
  if not with_main && !Clflags.debug then
    output_cds_file ((Filename.chop_extension outfile) ^ ".cds")

let runtime_library_name runtime_variant =
  if runtime_variant = "_shared" && Config.suffixing then
    Misc.RuntimeID.shared_runtime Sys.Bytecode
  else
    "-lcamlrun" ^ runtime_variant

(* Build a custom runtime *)

let build_custom_runtime prim_name exec_name =
  let runtime_lib =
    if not !Clflags.with_runtime
    then ""
    else runtime_library_name !Clflags.runtime_variant
  in
  let stable_name =
    if not !Clflags.keep_camlprimc_file then
      Some "camlprim.c"
    else
      None
  in
  let prims_obj = Filename.temp_file "camlprim" Config.ext_obj in
  let result =
    Ccomp.compile_file ~output:prims_obj ?stable_name prim_name = 0
    && Ccomp.call_linker Ccomp.Exe exec_name
        ([prims_obj] @ List.rev !Clflags.ccobjs @ [runtime_lib])
        (Clflags.std_include_flag "-I" ^ " " ^ Config.bytecomp_c_libraries) = 0
  in
  remove_file prims_obj;
  result

let append_bytecode bytecode_name exec_name =
  let oc = open_out_gen [Open_wronly; Open_append; Open_binary] 0 exec_name in
  let ic = open_in_bin bytecode_name in
  copy_file ic oc;
  close_in ic;
  close_out oc

(* Fix the name of the output file, if the C compiler changes it behind
   our back. *)

let fix_exec_name name =
  match Sys.os_type with
    "Win32" | "Cygwin" ->
      if String.contains name '.' then name else name ^ ".exe"
  | _ -> name

(* Main entry point (build a custom runtime if needed) *)

let link objfiles output_name =
  if !Clflags.persistent_deps then raise (Error Persistent_deps_when_linking);
  let objfiles =
    match
      !Clflags.nopervasives,
      !Clflags.output_c_object,
      !Clflags.output_complete_executable
    with
    | true, _, _         -> objfiles
    | false, true, false -> "stdlib.cma" :: objfiles
    | _                  -> "stdlib.cma" :: objfiles @ ["std_exit.cmo"]
  in
  let ldeps = Linkdeps.create ~complete:true in
  let tolink = List.fold_right (scan_file ldeps) objfiles [] in
  (match Linkdeps.check ldeps with
   | None -> ()
   | Some e -> raise (Error (Link_error e)));
  Clflags.ccobjs := !Clflags.ccobjs @ !lib_ccobjs; (* put user's libs last *)
  Clflags.all_ccopts := !lib_ccopts @ !Clflags.all_ccopts;
                                                   (* put user's opts first *)
  Clflags.dllibs := !lib_dllibs @ !Clflags.dllibs; (* put user's DLLs first *)
  if not !Clflags.custom_runtime then
    link_bytecode tolink output_name true
  else if not !Clflags.output_c_object then begin
    let bytecode_name = Filename.temp_file "camlcode" "" in
    let tmp_dir, prim_name =
      if !Clflags.keep_camlprimc_file then
        None, output_name ^ ".camlprim.c"
      else
        let tmp_dir = Misc.mk_temp_dir "caml" "" in
        if not (Sys.is_directory tmp_dir) then
          Misc.fatal_error
            "Failed to create temporary directory for camlprim.c";
        let file = Filename.concat tmp_dir "camlprim.c" in
        Some tmp_dir, file in
    Misc.try_finally
      ~always:(fun () ->
          remove_file bytecode_name;
          if not !Clflags.keep_camlprimc_file then
            (remove_file prim_name;
             Option.iter Misc.remove_dir tmp_dir))
      (fun () ->
         link_bytecode ~final_name:output_name tolink bytecode_name false;
         let poc = open_out prim_name in
         (* note: builds will not be reproducible if the C code contains macros
            such as __FILE__. *)
         output_string poc
{|#ifdef __cplusplus
extern "C" {
#endif

#define CAML_INTERNALS
#define CAML_INTERNALS_NO_PRIM_DECLARATIONS

#include <caml/mlvalues.h>
#include <caml/startup.h>

const enum caml_byte_program_mode caml_byte_program_mode = APPENDED;

|};
         Symtable.output_primitive_table poc;
         emit_runtime_standard_library_default poc;
         output_string poc {|
#ifdef __cplusplus
}
#endif
|};
         close_out poc;
         let exec_name = fix_exec_name output_name in
         if not (build_custom_runtime prim_name exec_name)
         then raise(Error Custom_runtime);
         if not !Clflags.make_runtime then
           append_bytecode bytecode_name exec_name
      )
  end else begin
    let basename = Filename.remove_extension output_name in
    let c_file, stable_name =
      if !Clflags.output_complete_object
         && not (Filename.check_suffix output_name ".c")
      then Filename.temp_file "camlobj" ".c", Some "camlobj.c"
      else begin
        let f = basename ^ ".c" in
        if Sys.file_exists f then raise(Error(File_exists f));
        f, None
      end
    in
    let obj_file =
      if !Clflags.output_complete_object
      then (Filename.chop_extension c_file) ^ Config.ext_obj
      else basename ^ Config.ext_obj
    in
    let temps = ref [] in
    Misc.try_finally
      ~always:(fun () -> List.iter remove_file !temps)
      (fun () ->
         link_bytecode_as_c tolink c_file !Clflags.output_complete_executable;
         if !Clflags.output_complete_executable then begin
           temps := c_file :: !temps;
           if not (build_custom_runtime c_file output_name) then
             raise(Error Custom_runtime)
         end else if not (Filename.check_suffix output_name ".c") then begin
           temps := c_file :: !temps;
           if Ccomp.compile_file ~output:obj_file ?stable_name c_file <> 0 then
             raise(Error Custom_runtime);
           if not (Filename.check_suffix output_name Config.ext_obj) ||
              !Clflags.output_complete_object then begin
             temps := obj_file :: !temps;
             let mode, c_libs =
               if Filename.check_suffix output_name Config.ext_obj
               then Ccomp.Partial, ""
               else Ccomp.MainDll, Config.bytecomp_c_libraries
             in
             if not (
                 let runtime_lib =
                   if not !Clflags.with_runtime
                   then ""
                   else runtime_library_name !Clflags.runtime_variant
                 in
                 Ccomp.call_linker mode output_name
                   ([obj_file] @ List.rev !Clflags.ccobjs @ [runtime_lib])
                   c_libs = 0
               ) then raise (Error Custom_runtime);
           end
         end;
      )
  end

(* Error report *)

open Format_doc
module Style = Misc.Style

let report_error_doc ppf = function
  | File_not_found name ->
      fprintf ppf "Cannot find file %a"
        Location.Doc.quoted_filename name
  | Not_an_object_file name ->
      fprintf ppf "The file %a is not a bytecode object file"
        Location.Doc.quoted_filename name
  | Wrong_object_name name ->
      fprintf ppf "The output file %a has the wrong name. The extension implies\
                  \ an object file but the link step was requested"
        Style.inline_code name
  | Symbol_error(name, err) ->
      fprintf ppf "Error while linking %a:@ %a"
        Location.Doc.quoted_filename name
        Symtable.report_error_doc err
  | Inconsistent_import(intf, file1, file2) ->
      fprintf ppf
        "@[<hov>Files %a@ and %a@ \
                 make inconsistent assumptions over interface %a@]"
        Location.Doc.quoted_filename file1
        Location.Doc.quoted_filename file2
        CU.Name.print_as_inline_code intf
  | Pending_imports (file, intf) ->
      fprintf ppf
        "@[<hov>%a@ leaves the imports of interface %a@ to be checked,@ but \
         its compiled interface@ cannot be found in the load path,@ and %a@ \
         forbids loading it@ from its recorded location@]"
        Location.Doc.quoted_filename file CU.Name.print_as_inline_code intf
        Style.inline_code "-ignore-persistent-deps"
  | Recorded_cmi_not_found (intf, cmi_path) ->
      fprintf ppf
        "@[<hov>The compiled interface for %a@ was recorded at %a@ relative to \
         the manifest files root,@ where it cannot be found@]"
        CU.Name.print_as_inline_code intf Location.Doc.quoted_filename cmi_path
  | Persistent_deps_when_linking ->
      fprintf ppf
        "@[<hov>%a@ cannot be used when linking an executable,@ which has no \
         place to record where its dependencies are@]"
        Style.inline_code "-persistent-deps"
  | Custom_runtime ->
      fprintf ppf "Error while building custom runtime system"
  | File_exists file ->
      fprintf ppf "Cannot overwrite existing file %a"
        Location.Doc.quoted_filename file
  | Cannot_open_dll file ->
      fprintf ppf "Error on dynamically loaded library: %a"
        Location.Doc.filename file
  | Camlheader (msg, header) ->
      fprintf ppf "System error while copying file %a: %a"
        Style.inline_code header
        Style.inline_code msg
  | Link_error e ->
      Linkdeps.report_error_doc ~print_filename:Location.Doc.filename ppf e
  | Needs_custom_runtime obj_name ->
      fprintf ppf "%s links with C code, so cannot be linked with -use-prims \
                   or -use-runtime unless -noautolink is specified" obj_name

let () =
  Location.register_error_of_exn
    (function
      | Error err -> Some (Location.error_of_printer_file report_error_doc err)
      | _ -> None
    )

let report_error = Format_doc.compat report_error_doc

let reset () =
  lib_ccobjs := [];
  lib_ccopts := [];
  lib_dllibs := [];
  clear_crc_interfaces ();
  debug_info := [];
  output_code_string_counter := 0
