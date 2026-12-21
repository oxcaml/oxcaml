(******************************************************************************
 *                                  OxCaml                                    *
 *                                Jane Street                                 *
 * -------------------------------------------------------------------------- *
 *                               MIT License                                  *
 *                                                                            *
 * Copyright (c) 2026 Jane Street Group LLC                                   *
 * opensource-contacts@janestreet.com                                         *
 *                                                                            *
 * Permission is hereby granted, free of charge, to any person obtaining a    *
 * copy of this software and associated documentation files (the "Software"), *
 * to deal in the Software without restriction, including without limitation  *
 * the rights to use, copy, modify, merge, publish, distribute, sublicense,   *
 * and/or sell copies of the Software, and to permit persons to whom the      *
 * Software is furnished to do so, subject to the following conditions:       *
 *                                                                            *
 * The above copyright notice and this permission notice shall be included    *
 * in all copies or substantial portions of the Software.                     *
 *                                                                            *
 * THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR *
 * IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,   *
 * FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL    *
 * THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER *
 * LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING    *
 * FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER        *
 * DEALINGS IN THE SOFTWARE.                                                  *
 ******************************************************************************)

let usage =
  "usage: lean_test extern-coverage -runtime CMI -translator DIR\n\
  \         -library LCNF... -tests LCNF...\n\n\
   Reports which functions of the Lean runtime, whose compiled interface is\n\
   CMI, the test modules can reach. LCNF is a file, or a directory of files.\n\
   The files of -tests are those of the test modules, and the files of\n\
   -library those of the other modules, which are Lean's own.\n\n\
   The functions considered are those that the compiler looks up by a name\n\
   given in a Lean declaration (@[extern \"lean_...\"]). The runtime helpers,\n\
   which the translator calls itself, are not considered. DIR is the\n\
   directory of the sources of the translator, which name them. Each\n\
   function falls into one of four classes:\n\
  \  - called by a declaration of a test module;\n\
  \  - not called directly, but reachable from a declaration of a test module\n\
  \    through the code of Lean's library;\n\
  \  - declared by one of the modules, but unreachable from the test modules;\n\
  \  - declared by none of the modules.\n\
   The last three classes are listed by area. Reachability is computed on the\n\
   static call graph, so a reachable function need not be called by any\n\
   test. A declaration is identified by its unit and its name. A declaration\n\
   imported by a unit is traced to the unit named in the LCNF file of the\n\
   importing unit."

module String_set = Set.Make (String)

(* The runtime helpers, which the translator calls itself rather than through a
   Lean declaration: the names in its calls of [runtime_helper_call]. A call is
   found if the name is on the same line. *)
let helpers dir =
  let call = Str.regexp {|runtime_helper_call t "\([a-z0-9_]*\)"|} in
  Sys.readdir dir |> Array.to_list
  |> List.filter (fun file -> Filename.check_suffix file ".ml")
  |> List.concat_map (fun file ->
      In_channel.with_open_text (Filename.concat dir file)
        In_channel.input_lines)
  |> List.filter_map (fun line ->
      match Str.search_forward call line 0 with
      | (_ : int) -> Some (Str.matched_group 1 line)
      | exception Not_found -> None)

(* A declaration, known by its unit and its name as written in the LCNF file. *)
type declaration =
  { (* The names that the code refers to. They are declarations of the same
       unit. *)
    references : string list;
    (* The C name, if the declaration is external. *)
    c_name : string option;
    (* The unit that defines the declaration, if it is imported. *)
    imported_from : string option
  }

(* The names of the declarations that the code applies, added to [names]. *)
let rec applied names (code : Lcnf.code) =
  match code with
  | Let (_, value, rest) ->
    let names =
      match value with
      | Fap (name, _) | Pap (name, _) -> Lcnf.Name.encoded name :: names
      | Lit _ | Erased_value | Ap _ | Mk _ | Plain_object _ | Oproj _ | Uproj _
      | Sproj _ | Box _ | Unbox _ ->
        names
    in
    applied names rest
  | Jp (_, _, body, rest) -> applied (applied names body) rest
  | Cases (_, _, alternatives) ->
    List.fold_left
      (fun names (alternative : Lcnf.alt) ->
        match alternative with
        | Alt (_, code) | Default code -> applied names code)
      names alternatives
  | Uset (_, _, _, rest) | Sset (_, _, _, rest) -> applied names rest
  | Jmp _ | Ret _ | Unreach -> names

let declaration (decl : Lcnf.decl) =
  let none = { references = []; c_name = None; imported_from = None } in
  match decl.body with
  | Code code | Once code -> { none with references = applied [] code }
  | Init initialiser ->
    { none with references = [Lcnf.Name.encoded initialiser] }
  | Extern { c_name; lean_library = _ } -> { none with c_name = Some c_name }
  | Import unit -> { none with imported_from = Some unit }
  | Extern_unsupported _ -> none

(* The areas of the runtime, each with a test of the name of a function. A
   function belongs to the first area that accepts its name. *)
let areas =
  (* Whether a name starts with a match of one of the regular expressions. *)
  let starting alternatives =
    let regexp = Str.regexp (String.concat {|\||} alternatives) in
    fun name -> Str.string_match regexp name 0
  in
  let ending suffix name = String.ends_with ~suffix name in
  let either accepts accepts' name = accepts name || accepts' name in
  [ ( "Scalar arrays",
      starting
        [ {|lean_\(byte_array\|float_array\|sarray\)_|};
          {|lean_\(mk_empty\|copy\)_\(byte\|float\)_array|} ] );
    ( "Fixed-width integers",
      starting [{|lean_\(u?int\(8\|16\|32\|64\)\|[ui]size\|bool\)_|}] );
    ( "Floats",
      either (starting [{|lean_float\(32\)?_|}]) (fun name ->
          not (String.starts_with ~prefix:"lean_" name)) );
    ( "Nat and Int",
      either
        (starting [{|lean_\(nat\|int\|big\)_|}; "lean_decode_"])
        (ending "_to_nat") );
    ( "Strings",
      either
        (starting [{|lean_\(string\|substring\|slice\|char\)_|}])
        (ending "_string") );
    ( "Arrays",
      starting
        [ "lean_array_";
          "lean_mk_array";
          "lean_mk_empty_array";
          "lean_copy_array" ] );
    ( "Tasks",
      starting
        [ "lean_task_";
          "lean_io_promise_";
          "lean_io_[a-zA-Z0-9_]*task";
          "lean_io_cancel";
          "lean_io_check_canceled";
          "lean_io_wait";
          "lean_init_task";
          "lean_finalize_task";
          "lean_io_get_num_heartbeats";
          "lean_io_[a-zA-Z0-9_]*heartbeats" ] );
    ( "Processes",
      starting
        [ "lean_io_process_";
          "lean_io_exit";
          "lean_io_getenv";
          "lean_io_app_path" ] );
    ( "Files and streams",
      starting
        [ "lean_io_prim_";
          "lean_get_std";
          "lean_io_get_std";
          "lean_io_set_std";
          "lean_chmod";
          "lean_io_read_dir";
          "lean_io_remove";
          "lean_io_rename";
          "lean_io_metadata";
          "lean_io_symlink";
          "lean_io_hard_link";
          "lean_io_realpath";
          "lean_io_create";
          "lean_io_current_dir" ] );
    "Other IO", starting ["lean_io_"; "lean_st_"; "lean_dbg_"];
    ( "Expressions, levels and names",
      starting [{|lean_\(expr\|level\|name\)_|}; "lean_instantiate"] );
    ("Other", fun (_ : string) -> true) ]

let area name = fst (List.find (fun (_, accepts) -> accepts name) areas)

(* Prints the names by area, on lines of at most 76 characters. *)
let print_by_area title names =
  Printf.printf "\n%s (%d):\n" title (List.length names);
  List.iter
    (fun (title, _) ->
      match List.filter (fun name -> String.equal (area name) title) names with
      | [] -> ()
      | names ->
        Printf.printf "  %s (%d):\n" title (List.length names);
        let line =
          List.fold_left
            (fun line name ->
              let line =
                if String.length line + String.length name > 72
                then (
                  Printf.printf "   %s\n" line;
                  "")
                else line
              in
              line ^ " " ^ name)
            "" names
        in
        Printf.printf "   %s\n" line)
    areas

let run arguments =
  let runtime = ref None in
  let translator = ref None in
  let library = ref [] in
  let tests = ref [] in
  let rec options files = function
    | "-runtime" :: file :: rest ->
      runtime := Some file;
      options files rest
    | "-translator" :: dir :: rest ->
      translator := Some dir;
      options files rest
    | "-library" :: rest -> options library rest
    | "-tests" :: rest -> options tests rest
    | file :: rest ->
      files := file :: !files;
      options files rest
    | [] -> ()
  in
  let unexpected = ref [] in
  options unexpected arguments;
  (match !unexpected with [] -> () | _ :: _ -> Inputs.fail "%s" usage);
  let required option = Inputs.required ~usage !option in
  let runtime = Runtime_interface.read (required runtime) in
  let helpers = helpers (required translator) in
  let tests = Inputs.lcnf_files (List.rev !tests) in
  let library = Inputs.lcnf_files (List.rev !library) in
  if List.is_empty tests then Inputs.fail "%s" usage;
  let functions =
    List.filter
      (fun name -> not (List.mem name helpers))
      (Runtime_interface.functions_for_lean runtime)
  in
  let declarations = Hashtbl.create 100_000 in
  let read file =
    let unit = Inputs.unit_name file in
    List.map
      (fun (decl : Lcnf.decl) ->
        let name = Lcnf.Name.encoded decl.name in
        Hashtbl.replace declarations (unit, name) (declaration decl);
        unit, name)
      (Inputs.read_unit file).decls
  in
  let of_tests = List.concat_map read tests in
  List.iter (fun file -> ignore (read file : (string * string) list)) library;
  let find key = Hashtbl.find_opt declarations key in
  let c_name key = Option.bind (find key) (fun decl -> decl.c_name) in
  (* The declarations that the code of a declaration refers to. *)
  let referred ((unit, _) as key) =
    match find key with
    | None -> []
    | Some decl ->
      List.map
        (fun name ->
          match Option.bind (find (unit, name)) (fun d -> d.imported_from) with
          | Some defining_unit -> defining_unit, name
          | None -> unit, name)
        decl.references
  in
  let c_names keys = String_set.of_list (List.filter_map c_name keys) in
  let direct = c_names (List.concat_map referred of_tests) in
  let seen = Hashtbl.create 100_000 in
  let rec reach = function
    | [] -> ()
    | key :: rest ->
      if Hashtbl.mem seen key
      then reach rest
      else (
        Hashtbl.add seen key ();
        reach (referred key @ rest))
  in
  reach of_tests;
  let reached = c_names (List.of_seq (Hashtbl.to_seq_keys seen)) in
  let declared = c_names (List.of_seq (Hashtbl.to_seq_keys declarations)) in
  let called, others =
    List.partition (fun name -> String_set.mem name direct) functions
  in
  let indirect, others =
    List.partition (fun name -> String_set.mem name reached) others
  in
  let unreached, undeclared =
    List.partition (fun name -> String_set.mem name declared) others
  in
  Printf.printf "Test modules: %d\n" (List.length tests);
  Printf.printf "Functions of the runtime that Lean code can name: %d\n"
    (List.length functions);
  Printf.printf "  called from a test module:            %4d\n"
    (List.length called);
  Printf.printf "  reached only through Lean's library:  %4d\n"
    (List.length indirect);
  Printf.printf "  declared, and not reached:            %4d\n"
    (List.length unreached);
  Printf.printf "  declared by no module:                %4d\n"
    (List.length undeclared);
  print_by_area "Reached only through Lean's library" indirect;
  print_by_area "Declared, and not reached" unreached;
  print_by_area "Declared by no module" undeclared
