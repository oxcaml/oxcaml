(******************************************************************************
 *                                  OxCaml                                    *
 *                        Jacob Van Buren, Jane Street                        *
 * -------------------------------------------------------------------------- *
 *                               MIT License                                  *
 *                                                                            *
 * Copyright (c) 2025 Jane Street Group LLC                                   *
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

type t =
  { address_sanitizer : bool;
    frame_pointers : bool;
    poll_insertion : bool;
    stack_checks : bool
  }

let flags_variant () =
  { address_sanitizer = !Clflags.address_sanitizer;
    frame_pointers = !Clflags.frame_pointers;
    poll_insertion = !Clflags.poll_insertion;
    stack_checks = !Clflags.stack_checks
  }

(* The base variant: what every installation compiles for when no flag
   and no OCAMLPARAM setting selects another, and what its library root
   holds.  It is not configurable; see the default values of the axis
   flags in [Clflags], which this must agree with. *)
let base =
  { address_sanitizer = false;
    frame_pointers = false;
    poll_insertion = false;
    stack_checks = false
  }

(* The axes describe native code generation only.  A JSIR compilation
   (-target js_of_ocaml or wasm_of_ocaml) emits no native code, and the
   JSIR libraries are installed once, in the library root, so such a
   compilation always counts as the base variant whatever the axis flags
   say: its artifacts carry the fingerprint of base and its library root is
   never remapped. *)
let current () =
  if Clflags.target_is_jsir () then base else flags_variant ()

let equal t1 t2 =
  Bool.equal t1.address_sanitizer t2.address_sanitizer
  && Bool.equal t1.frame_pointers t2.frame_pointers
  && Bool.equal t1.poll_insertion t2.poll_insertion
  && Bool.equal t1.stack_checks t2.stack_checks

let is_base t = equal t base

let apply t =
  Clflags.address_sanitizer := t.address_sanitizer;
  Clflags.frame_pointers := t.frame_pointers;
  Clflags.poll_insertion := t.poll_insertion;
  Clflags.stack_checks := t.stack_checks

(* Naming goes through the dependency-free [Codegen_variant_name] token
   scheme; a new axis extends [name]/[of_name] alongside [t]. *)
let name t =
  Codegen_variant_name.of_tokens
    ((if t.address_sanitizer
     then [Codegen_variant_name.Address_sanitizer]
     else [])
    @ (if t.frame_pointers then [Codegen_variant_name.Frame_pointers] else [])
    @ (if t.poll_insertion then [Codegen_variant_name.Poll_insertion] else [])
    @ if t.stack_checks then [Codegen_variant_name.Stack_checks] else [])

let of_name n =
  { address_sanitizer = Codegen_variant_name.(mem Address_sanitizer n);
    frame_pointers = Codegen_variant_name.(mem Frame_pointers n);
    poll_insertion = Codegen_variant_name.(mem Poll_insertion n);
    stack_checks = Codegen_variant_name.(mem Stack_checks n)
  }

let to_string t = Codegen_variant_name.to_string (name t)

let of_string s = Option.map of_name (Codegen_variant_name.of_string s)

let runtime_archive_suffix t =
  Codegen_variant_name.runtime_archive_suffix (name t)

let runtime_guard_symbol t = Codegen_variant_name.runtime_guard_symbol (name t)

let poll_insertion_guard_symbol t =
  Codegen_variant_name.poll_insertion_guard_symbol (name t)

(* The target checks mirror the cases of configure.ac that decide which
   variants can be built: frame pointers need the amd64 backend, and
   AddressSanitizer is Clang-only (the runtime's report wrappers rely on
   Clang-only attributes, see runtime/memory.c).  Stack checks can be on
   or off wherever native code is generated, which is on amd64 and arm64.
   (The C runtime of every other architecture is built with stack checks,
   whatever the variant: that is a setting of that runtime, see
   configure.ac, and there is no backend to generate code for it.) *)
let check_supported t =
  let frame_pointers_supported =
    match Config.architecture, Config.system with
    | "amd64", ("linux" | "macosx") -> true
    | _, _ -> false
  in
  if t.frame_pointers && not frame_pointers_supported
  then
    Error
      "Frame pointers are not supported on this platform; remove \
       -frame-pointers (or frame-pointers=1 in OCAMLPARAM)"
  else if t.stack_checks && t.address_sanitizer
  then
    Error
      "Stack checks together with AddressSanitizer is an untested \
       combination; disable one of them (-no-stack-checks or -no-asan, or \
       stack-checks=0 / asan=0 in OCAMLPARAM)"
  else if not t.address_sanitizer
  then Ok ()
  else if not t.frame_pointers
  then
    Error
      "AddressSanitizer requires frame pointers; add -frame-pointers (or \
       frame-pointers=1 in OCAMLPARAM) or disable AddressSanitizer with \
       -no-asan (or asan=0 in OCAMLPARAM)"
  else if Config.tsan
  then
    Error
      "AddressSanitizer cannot be combined with ThreadSanitizer (the C \
       compiler rejects -fsanitize=address together with \
       -fsanitize=thread, and this compiler was configured with \
       --enable-tsan); remove -asan (or asan=1 in OCAMLPARAM)"
  else
    match Config.architecture, Config.system, Config.c_compiler_is_clang with
    | "amd64", "linux", true -> Ok ()
    | "amd64", "linux", false ->
      Error
        "AddressSanitizer requires a compiler configured with Clang as the \
         C compiler; remove -asan (or asan=1 in OCAMLPARAM)"
    | _, _, _ ->
      Error
        "AddressSanitizer is not supported on this platform; remove -asan \
         (or asan=1 in OCAMLPARAM)"

(* 4096 is the smallest page size of any supported target; the runtime
   asserts [page_size >= Stack_guard_stride] when allocating a guard-paged
   stack (see Stack_guard_stride in runtime/caml/config.h, which must agree
   with this value, and the assertion in runtime/fiber.c). *)
let stack_guard_stride () = if !Clflags.stack_checks then 0 else 4096

type fingerprint = (string * string) list

let fingerprint t =
  [ "frame_pointers", string_of_bool t.frame_pointers;
    "stack_checks", string_of_bool t.stack_checks;
    "address_sanitizer", string_of_bool t.address_sanitizer;
    "poll_insertion", string_of_bool t.poll_insertion ]

let current_fingerprint () = fingerprint (current ())

let equal_fingerprint f1 f2 =
  let sort f = List.sort (fun (n1, _) (n2, _) -> String.compare n1 n2) f in
  List.equal
    (fun (n1, v1) (n2, v2) -> String.equal n1 n2 && String.equal v1 v2)
    (sort f1) (sort f2)

let string_of_fingerprint f =
  String.concat ", " (List.map (fun (n, v) -> n ^ "=" ^ v) f)

let variants_directory = "variants"

let variant_root t =
  Filename.concat
    (Filename.concat Config.standard_library variants_directory)
    (to_string t)

let directory_exists dir = try Sys.is_directory dir with Sys_error _ -> false

let selected_tree () =
  let t = current () in
  if is_base t
  then Some Config.standard_library
  else
    let root = variant_root t in
    if directory_exists root then Some root else None

let effective_standard_library () =
  match selected_tree () with
  | Some root -> root
  | None ->
    (* The library root may itself serve the requested variant (the in-tree
       build compiles with -frame-pointers against an fp stdlib via
       OCAMLLIB, and users may point OCAMLLIB at a custom-built variant
       tree); genuinely wrong roots are caught by the artifact-fingerprint
       check at the first .cmx import, which appends [missing_root_hint],
       and by the runtime-archive lookup at link. *)
    Config.standard_library

let missing_root_hint () =
  match selected_tree () with
  | Some _ -> None
  | None ->
    Some
      (Printf.sprintf "note: %s does not contain codegen variant '%s'"
         Config.standard_library
         (to_string (current ())))

let is_plus_directory s = String.length s > 0 && s.[0] = '+'

(* Variant trees only exist on systems whose directory separator is '/'.
   Empty components (repeated and trailing separators) and "." components
   do not count. *)
let path_components path =
  List.filter
    (fun component ->
      not
        (String.equal component ""
        || String.equal component Filename.current_dir_name))
    (String.split_on_char '/' path)

let rec strip_prefix ~prefix components =
  match prefix, components with
  | [], rest -> Some rest
  | p :: prefix, c :: components when String.equal p c ->
    strip_prefix ~prefix components
  | _ :: _, _ -> None

(* The components that a path inside the library root starts with: the
   root's own for an absolute path and, for a relative one, those that lead
   from the current directory down to the root.  Paths are compared by
   their components.  Symbolic links are not resolved, and ".." is a
   component like another: a path that goes through one is not recognized
   as inside the directory that it comes back to.  So a relative path is
   looked at only when the root is below the current directory, and a root
   that is named by a relative path only when that path leads down from
   the current directory.  From a current directory inside the root, which
   is searched as it is, what is named relatively is left alone like it;
   so it is when the current directory cannot be read (it was removed,
   say).  That directory is read at most once: for a root that is named
   relatively, or else at the first relative path. *)
let root_prefixes library_root =
  let current_directory () =
    match Sys.getcwd () with
    | cwd -> Some (path_components cwd)
    | exception Sys_error _ -> None
  in
  let leads_down = function
    | [] -> false
    | _ :: _ as components ->
      not (List.mem Filename.parent_dir_name components)
  in
  let root = path_components library_root in
  if not (Filename.is_relative library_root)
  then
    let below =
      lazy
        (Option.bind (current_directory ()) (fun cwd ->
             match strip_prefix ~prefix:cwd root with
             | Some below when leads_down below -> Some below
             | Some _ | None -> None))
    in
    Some (root, below)
  else if leads_down root
  then
    Option.map
      (fun cwd -> cwd @ root, Lazy.from_val (Some root))
      (current_directory ())
  else None

let selected_root_mapping () =
  let library_root = Config.standard_library in
  let root = effective_standard_library () in
  match
    if String.equal root library_root then None else root_prefixes library_root
  with
  | None -> Fun.id
  | Some (absolute, relative) -> (
    fun path ->
      let prefix =
        if Filename.is_relative path then Lazy.force relative else Some absolute
      in
      match
        Option.bind prefix (fun prefix ->
            strip_prefix ~prefix (path_components path))
      with
      | None -> path
      | Some rest ->
        (* A path that already names a variant's tree was chosen as such,
           and a ".." component could leave the root again. *)
        let names_variant_tree =
          match rest with
          | first :: _ -> String.equal first variants_directory
          | [] -> false
        in
        if names_variant_tree || List.mem Filename.parent_dir_name rest
        then path
        else
          let counterpart = List.fold_left Filename.concat root rest in
          (* A directory is replaced by a directory only, and a file that is
             not one by such a file only: what reads the path would fail on
             the other kind. A path that names nothing is replaced by
             either. *)
          if Sys.file_exists counterpart
             && ((not (Sys.file_exists path))
                || Bool.equal (directory_exists path)
                     (directory_exists counterpart))
          then counterpart
          else path)

let in_selected_root path = selected_root_mapping () path

let expand_directory s =
  if is_plus_directory s
  then Misc.expand_directory (effective_standard_library ()) s
  else in_selected_root s

(* [Clflags] computes the -I flag for the standard library but cannot depend
   on this module (this module reads the axis flags of [Clflags]). *)
let () = Clflags.effective_standard_library := effective_standard_library
