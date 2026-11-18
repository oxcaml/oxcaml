(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*             Xavier Leroy, projet Gallium, INRIA Rocquencourt           *)
(*                                                                        *)
(*   Copyright 2006 Institut National de Recherche en Informatique et     *)
(*     en Automatique.                                                    *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

open! Int_replace_polymorphic_compare
open Lexing
open Location

module ZA = Zero_alloc_utils

module Scoped_location = struct
  type scope_item =
    | Sc_anonymous_function
    | Sc_value_definition
    | Sc_module_definition
    | Sc_class_definition
    | Sc_method_definition
    | Sc_partial_or_eta_wrapper
    | Sc_lazy
    | Sc_compiler_generated

  let equal_scope_item si1 si2 =
    match si1, si2 with
    | Sc_anonymous_function, Sc_anonymous_function
    | Sc_value_definition, Sc_value_definition
    | Sc_module_definition, Sc_module_definition
    | Sc_class_definition, Sc_class_definition
    | Sc_method_definition, Sc_method_definition
    | Sc_partial_or_eta_wrapper, Sc_partial_or_eta_wrapper
    | Sc_lazy, Sc_lazy
    | Sc_compiler_generated, Sc_compiler_generated -> true
    | (Sc_anonymous_function | Sc_value_definition | Sc_module_definition
      | Sc_class_definition | Sc_method_definition | Sc_partial_or_eta_wrapper
      | Sc_lazy | Sc_compiler_generated), _ -> false

  type anonymous_counters =
    { next_function : int ref;
      next_module : int ref;
      next_lazy : int ref;
    }

  type scopes =
    | Empty
    | Cons of {item: scope_item; str: string; str_fun: string; name : string; prev: scopes;
               assume_zero_alloc: ZA.Assume_info.t;
               mangling_item:
                 Compilation_unit.t Structured_mangling.path_item option;
               anonymous_counters: anonymous_counters;
               (* The numbers of anonymous functions, modules and lazy
                  expressions entered so far directly under this scope, which
                  are the ordinals the next ones receive in their
                  [mangling_item]. Counting each kind separately keeps the
                  ordinals of one kind stable when an item of another kind is
                  added. Shared by the copies of the scope that
                  [update_assume_zero_alloc] makes. *)
              }

  let str = function
    | Empty -> ""
    | Cons r -> r.str

  let str_fun = function
    | Empty -> "(fun)"
    | Cons r -> r.str_fun

  let no_anonymous_items () =
    { next_function = ref 0; next_module = ref 0; next_lazy = ref 0 }

  let cons scopes item str name mangling_item ~assume_zero_alloc =
    Cons {item; str; str_fun = str ^ ".(fun)"; name; prev = scopes;
          assume_zero_alloc; mangling_item;
          anonymous_counters = no_anonymous_items ()}

  (* Allocates the ordinal of the next anonymous item of the kind selected by
     [counter] directly under [scopes]. *)
  let next_anonymous scopes counter =
    match scopes with
    | Empty ->
      (* There is no enclosing scope to count in. The stamps appended to the
         mangling path keep such symbols unique nonetheless. *)
      0
    | Cons { anonymous_counters; _ } ->
      let counter = counter anonymous_counters in
      let n = !counter in
      incr counter;
      n

  let empty_scopes = Empty

  let add_parens_if_symbolic = function
    | "" -> ""
    | s ->
       match s.[0] with
       | 'a'..'z' | 'A'..'Z' | '_' | '0'..'9' -> s
       | _ -> "(" ^ s ^ ")"

  let dot ?(sep = ".") ?no_parens scopes s =
    let s =
      match no_parens with
      | None -> add_parens_if_symbolic s
      | Some () -> s
    in
    match scopes with
    | Empty -> s
    | Cons {str; _} -> str ^ sep ^ s

  let enter_anonymous_function ~scopes ~assume_zero_alloc =
    let str = str_fun scopes in
    let mangling_item : _ Structured_mangling.path_item option =
      Some
        (Anonymous_function (next_anonymous scopes (fun c -> c.next_function)))
    in
    Cons {item = Sc_anonymous_function; str; str_fun = str; name = ""; prev = scopes;
          assume_zero_alloc; mangling_item;
          anonymous_counters = no_anonymous_items () }

  let enter_anonymous_module ~scopes =
    let str = str scopes in
    let mangling_item : _ Structured_mangling.path_item option =
      Some (Anonymous_module (next_anonymous scopes (fun c -> c.next_module)))
    in
    Cons {item = Sc_module_definition; str; str_fun = str ^ ".(fun)"; name = "";
          prev = scopes; assume_zero_alloc = ZA.Assume_info.none;
          mangling_item; anonymous_counters = no_anonymous_items () }

  let enter_value_definition ~scopes ~assume_zero_alloc id =
    cons scopes Sc_value_definition (dot scopes (Ident.name id)) (Ident.name id)
      (Some (Function (Ident.name id)))
      ~assume_zero_alloc

  let enter_compilation_unit ~scopes cu =
    let name = Compilation_unit.name_as_string cu in
    cons scopes Sc_module_definition (dot scopes name) name
      (Some (Compilation_unit cu))
      ~assume_zero_alloc:ZA.Assume_info.none

  let enter_module_definition ~scopes id =
    let name = Ident.name id in
    cons scopes Sc_module_definition (dot scopes name) name (Some (Module name))
      ~assume_zero_alloc:ZA.Assume_info.none

  let enter_class_definition ~scopes id =
    let name = Ident.name id in
    cons scopes Sc_class_definition (dot scopes name) name (Some (Class name))
      ~assume_zero_alloc:ZA.Assume_info.none

  let enter_method_definition ~scopes (s : Asttypes.label) =
    let str =
      match scopes with
      | Cons {item = Sc_class_definition; _} -> dot ~sep:"#" scopes s
      | _ -> dot scopes s
    in
    (* Translclass binds the method's function as [method_<name>]; the
       mangling item matches, so the binder's name identifies the function. *)
    cons scopes Sc_method_definition str s
      ~assume_zero_alloc:ZA.Assume_info.none
      (Some (Function ("method_" ^ s)))

  let enter_lazy ~scopes =
    cons scopes Sc_lazy (str scopes) "" ~assume_zero_alloc:ZA.Assume_info.none
      (Some (Lazy (next_anonymous scopes (fun c -> c.next_lazy))))

  (* The wrapper closures of partial applications and of eta-expansions share
     a scope item; only the former get a mangling item. *)
  let enter_wrapper ?(assume_zero_alloc = ZA.Assume_info.none) ~scopes ~str
      mangling_item =
    cons scopes Sc_partial_or_eta_wrapper str "" ~assume_zero_alloc
      mangling_item

  let partial_str scopes = dot ~no_parens:() scopes "(partial)"

  (* The closure created by a partial application compiled by the frontend.
     [callee] is the mangling path of the function being applied, empty when
     it is unknown. *)
  let enter_partial_application ~scopes ~callee =
    enter_wrapper ~scopes ~str:(partial_str scopes) (Some (Partial callee))

  (* The eta-expansion of a primitive used as a first-class value. This is not
     a partial application, so it gets no mangling item: the wrapper is the
     value the enclosing binding defines. *)
  let enter_eta_wrapper ~scopes =
    enter_wrapper ~scopes ~str:(partial_str scopes) None

  (* The closure created by a partial application compiled by the middle end,
     whose scopes are those of the application site. [str], which names
     functions in DWARF and assembly output, is left as it is, except that a
     wrapper without any enclosing scope is named like the frontend's. The
     site's zero_alloc assumption is kept too: the zero_alloc checker consults
     the wrapper's debug info for the allocation of its closure, so a
     [[@zero_alloc assume]] on the application still covers it. *)
  let add_partial_application_item ~scopes callee =
    let str, assume_zero_alloc =
      match scopes with
      | Empty -> partial_str scopes, ZA.Assume_info.none
      | Cons { str; assume_zero_alloc; _ } -> str, assume_zero_alloc
    in
    enter_wrapper ~scopes ~str ~assume_zero_alloc (Some (Partial callee))

  let update_assume_zero_alloc ~scopes ~assume_zero_alloc =
    match scopes with
    | Empty -> Empty
    | Cons r ->
      if ZA.Assume_info.equal r.assume_zero_alloc assume_zero_alloc
      then scopes
      else
        let assume_zero_alloc =
          ZA.Assume_info.meet r.assume_zero_alloc assume_zero_alloc
        in
        Cons { r with assume_zero_alloc }

  let get_assume_zero_alloc ~scopes =
    match scopes with
    | Empty -> ZA.Assume_info.none
    | Cons { assume_zero_alloc; _ } -> assume_zero_alloc

  (* A function the compiler derives from the function defined by [scopes]:
     see [Structured_mangling.marker_payload]. The string form, which names
     functions in DWARF and assembly output, is left as it is, and so is the
     zero_alloc assumption, which the derived function's body inherits. Its
     own scope item tells consumers such as FDO that the function is not
     anonymous: it stands for the function it derives from. *)
  let enter_compiler_generated ~scopes marker =
    cons scopes Sc_compiler_generated (str scopes) ""
      ~assume_zero_alloc:(get_assume_zero_alloc ~scopes)
      (Some (Function (Structured_mangling.marker_payload marker)))

  let string_of_scopes ~include_zero_alloc = function
    | Empty -> "<unknown>"
    | Cons {str; assume_zero_alloc; _} ->
      if include_zero_alloc then
        str^(ZA.Assume_info.to_string assume_zero_alloc)
      else
        str

  let string_of_scopes ~include_zero_alloc =
    let module StringSet = Set.Make (String) in
    let repr = ref StringSet.empty in
    fun scopes ->
      let res = string_of_scopes scopes ~include_zero_alloc in
      match StringSet.find_opt res !repr with
      | Some x -> x
      | None ->
        repr := StringSet.add res !repr;
        res

  let rec outermost_scope scopes =
    match scopes with
    | Empty -> None
    | Cons { prev = Empty; _ } -> Some scopes
    | Cons { prev } -> outermost_scope prev

  let enclosing_module_scopes scopes =
    let rec loop = function
      | Empty -> Empty
      | Cons { item = Sc_module_definition; _ } as scopes -> scopes
      | Cons { prev; _ } -> loop prev
    in
    loop scopes

  let compilation_unit scopes =
    match outermost_scope scopes with
    | None -> None
    | Some scopes ->
      (* CR mshinwell: this won't work with -pack, but it isn't clear how
         to fix it easily, and we're not using packs anyway these days. *)
      match scopes with
      | Cons { item = Sc_module_definition; str; _ } ->
        Some (Compilation_unit.of_string str)
      | _ -> None

  type t =
    | Loc_unknown
    | Loc_known of
        { loc : Location.t;
          scopes : scopes; }

  let of_location ~scopes loc =
    if Location.is_none loc then
      Loc_unknown
    else
      Loc_known { loc; scopes }

  let to_location = function
    | Loc_unknown -> Location.none
    | Loc_known { loc; _ } -> loc

  let string_of_scoped_location ~include_zero_alloc = function
    | Loc_unknown -> "??"
    | Loc_known { loc = _; scopes } -> string_of_scopes ~include_zero_alloc scopes

  let map_scopes f t =
    match t with
    | Loc_unknown -> Loc_unknown
    | Loc_known { loc; scopes } -> Loc_known { loc; scopes = f scopes }
end

type item = {
  dinfo_file: string;
  dinfo_line: int;
  dinfo_char_start: int;
  dinfo_char_end: int;
  dinfo_start_bol: int;
  dinfo_end_bol: int;
  dinfo_end_line: int;
  dinfo_scopes: Scoped_location.scopes;
  dinfo_uid: string option;
  dinfo_function_symbol: string option;
  dinfo_dir: string option;
}

let item_with_uid_and_function_symbol item ~dinfo_uid ~dinfo_function_symbol =
  { item with dinfo_uid; dinfo_function_symbol }

module Dbg = struct
 type t = item list

  let[@inline always] compare_aux dbg1 dbg2 =
    let rec loop ds1 ds2 =
      match ds1, ds2 with
      | [], [] -> 0
      | _ :: _, [] -> 1
      | [], _ :: _ -> -1
      | d1 :: ds1, d2 :: ds2 ->
       (* The record patterns below list every field explicitly, making it
          clear which fields participate in the comparison.  The
          [dinfo_scopes] and [dinfo_function_symbol] fields are deliberately
          not compared. *)
       let { dinfo_file = dinfo_file1;
                            dinfo_line = dinfo_line1;
                            dinfo_char_start = dinfo_char_start1;
                            dinfo_char_end = dinfo_char_end1;
                            dinfo_start_bol = dinfo_start_bol1;
                            dinfo_end_bol = dinfo_end_bol1;
                            dinfo_end_line = dinfo_end_line1;
                            dinfo_scopes = _;
                            dinfo_uid = dinfo_uid1;
                            dinfo_function_symbol = _;
                            dinfo_dir = dinfo_dir1 } = d1
       in
       let { dinfo_file = dinfo_file2;
                            dinfo_line = dinfo_line2;
                            dinfo_char_start = dinfo_char_start2;
                            dinfo_char_end = dinfo_char_end2;
                            dinfo_start_bol = dinfo_start_bol2;
                            dinfo_end_bol = dinfo_end_bol2;
                            dinfo_end_line = dinfo_end_line2;
                            dinfo_scopes = _;
                            dinfo_uid = dinfo_uid2;
                            dinfo_function_symbol = _;
                            dinfo_dir = dinfo_dir2 } = d2
       in
       let c = String.compare dinfo_file1 dinfo_file2 in
       if c <> 0 then c else
       let c = Int.compare dinfo_line1 dinfo_line2 in
       if c <> 0 then c else
       let c = Int.compare dinfo_char_end1 dinfo_char_end2 in
       if c <> 0 then c else
       let c = Int.compare dinfo_char_start1 dinfo_char_start2 in
       if c <> 0 then c else
       let c = Int.compare dinfo_start_bol1 dinfo_start_bol2 in
       if c <> 0 then c else
       let c = Int.compare dinfo_end_bol1 dinfo_end_bol2 in
       if c <> 0 then c else
       let c = Int.compare dinfo_end_line1 dinfo_end_line2 in
       if c <> 0 then c else
       let c = Option.compare String.compare dinfo_dir1 dinfo_dir2 in
       if c <> 0 then c else
       let c = Option.compare String.compare dinfo_uid1 dinfo_uid2 in
       if c <> 0 then c else
       loop ds1 ds2
    in
    loop dbg1 dbg2

  (* CR-someday afrisch: FWIW, the current compare function does not seem very
     good, since it reverses the two lists. I don't know how long the lists are,
     nor if the specific currently implemented ordering is useful in other
     contexts, but if one wants to use Map, a more efficient comparison should
     be considered. *)
  let compare dbg1 dbg2 = compare_aux (List.rev dbg1) (List.rev dbg2)

  (* Outermost inlined location first. *)
  let compare_outer_first dbg1 dbg2 = compare_aux dbg1 dbg2

  let is_none dbg =
    match dbg with
    | [] -> true
    | _ :: _ -> false

  let hash dbg =
    List.fold_left (fun hash item -> Hashtbl.hash (hash, item)) 0 dbg

  let to_string dbg =
    match dbg with
    | [] -> ""
    | ds ->
      let items =
        List.map
          (fun d ->
             Printf.sprintf "%s:%d,%d-%d"
               d.dinfo_file d.dinfo_line d.dinfo_char_start d.dinfo_char_end)
          ds
      in
      "{" ^ String.concat ";" items ^ "}"

  let to_list t = t

  let length t = List.length t

end

type t = { dbg : Dbg.t; assume_zero_alloc : ZA.Assume_info.t }

let none = { dbg = []; assume_zero_alloc = ZA.Assume_info.none }

let of_items items = { dbg = items; assume_zero_alloc = ZA.Assume_info.none }

let mapi_items { dbg; assume_zero_alloc } ~f =
  { dbg = List.mapi f dbg;
    assume_zero_alloc
  }

let to_items t = t.dbg

let to_string { dbg; assume_zero_alloc; } =
  let s = Dbg.to_string dbg in
  let a = ZA.Assume_info.to_string assume_zero_alloc in
  s^a

let item_from_location ~scopes loc =
  let valid_endpos =
    String.equal loc.loc_end.pos_fname loc.loc_start.pos_fname in
  { dinfo_file = loc.loc_start.pos_fname;
    dinfo_line = loc.loc_start.pos_lnum;
    dinfo_char_start = loc.loc_start.pos_cnum - loc.loc_start.pos_bol;
    dinfo_char_end =
      if valid_endpos
      then loc.loc_end.pos_cnum - loc.loc_start.pos_bol
      else loc.loc_start.pos_cnum - loc.loc_start.pos_bol;
    dinfo_start_bol = loc.loc_start.pos_bol;
    dinfo_end_bol =
      if valid_endpos then loc.loc_end.pos_bol
      else loc.loc_start.pos_bol;
    dinfo_end_line =
      if valid_endpos then loc.loc_end.pos_lnum
      else loc.loc_start.pos_lnum;
    dinfo_scopes = scopes;
    dinfo_uid = None;
    dinfo_function_symbol = None;
    dinfo_dir = !Clflags.directory;
  }

let from_location = function
  | Scoped_location.Loc_unknown ->
    { dbg = []; assume_zero_alloc = ZA.Assume_info.none; }
  | Scoped_location.Loc_known {scopes; loc} ->
    assert (not (Location.is_none loc));
    let assume_zero_alloc = Scoped_location.get_assume_zero_alloc ~scopes in
    { dbg = [item_from_location ~scopes loc]; assume_zero_alloc; }

(* The build root against which a relative [-directory] argument is to be
   interpreted.  By convention (see the documentation of [-directory] in
   [Main_args]), a compilation unit built with a relative [-directory d] has
   its working directory at [<root>/d]; we recover [<root>] by stripping that
   suffix from the current working directory. *)
let build_root_for_relative_directory =
  lazy
    (match !Clflags.directory with
    | None -> None
    | Some dir ->
      if Filename.is_relative dir
      then
        let cwd = Sys.getcwd () in
        let suffix = Filename.dir_sep ^ dir in
        if String.ends_with ~suffix cwd
        then
          match String.length cwd - String.length suffix with
          | 0 -> Some Filename.dir_sep
          | root_length -> Some (String.sub cwd 0 root_length)
        else None
      else None)

let item_file_path d =
  let file = d.dinfo_file in
  if not (Filename.is_relative file)
  then Location.rewrite_absolute_path file
  else
    match d.dinfo_dir with
    | None -> file
    | Some dir ->
      let composed = Filename.concat dir file in
      if not (Filename.is_relative dir)
      then Location.rewrite_absolute_path composed
      else (
        match Lazy.force build_root_for_relative_directory with
        | Some root ->
          Location.rewrite_absolute_path (Filename.concat root composed)
        | None ->
          (* We cannot reliably absolutize the path, e.g. because this unit was
             compiled without [-directory].  The composed relative path still
             carries more information than the bare filename. *)
          composed)

let to_location { dbg; assume_zero_alloc=_ } =
  let rec last = function
    | [] -> None
    | [x] -> Some x
    | _ :: r -> last r
  in
  match last dbg with
  | None -> Location.none
  | Some d ->
    let loc_start =
      { pos_fname = d.dinfo_file;
        pos_lnum = d.dinfo_line;
        pos_bol = d.dinfo_start_bol;
        pos_cnum = d.dinfo_start_bol + d.dinfo_char_start;
      } in
    let loc_end =
      { pos_fname = d.dinfo_file;
        pos_lnum = d.dinfo_end_line;
        pos_bol = d.dinfo_end_bol;
        pos_cnum = d.dinfo_start_bol + d.dinfo_char_end;
      } in
    { loc_ghost = false; loc_start; loc_end; }

let to_file_path { dbg; assume_zero_alloc = _ } =
  Option.map item_file_path (Misc.last dbg)

let inline { dbg = dbg1; assume_zero_alloc = a1; }
      ~from_inlined_body:{ dbg = dbg2; assume_zero_alloc = a2; } =
  { dbg = dbg1 @ dbg2;
    assume_zero_alloc =
      (* Drop "inferred" zero_alloc annotation from a call when
         the callee is inlined. *)
      if ZA.Assume_info.is_inferred a1 then a2 else
      ZA.Assume_info.meet a1 a2; }

let is_none { dbg; assume_zero_alloc } =
  ZA.Assume_info.is_none assume_zero_alloc && Dbg.is_none dbg

let compare { dbg = dbg1; assume_zero_alloc = a1; }
      { dbg = dbg2; assume_zero_alloc = a2; } =
  let res = Dbg.compare dbg1 dbg2 in
  if res <> 0 then res else ZA.Assume_info.compare a1 a2

let print_item ppf item =
  Format.fprintf ppf "%a:%i"
    Location.print_filename item.dinfo_file
    item.dinfo_line;
  if item.dinfo_char_start >= 0 then begin
    Format.fprintf ppf ",%i--%i" item.dinfo_char_start item.dinfo_char_end
  end

let rec print_compact ppf t =
  match t with
  | [] -> ()
  | [item] -> print_item ppf item
  | item::t ->
    print_item ppf item;
    Format.fprintf ppf ";";
    print_compact ppf t

let print_compact ppf { dbg; } = print_compact ppf dbg

let doc_print_compact ppf t =
  (* We use [deprecated_printer] instead of changing the formatting code in this
     file to be compatible with upstream (which hasn't switched yet for this
     file). *)
  Format_doc.deprecated_printer (fun fmt -> print_compact fmt t) ppf

let rec print_compact_extended ppf t =
  let print_item item =
    print_item ppf item;
    (match item.dinfo_uid with
    | None -> ()
    | Some uid -> Format.fprintf ppf "[%s]" uid);
    (match item.dinfo_function_symbol with
    | None -> ()
    | Some function_symbol -> Format.fprintf ppf "[FS=%s]" function_symbol)
  in
  match t with
  | [] -> ()
  | [item] -> print_item item
  | item::t ->
    print_item item;
    Format.fprintf ppf ";";
    print_compact_extended ppf t

let print_compact_extended ppf { dbg; } = print_compact_extended ppf dbg

let merge ~into:{ dbg = dbg1; assume_zero_alloc = a1; }
      { dbg = dbg2; assume_zero_alloc = a2 } =
  (* Keep the first [dbg] info to match existing behavior.
     When assume_zero_alloc is only on one of the inputs but not both, keep [dbg]
     from the other.
  *)
  let dbg =
    match ZA.Assume_info.is_none a1, ZA.Assume_info.is_none a2 with
    | false, true -> dbg2
    | _,  _ -> dbg1
  in
  { dbg;
    assume_zero_alloc = ZA.Assume_info.join a1 a2
  }

let assume_zero_alloc t = t.assume_zero_alloc

let get_dbg t = t.dbg

let rec path_of_debug_info_scopes acc (scopes : Scoped_location.scopes) =
  match scopes with
  | Empty -> acc
  | Cons { prev; mangling_item = None; _ } -> path_of_debug_info_scopes acc prev
  | Cons { prev; mangling_item = Some mangling_item; _ } ->
    path_of_debug_info_scopes (mangling_item :: acc) prev

let to_structured_mangling_path dbg :
    Compilation_unit.t Structured_mangling.path =
  match to_items dbg with
  | [] -> []
  | item :: _ ->
    (* CR sspies: The list of debuginfo items can contain more than one item
       in case of inlining (see [merge]). For the moment, we use the first
       item. In the future, it would be good to track the original source of
       the function. See #5099. *)
    path_of_debug_info_scopes [] item.dinfo_scopes

let add_partial_application_item ~callee t =
  match t.dbg with
  | [] ->
    (* Without location information there is no scope to record the callee in;
       the wrapper is then named like any other function. *)
    t
  | item :: items ->
    let dinfo_scopes =
      Scoped_location.add_partial_application_item ~scopes:item.dinfo_scopes
        callee
    in
    { t with dbg = { item with dinfo_scopes } :: items }
