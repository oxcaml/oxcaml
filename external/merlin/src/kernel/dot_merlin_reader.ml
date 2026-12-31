(* {{{ COPYING *(

     This file is part of Merlin, an helper for ocaml editors

     Copyright (C) 2019  Frédéric Bour  <frederic.bour(_)lakaban.net>
                         Thomas Refis  <refis.thomas(_)gmail.com>
                         Simon Castellan  <simon.castellan(_)iuwt.fr>

     Permission is hereby granted, free of charge, to any person obtaining a
     copy of this software and associated documentation files (the "Software"),
     to deal in the Software without restriction, including without limitation the
     rights to use, copy, modify, merge, publish, distribute, sublicense, and/or
     sell copies of the Software, and to permit persons to whom the Software is
     furnished to do so, subject to the following conditions:

     The above copyright notice and this permission notice shall be included in
     all copies or substantial portions of the Software.

     The Software is provided "as is", without warranty of any kind, express or
     implied, including but not limited to the warranties of merchantability,
     fitness for a particular purpose and noninfringement. In no event shall
     the authors or copyright holders be liable for any claim, damages or other
     liability, whether in an action of contract, tort or otherwise, arising
     from, out of or in connection with the software or the use or other dealings
     in the Software.

   )* }}} *)

open Merlin_utils
open Ocaml_utils.Misc
open Std

let { Logger.log } = Logger.for_section "Mconfig_dot"

type file =
  { recurse : bool;
    includes : string list;
    path : string;
    directives : Merlin_dot_protocol.Directive.Raw.t list
  }

module Cache = File_cache.Make (struct
  type t = file
  let read path =
    let ic = Merlin_workspace.Io.open_in_bin path in
    let acc = ref [] in
    let recurse = ref false in
    let includes = ref [] in
    let tell l = acc := l :: !acc in
    try
      let rec aux () =
        let line = String.trim (input_line ic) in
        if line = "" then ()
        else if String.is_prefixed ~by:"B " line then
          tell (`B (String.drop 2 line))
        else if String.is_prefixed ~by:"BH " line then
          tell (`BH (String.drop 3 line))
        else if String.is_prefixed ~by:"S " line then
          tell (`S (String.drop 2 line))
        else if String.is_prefixed ~by:"SH " line then
          tell (`SH (String.drop 3 line))
        else if String.is_prefixed ~by:"SRC " line then
          tell (`S (String.drop 4 line))
        else if String.is_prefixed ~by:"CMI " line then
          tell (`CMI (String.drop 4 line))
        else if String.is_prefixed ~by:"CMT " line then
          tell (`CMT (String.drop 4 line))
        else if String.is_prefixed ~by:"INDEX " line then
          tell (`INDEX (String.drop 6 line))
        else if String.is_prefixed ~by:"PKG " line then
          tell (`PKG (rev_split_words (String.drop 4 line)))
        else if String.is_prefixed ~by:"EXT " line then
          tell (`EXT (rev_split_words (String.drop 4 line)))
        else if String.is_prefixed ~by:"FLG " line then
          tell (`FLG (Shell.split_command (String.drop 4 line)))
        else if String.is_prefixed ~by:"REC" line then recurse := true
        else if String.is_prefixed ~by:". " line then
          includes := String.trim (String.drop 2 line) :: !includes
        else if String.is_prefixed ~by:"STDLIB " line then
          tell (`STDLIB (String.drop 7 line))
        else if String.is_prefixed ~by:"SOURCE_ROOT " line then
          tell (`SOURCE_ROOT (String.drop 12 line))
        else if String.is_prefixed ~by:"UNIT_NAME " line then
          tell (`UNIT_NAME (String.drop 10 line))
        else if String.is_prefixed ~by:"UNIT_NAME_FOR " line then
          match List.rev (rev_split_words (String.drop 14 line)) with
          | [ basename; unit_name ] ->
            let mapping : Merlin_dot_protocol.Directive.unit_name_mapping =
              { basename; unit_name }
            in
            tell (`UNIT_NAME_FOR mapping)
          | _ ->
            tell
              (`UNIT_NAME_FOR_ERROR
                 "Expected two arguments to UNIT_NAME_FOR directive")
        else if String.is_prefixed ~by:"WRAPPING_PREFIX " line then
          tell (`WRAPPING_PREFIX (String.drop 16 line))
        else if String.is_prefixed ~by:"FINDLIB " line then
          tell (`FINDLIB (String.drop 8 line))
        else if String.is_prefixed ~by:"SUFFIX " line then
          tell (`SUFFIX (String.drop 7 line))
        else if String.is_prefixed ~by:"READER " line then
          tell (`READER (List.rev (rev_split_words (String.drop 7 line))))
        else if String.is_prefixed ~by:"FINDLIB_PATH " line then
          tell (`FINDLIB_PATH (String.drop 13 line))
        else if String.is_prefixed ~by:"FINDLIB_TOOLCHAIN " line then
          tell (`FINDLIB_TOOLCHAIN (String.drop 18 line))
        else if String.is_prefixed ~by:"EXCLUDE_QUERY_DIR" line then
          tell `EXCLUDE_QUERY_DIR
        else if String.is_prefixed ~by:"USE_PPX_CACHE" line then
          tell `USE_PPX_CACHE
        else if String.is_prefixed ~by:"#" line then ()
        else tell (`UNKNOWN_TAG (String.split_on_char ~sep:' ' line |> List.hd));
        aux ()
      in
      aux ()
    with
    | End_of_file ->
      close_in_noerr ic;
      let recurse = !recurse and includes = !includes in
      { recurse; includes; path; directives = List.rev !acc }
    | exn ->
      close_in_noerr ic;
      raise exn
  let cache_name = "Mconfig_dot"
  let cache_kind : File_id.kind = File
end)

let find fname =
  if Merlin_workspace.Io.file_exists fname then Some fname
  else
    let rec loop dir =
      let fname = Filename.concat dir ".merlin" in
      if Merlin_workspace.Io.file_exists fname then Some fname
      else
        let parent = Filename.dirname dir in
        if parent <> dir then loop parent else None
    in
    loop fname

let directives_of_files filenames =
  let marked = Hashtbl.create 7 in
  let rec process acc = function
    | x :: rest when Hashtbl.mem marked x -> process acc rest
    | x :: rest ->
      Hashtbl.add marked x ();
      let file = Cache.read x in
      let dir = Filename.dirname file.path in
      let rest =
        List.map ~f:(canonicalize_filename ~cwd:dir) file.includes @ rest
      in
      let rest =
        if file.recurse then
          let dir =
            if Filename.basename file.path <> ".merlin" then dir
            else Filename.dirname dir
          in
          if dir <> file.path then
            match find dir with
            | Some fname -> fname :: rest
            | None -> rest
          else rest
        else rest
      in
      process (file :: acc) rest
    | [] -> List.rev acc
  in
  process [] filenames

let ppx_of_package ~cwd ~findlib_config:config setup
    (package : Findlib.Package.t) =
  let open Result.Infix in
  let resolve_path =
    Findlib.resolve_path ~dir:cwd ~config ~base:package.directory
  in
  let* ppx = Result.Option.map package.ppx ~f:resolve_path in
  let* ppxopts =
    Result.List.map package.ppxopt ~f:(fun (ppx, opts) ->
        let* opts = Result.List.map opts ~f:resolve_path in
        Ok (ppx, opts))
  in
  begin match ppx with
  | None -> ()
  | Some ppx -> log ~title:"ppx" "%s" ppx
  end;
  begin match ppxopts with
  | [] -> ()
  | lst ->
    log ~title:"ppx options" "%a" Logger.json @@ fun () ->
    let f (ppx, opts) =
      `List [ `String ppx; `List (List.map ~f:(fun s -> `String s) opts) ]
    in
    `List (List.map ~f lst)
  end;
  let setup =
    match ppx with
    | None -> setup
    | Some ppx -> Ppxsetup.add_ppx ppx setup
  in
  Ok
    (List.fold_left ppxopts ~init:setup ~f:(fun setup (ppx, opts) ->
         Ppxsetup.add_ppxopts ppx opts setup))

let standard_library_cache = Timed_cache.create ()

let standard_library =
 fun ~cwd ->
  Timed_cache.read_or_compute standard_library_cache ~key:cwd ~f:(fun () ->
      match Sys.getenv_opt "OCAMLLIB" with
      | Some stdlib -> stdlib
      | None -> (
        match Sys.getenv_opt "CAMLLIB" with
        | Some stdlib -> stdlib
        | None -> (
          match
            Findlib.ocaml_stdlib ~dir:cwd ~config:Findlib.Config.default
          with
          | Ok stdlib -> stdlib
          | Error message ->
            log ~title:"standard_library" "%s" message;
            Standard_library.path)))

let is_package_optional name =
  let last = String.length name - 1 in
  last >= 0 && name.[last] = '?'

let remove_option name =
  let last = String.length name - 1 in
  if last >= 0 && name.[last] = '?' then String.sub name ~pos:0 ~len:last
  else name

let path_of_packages ~cwd ~findlib_config:config packages =
  let open Result.Infix in
  match packages with
  | [] ->
    (* Don't invoke findlib if there were no findlib-related directives. *)
    ([], Ppxsetup.empty, [])
  | _ :: _ -> (
    let result =
      let* installed_packages, invalid_packages =
        Result.List.partition packages ~f:(fun name ->
            let* directory =
              Findlib.package_directory ~dir:cwd ~config (remove_option name)
            in
            Ok (Option.is_some directory))
      in
      let failures =
        match
          List.filter_map invalid_packages ~f:(fun pkg ->
              if is_package_optional pkg then (
                log ~title:"path_of_packages" "Uninstalled package %S" pkg;
                None)
              else Some pkg)
        with
        | [] -> []
        | xs -> [ "Failed to load packages: " ^ String.concat ~sep:"," xs ]
      in
      let* packages =
        Findlib.query ~dir:cwd ~config
          (List.map installed_packages ~f:(fun name -> remove_option name))
      in
      let path =
        List.map packages ~f:(fun (package : Findlib.Package.t) ->
            package.directory)
      in
      let* ppxs =
        List.fold_left packages ~init:(Ok Ppxsetup.empty)
          ~f:(fun setup package ->
            let* setup = setup in
            ppx_of_package ~cwd ~findlib_config:config setup package)
      in
      Ok (path, ppxs, failures)
    in
    match result with
    | Ok result -> result
    | Error message -> ([], Ppxsetup.empty, [ message ]))

type config =
  { pass_forward : Merlin_dot_protocol.Directive.no_processing_required list;
    to_canonicalize :
      (string * Merlin_dot_protocol.Directive.include_path) list;
    stdlib : string option;
    source_root : string option;
    packages_to_load : string list;
    findlib : Findlib.Config.t
  }

let empty_config =
  { pass_forward = [];
    to_canonicalize = [];
    stdlib = None;
    source_root = None;
    packages_to_load = [];
    findlib = Findlib.Config.default
  }

let prepend_config ~cwd ~cfg =
  List.fold_left ~init:cfg
    ~f:(fun cfg (d : Merlin_dot_protocol.Directive.Raw.t) ->
      match d with
      | (`B _ | `S _ | `BH _ | `SH _ | `CMI _ | `CMT _ | `INDEX _) as directive
        ->
        { cfg with to_canonicalize = (cwd, directive) :: cfg.to_canonicalize }
      | ( `EXT _
        | `SUFFIX _
        | `FLG _
        | `READER _
        | `EXCLUDE_QUERY_DIR
        | `USE_PPX_CACHE
        | `UNIT_NAME _
        | `UNIT_NAME_FOR _
        | `WRAPPING_PREFIX _
        | `UNKNOWN_TAG _
        | `UNIT_NAME_FOR_ERROR _ ) as directive ->
        { cfg with pass_forward = directive :: cfg.pass_forward }
      | `PKG ps -> { cfg with packages_to_load = ps @ cfg.packages_to_load }
      | `STDLIB path ->
        let canon_path = canonicalize_filename ~cwd path in
        begin match cfg.stdlib with
        | None -> ()
        | Some p ->
          log ~title:"conflicting paths for stdlib" "%s\n%s" p canon_path
        end;
        { cfg with stdlib = Some canon_path }
      | `SOURCE_ROOT path ->
        let canon_path = canonicalize_filename ~cwd path in
        { cfg with source_root = Some canon_path }
      | `FINDLIB path ->
        let canon_path = canonicalize_filename ~cwd path in
        begin match cfg.findlib.conf with
        | None -> ()
        | Some p ->
          log ~title:"conflicting paths for findlib" "%s\n%s" p canon_path
        end;
        { cfg with findlib = { cfg.findlib with conf = Some canon_path } }
      | `FINDLIB_PATH path ->
        let canon_path = canonicalize_filename ~cwd path in
        { cfg with
          findlib = { cfg.findlib with path = canon_path :: cfg.findlib.path }
        }
      | `FINDLIB_TOOLCHAIN toolchain ->
        begin match cfg.findlib.toolchain with
        | None -> ()
        | Some t ->
          log ~title:"conflicting findlib toolchains" "%s\n%s" t toolchain
        end;
        { cfg with findlib = { cfg.findlib with toolchain = Some toolchain } })

let process_one ~cfg { path; directives; _ } =
  let cwd = Filename.dirname path in
  prepend_config ~cwd ~cfg (List.rev directives)

(** [expand ~stdlib dir path] does 3 things:
    - Re-root paths starting with [+] into [stdlib]
    - Canonicalize [path] relatively to [dir]
    - Expand glob patterns *)
let expand =
  let filter path =
    let name = Filename.basename path in
    name <> ""
    && name.[0] <> '.'
    && Option.is_some (Merlin_workspace.Io.dir_stats path)
  in
  fun ~stdlib dir path ->
    let path = expand_directory stdlib path in
    let path = canonicalize_filename ~cwd:dir path in
    expand_glob ~filter path []

let postprocess ~cwd cfg =
  let stdlib =
    match cfg.stdlib with
    | Some stdlib -> stdlib
    | None -> standard_library ~cwd
  in
  let pkg_paths, ppxsetup, failures =
    path_of_packages ~cwd ~findlib_config:cfg.findlib cfg.packages_to_load
  in
  let ppx =
    match Ppxsetup.command_line ppxsetup with
    | [] -> []
    | lst ->
      let cmd = List.concat_map lst ~f:(fun pp -> [ "-ppx"; pp ]) in
      [ `FLG cmd ]
  in
  List.concat
    [ List.concat_map cfg.to_canonicalize ~f:(fun (dir, directive) ->
          let dirs =
            match directive with
            | `B path -> List.map (expand ~stdlib dir path) ~f:(fun p -> `B p)
            | `S path -> List.map (expand ~stdlib dir path) ~f:(fun p -> `S p)
            | `BH path -> List.map (expand ~stdlib dir path) ~f:(fun p -> `BH p)
            | `SH path -> List.map (expand ~stdlib dir path) ~f:(fun p -> `SH p)
            | `CMI path ->
              List.map (expand ~stdlib dir path) ~f:(fun p -> `CMI p)
            | `CMT path ->
              List.map (expand ~stdlib dir path) ~f:(fun p -> `CMT p)
            | `INDEX path ->
              List.map (expand ~stdlib dir path) ~f:(fun p -> `INDEX p)
          in
          (dirs :> Merlin_dot_protocol.directive list));
      (cfg.pass_forward :> Merlin_dot_protocol.directive list);
      cfg.stdlib
      |> Option.map ~f:(fun stdlib -> `STDLIB stdlib)
      |> Option.to_list;
      cfg.source_root
      |> Option.map ~f:(fun source_root -> `SOURCE_ROOT source_root)
      |> Option.to_list;
      List.concat_map pkg_paths ~f:(fun p -> [ `B p; `S p ]);
      ppx;
      List.map failures ~f:(fun s -> `ERROR_MSG s)
    ]

let load dot_merlin_file =
  let directives = directives_of_files [ dot_merlin_file ] in
  let cfg =
    List.fold_left directives ~init:empty_config ~f:(fun cfg file ->
        process_one ~cfg file)
  in
  postprocess ~cwd:(Filename.dirname dot_merlin_file) cfg

let flush ?older_than () =
  Cache.flush ?older_than ();
  Timed_cache.flush ?older_than_seconds:older_than standard_library_cache
