(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*                  Jacob Van Buren, Jane Street, New York                *)
(*                                                                        *)
(*   Copyright 2026 Jane Street Group LLC                                 *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

(* Print, as JSON, the type of every expression, pattern and value description
   in the bootstrap compiler's .cmt and .cmti files. dump-types.sh runs this in
   the directory those files were compiled in, with their paths as arguments and
   the output of [git ls-tree -r HEAD] on stdin.

   {"version": 1, "commit": SHA, "files": [
      {"path": PATH, "blob": SHA, "types": [TYPE, ...],
       "spans": [[LINE, COL, END_LINE, END_COL, INDEX_IN_TYPES], ...]}, ...]}

   The commit is the one that was built: for a pull request, the merge commit,
   not the head. Lines count from 1, columns are bytes from 0, and the end of a
   span is exclusive. The types of a file whose blob is the same in another
   commit may differ, since they depend on other files. *)

type file = {
  type_indices : (string, int) Hashtbl.t;
  mutable types : string list;  (* reversed *)
  spans : (int * int * int * int, int) Hashtbl.t;
}

(* Only .ml and .mli files: the positions that generated code gives in its
   source, such as a .ml.in file, can be wrong. *)
let read_blobs channel =
  let blobs = Hashtbl.create 10_000 in
  In_channel.fold_lines
    (fun () line ->
      Scanf.sscanf line "%_s %_s %s@\t%s@\n" (fun blob path ->
        if Filename.check_suffix path ".ml"
           || Filename.check_suffix path ".mli"
        then Hashtbl.replace blobs path blob))
    () channel;
  blobs

let type_index file type_ =
  match Hashtbl.find_opt file.type_indices type_ with
  | Some index -> index
  | None ->
    let index = Hashtbl.length file.type_indices in
    Hashtbl.add file.type_indices type_ index;
    file.types <- type_ :: file.types;
    index

let string_of_type env type_ =
  let env = Envaux.env_of_only_summary env in
  Printtyp.wrap_printing_env ~error:false env (fun () ->
    Format.asprintf "%a" Printtyp.type_scheme type_)

let iterator ~add =
  let open Typedtree in
  let default = Tast_iterator.default_iterator in
  let expr sub e =
    add e.exp_loc e.exp_env e.exp_type;
    default.expr sub e
  in
  let pat (type k) sub (p : k general_pattern) =
    add p.pat_loc p.pat_env p.pat_type;
    default.pat sub p
  in
  let value_description sub v =
    add v.val_name.loc v.val_desc.ctyp_env v.val_desc.ctyp_type;
    default.value_description sub v
  in
  { default with expr; pat; value_description }

let collect ~blobs ~files cmt_file =
  let cmt = Cmt_format.read_cmt cmt_file in
  Load_path.init ~auto_include:Load_path.no_auto_include
    ~visible:cmt.cmt_loadpath.visible ~hidden:cmt.cmt_loadpath.hidden;
  Env.reset_cache ();
  Envaux.reset_cache ();
  let add (loc : Location.t) env type_ =
    let { Lexing.pos_fname = path; _ } = loc.loc_start in
    if not loc.loc_ghost && Hashtbl.mem blobs path then begin
      let file =
        match Hashtbl.find_opt files path with
        | Some file -> file
        | None ->
          let file =
            { type_indices = Hashtbl.create 1000; types = [];
              spans = Hashtbl.create 1000 }
          in
          Hashtbl.add files path file;
          file
      in
      let position (p : Lexing.position) = p.pos_lnum, p.pos_cnum - p.pos_bol in
      let line, col = position loc.loc_start in
      let end_line, end_col = position loc.loc_end in
      let span = line, col, end_line, end_col in
      if not (Hashtbl.mem file.spans span) then
        Hashtbl.add file.spans span
          (type_index file (string_of_type env type_))
    end
  in
  let iterator = iterator ~add in
  match cmt.cmt_annots with
  | Implementation structure -> iterator.structure iterator structure
  | Interface signature -> iterator.signature iterator signature
  | Packed _ | Partial_implementation _ | Partial_interface _ -> ()

let json_of_file ~blobs (path, file) =
  let spans =
    Hashtbl.to_seq file.spans |> List.of_seq |> List.sort compare
    |> List.map (fun ((line, col, end_line, end_col), index) ->
         `List [`Int line; `Int col; `Int end_line; `Int end_col; `Int index])
  in
  `Assoc [
    "path", `String path;
    "blob", `String (Hashtbl.find blobs path);
    "types", `List (List.rev_map (fun type_ -> `String type_) file.types);
    "spans", `List spans;
  ]

let () =
  (* -short-paths, which prints types much as Merlin does *)
  Clflags.real_paths := false;
  match Array.to_list Sys.argv with
  | [] | [_] -> failwith "Usage: dump_types COMMIT CMT_FILE..."
  | _ :: commit :: cmt_files ->
    let blobs = read_blobs stdin in
    let files = Hashtbl.create 2000 in
    List.iter (collect ~blobs ~files) cmt_files;
    let files =
      Hashtbl.to_seq files |> List.of_seq
      |> List.sort (fun (a, _) (b, _) -> String.compare a b)
      |> List.map (json_of_file ~blobs)
    in
    Yojson.Basic.to_channel stdout
      (`Assoc
        ["version", `Int 1; "commit", `String commit; "files", `List files])
