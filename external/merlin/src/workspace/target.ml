module Filter = struct
  type t =
    | All
    | Matching of { extensions : string list; names : Path.Part.t list }

  let compare a b =
    match (a, b) with
    | All, All -> 0
    | All, Matching _ -> -1
    | Matching _, All -> 1
    | Matching a, Matching b -> (
      match List.compare String.compare a.extensions b.extensions with
      | 0 -> List.compare Path.Part.compare a.names b.names
      | n -> n)

  let equal a b = compare a b = 0

  let merlin_files =
    Matching
      { extensions =
          [ (* Everything Merlin looks up through the load path *)
            "cmi";
            "cmti";
            "cmt";
            "cms";
            "cmsi";
            (* Sources *)
            "ml";
            "mli";
            "mll";
            "mly";
            "re";
            "rei";
            "eliom";
            "eliomi";
            "mlx"
          ];
        (* Project configuration, looked for in every ancestor of a source's
           directory *)
        names =
          List.map Path.Part.of_string
            [ ".merlin"; "dune"; "dune-project"; "dune-workspace"; "dune-file" ]
      }

  let pp fmt = function
    | All -> Format.pp_print_string fmt "*"
    | t when equal t merlin_files -> Format.pp_print_string fmt "<merlin-files>"
    | Matching { extensions; names } -> (
      let globs =
        List.map (fun extension -> "*." ^ extension) extensions
        @ List.map Path.Part.to_string names
      in
      match globs with
      | [ single_glob ] -> Format.pp_print_string fmt single_glob
      | _ ->
        Format.fprintf fmt "{%a}"
          (Format.pp_print_list
             ~pp_sep:(fun fmt () -> Format.pp_print_char fmt ',')
             Format.pp_print_string)
          globs)

  let matches t ~file_name =
    match t with
    | All -> true
    | Matching { extensions; names } -> (
      List.exists (Path.Part.equal file_name) names
      ||
      match Path.Part.extension file_name with
      | Some extension -> List.mem extension extensions
      | None -> false)
end

type file = private File_kind
type files_in = private Files_in_kind
type listing = private Listing_kind

type 'kind t =
  | File : Path.t -> file t
  | Files_in : { dir : Path.t; filter : Filter.t } -> files_in t
  | Listing : { dir : Path.t; filter : Filter.t } -> listing t

let pp (type kind) fmt (t : kind t) =
  match t with
  | File path -> Path.pp fmt path
  | Files_in { dir; filter } ->
    Format.fprintf fmt "%a/%a" Path.pp dir Filter.pp filter
  | Listing { dir; filter } ->
    Format.fprintf fmt "Listing %a/%a" Path.pp dir Filter.pp filter

module Packed = struct
  type 'kind target = 'kind t
  type t = T : _ target -> t

  let pp fmt (T target) = pp fmt target
end
