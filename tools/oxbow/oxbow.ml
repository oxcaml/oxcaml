(* CLI info for the [Arg] module. *)
module Cli = struct
  (** Instead of pretty-printing JSON, use the fewest possible characters. *)
  let compact = ref false
  let flags : (string * Arg.spec * string) list =
    [ ( "-full"
      , Arg.Set Focus_on_unsafe_operations.its_all_one_big_unsafe_operation
      , " Instead of isolating unsafe operations, consider the whole file unsafe."
      )
    ; ( "-compact"
      , Arg.Set compact
      , " Instead of pretty-printing JSON, use the fewest possible characters."
      )
    ]
  let description : string =
    "Extract a `.cmt` file to a model of OxCaml in Lean.";;
end

let rehydrate =
  let env _ env =
    Envaux.reset_cache ~preserve_persistent_env:true;
    Envaux.env_of_only_summary ~allow_missing_modules:true env
  in
  { Tast_mapper.default with env }

let get_impl_from_cmt (cmt : Cmt_format.cmt_infos) : Typedtree.structure =
  begin match cmt.cmt_annots with
  | Implementation structure -> rehydrate.structure rehydrate structure
  | Functorize
  | Interface _
  | Packed _
  | Partial_implementation _
  | Partial_interface _
    -> raise (Error.Message "input `.cmt` must come from a full `.ml` file")
  end

let all_transitive_dependencies_of
    ({ cmt_imports; cmt_modname; _ } : Cmt_format.cmt_infos)
    : (Ident.t * Types.signature) list =
  (* Deduplicate shared dependencies (e.g. in a diamond shape) *)
  let dedup = Compilation_unit.Name.Tbl.create 0 in
  (* Ignore a dependency on yourself *)
  Compilation_unit.Name.Tbl.add dedup (Compilation_unit.name cmt_modname) ();
  (* Fold this function over each [.cmt] import *)
  let rec visit
      (acc : (Ident.t * Types.signature) list)
      (info : Import_info.t) =
    let name = Import_info.Intf.name info in
    if
      Option.is_none (Import_info.Intf.crc info) ||
      Compilation_unit.Name.Tbl.mem dedup name
    then acc
    else begin
      Compilation_unit.Name.Tbl.add dedup name ();
      let import = Env.find_import ~chain:[] name in
      let acc = Array.fold_left visit acc import.imp_crcs in
      let signature, _ = import.imp_raw_sign.sign in
      let ident =
        name
        |> Compilation_unit.Name.to_global_name
        |> Ident.create_global
      in
      (ident, Subst.Lazy.force_signature signature) :: acc
    end
  in
  Array.fold_left visit [] cmt_imports

let handle_one_file (filename : string) : unit =
  (* Check that this is a [.cmt] file *)
  if Filename.extension filename <> ".cmt" then
    raise (Error.Message "file extension must be `.cmt`");
  (* Deserialize the [.cmt] file *)
  let cmt = Cmt_format.read_cmt filename in
  (* Load dependencies' interfaces *)
  Load_path.init ~auto_include:Load_path.no_auto_include
    ~visible:cmt.cmt_loadpath.visible ~hidden:cmt.cmt_loadpath.hidden;
  (* Get the full Typedtree implementation from the deserialized [.cmt] *)
  let typedtree_impl = get_impl_from_cmt cmt in
  (* Associate each identifier with its type, since Lambda shares idents *)
  let scraped_types = Scraped_types.scrape typedtree_impl in
  (* Collect all transitive dependencies (declared, not necessarily used) *)
  let dependencies = all_transitive_dependencies_of cmt in
  (* Translate to Lambda (specifically tlambda, before slambda & simplif) *)
  let { code = tlambda; _ } : Lambda.program =
    Translmod.transl_implementation cmt.cmt_modname
      (typedtree_impl, Tcoerce_none, None) ~loc:Location.none
  in
  (* Translate to our custom model, mostly similar to Lambda *)
  let implementation =
    To_model.implementation ~scraped_types ~dependencies tlambda
  in
  (* Walk the implementation in search of unsafe operations *)
  let unsafe_ops = Focus_on_unsafe_operations.walk implementation in
  let json_print_mode : Json.Print_mode.t =
    if !Cli.compact
    then Compact
    else Pretty
  in
  Format.printf "%a@."
    (Json.print ~mode:json_print_mode) (Serialize.focuses unsafe_ops)

(* Parse command-line arguments and invoke the main program behavior. *)
let main_exn () : unit =
  Arg.parse_expand Cli.flags handle_one_file Cli.description

(* Call [main_exn] and handle exceptions. *)
let main () : unit =
  try main_exn () with
  | Error.Message message ->
    Printf.fprintf stderr "ERROR: %s\n%!" message;
    exit 2
  | exn ->
    Location.report_exception Format.err_formatter exn;
    exit 2

(* Run [main] immediately at toplevel. *)
let () = main ();;
