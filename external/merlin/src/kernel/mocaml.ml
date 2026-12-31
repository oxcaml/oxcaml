open Std
open Local_store

(* Instance of environment cache & btype unification log. [io_scope] holds the files that
   have been registered (see [Merlin_workspace.Io]) during typing, and de-registers them
   only when the state is released. *)
type typer_state =
  { store : Local_store.store; io_scope : Merlin_workspace.Io.Scope.Typer.t }

let current_state = s_ref None

let new_state config =
  let state =
    { store = Local_store.fresh ();
      io_scope =
        Merlin_workspace.Io.Scope.Typer.create
          ~name:("typer state of " ^ config.Mconfig.query.filename)
          ~visible_dirs:(Mconfig.build_path config)
          ~hidden_dirs:(Mconfig.hidden_build_path config)
    }
  in
  Local_store.with_store state.store (fun () -> current_state := Some state);
  state

let with_state state f =
  if Local_store.is_bound () then
    failwith "Mocaml.with_state: another instance is already in use";
  Merlin_workspace.Io.Scope.with_typer state.io_scope @@ fun () ->
  match Local_store.with_store state.store f with
  | r ->
    Cmt_format.clear ();
    r
  | exception exn ->
    Cmt_format.clear ();
    reraise exn

let release_state state = Merlin_workspace.Io.Scope.Typer.release state.io_scope

let is_current_state state =
  match !current_state with
  | Some state' -> state == state'
  | None -> false

(* Build settings *)

let setup_reader_config config =
  assert (Local_store.(is_bound ()));
  let open Mconfig in
  let open Clflags in
  let ocaml = config.ocaml in
  let guessed_file_type : Unit_info.intf_or_impl =
    (* We guess the file type based on the suffix of the file. This isn't very important
       because we'll override the value that we use here later in Mpipeline, where we set
       it based on the contents of the file.

       At the moment, Merlin doesnt' actually use this value for anything, so it doesn't
       matter what we set here. This is just a guard against future changes that might
       start depending on this. *)
    match String.split_on_char config.query.filename ~sep:'.' |> List.last with
    | Some "ml" -> Impl
    | Some "mli" -> Intf
    | _ -> Impl
  in
  let compilation_unit = Compilation_unit.of_string (Mconfig.unitname config) in
  let unit_info =
    Unit_info.make_with_known_compilation_unit
      ~source_file:config.query.filename guessed_file_type "" compilation_unit
  in
  Env.set_current_unit unit_info;
  Location.input_name := config.query.filename;
  fast := ocaml.unsafe;
  classic := ocaml.classic;
  principal := ocaml.principal;
  real_paths := ocaml.real_paths;
  recursive_types := ocaml.recursive_types;
  strict_sequence := ocaml.strict_sequence;
  allow_laws := ocaml.allow_laws;
  applicative_functors := ocaml.applicative_functors;
  nopervasives := ocaml.nopervasives;
  strict_formats := ocaml.strict_formats;
  syntax_quotations := ocaml.syntax_quotations;
  scope_args := ocaml.scope_args;
  cmi_file := ocaml.cmi_file;
  as_parameter := ocaml.as_parameter;
  zero_alloc_check := ocaml.zero_alloc_check;
  zero_alloc_assert := ocaml.zero_alloc_assert;
  infer_with_bounds := ocaml.infer_with_bounds;
  kind_verbosity := ocaml.kind_verbosity;
  ikinds := ocaml.ikinds

let init_params params =
  List.iter params ~f:(fun s ->
      Env.register_parameter (s |> Global_module.Parameter_name.of_string))

let setup_typer_config config =
  setup_reader_config config;
  let to_include_dirs =
    List.map ~f:(fun path : Clflags.include_dir ->
        (* [cmx_guaranteed] isn't relevant to Merlin, so we can fill in a bogus value *)
        { path; cmx_guaranteed = false })
  in
  let visible = to_include_dirs (Mconfig.build_path config) in
  let hidden = to_include_dirs (Mconfig.hidden_build_path config) in
  Load_path.(init ~auto_include:no_auto_include ~visible ~hidden);
  init_params config.ocaml.parameters

(** Switchable implementation of Oprint *)

let default_out_value = !Oprint.out_value
let default_out_type = !Oprint.out_type
let default_out_class_type = !Oprint.out_class_type
let default_out_module_type = !Oprint.out_module_type
let default_out_sig_item = !Oprint.out_sig_item
let default_out_signature = !Oprint.out_signature
let default_out_type_extension = !Oprint.out_type_extension
let default_out_phrase = !Oprint.out_phrase

let replacement_printer = ref None
let replacement_printer_doc = ref None

let oprint default inj ppf x =
  match !replacement_printer with
  | None -> default ppf x
  | Some printer -> printer ppf (inj x)

let oprint_doc default inj ppf x =
  match !replacement_printer_doc with
  | None -> default ppf x
  | Some printer -> printer ppf (inj x)

let () =
  let open Extend_protocol.Reader in
  Oprint.out_value := oprint default_out_value (fun x -> Out_value x);
  Oprint.out_type := oprint_doc default_out_type (fun x -> Out_type x);
  Oprint.out_class_type :=
    oprint_doc default_out_class_type (fun x -> Out_class_type x);
  Oprint.out_module_type :=
    oprint_doc default_out_module_type (fun x -> Out_module_type x);
  Oprint.out_sig_item :=
    oprint_doc default_out_sig_item (fun x -> Out_sig_item x);
  Oprint.out_signature :=
    oprint_doc default_out_signature (fun x -> Out_signature x);
  Oprint.out_type_extension :=
    oprint_doc default_out_type_extension (fun x -> Out_type_extension x);
  Oprint.out_phrase := oprint default_out_phrase (fun x -> Out_phrase x)

let default_printer ppf =
  let open Extend_protocol.Reader in
  function
  | Out_value x -> default_out_value ppf x
  | Out_type x -> Format_doc.compat default_out_type ppf x
  | Out_class_type x -> Format_doc.compat default_out_class_type ppf x
  | Out_module_type x -> Format_doc.compat default_out_module_type ppf x
  | Out_sig_item x -> Format_doc.compat default_out_sig_item ppf x
  | Out_signature x -> Format_doc.compat default_out_signature ppf x
  | Out_type_extension x -> Format_doc.compat default_out_type_extension ppf x
  | Out_phrase x -> default_out_phrase ppf x

let with_printer printer f =
  let_ref replacement_printer (Some printer) @@ fun () ->
  let_ref replacement_printer_doc (Some (Format_doc.deprecated printer)) f

(* Cleanup caches *)
let clear_caches () =
  Cmi_cache.clear ();
  Cmt_cache.clear ();
  Directory_content_cache.clear ()

(* Flush cache *)
let flush_caches ?older_than () =
  Cmi_cache.flush ?older_than ();
  Cmt_cache.flush ?older_than ();
  Merlin_index_format.Index_cache.flush ?older_than ();
  Dot_merlin_reader.flush ?older_than ();
  Findlib.flush ?older_than ()
