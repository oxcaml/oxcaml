(* Lookups in a persistent environment in states that the compiler doesn't
   reach: the interfaces are loaded from memory, by a loader that records what
   it is asked for. *)

module CU = Compilation_unit

let name = CU.Name.of_string

let param = Global_module.Parameter_name.of_string

let global s = Global_module.Name.create_no_args s

let crc_of s = Digest.string s

(* The interface of [s], with no contents, whose imports are itself. *)
let cmi ?(params = []) ?arg_signature ~is_param s : Cmi_format.cmi_infos_lazy =
  let cu = CU.of_string s in
  let kind, self =
    if is_param
    then
      ( Cmi_format.Parameter,
        Import_info.Intf.create_parameter (name s) ~crc:(crc_of s) )
    else
      ( Cmi_format.Normal { cmi_impl = cu; cmi_arg_signature = arg_signature },
        Import_info.Intf.create_normal (name s) cu ~crc:(crc_of s) )
  in
  { cmi_name = name s;
    cmi_kind = kind;
    cmi_globals = [||];
    cmi_sign = Subst.Lazy.of_signature [], Mode.Staticity.Dynamic;
    cmi_params = params;
    cmi_crcs = [| self |];
    cmi_flags = []
  }

(* Run [f] with the interfaces [cmis] as the only ones that can be loaded,
   printing the names that are looked for. *)
let with_cmis cmis f =
  let saved = !Persistent_env.Persistent_signature.load in
  (Persistent_env.Persistent_signature.load
     := fun ~allow_hidden:_ ~unit_name ->
          let s = CU.Name.to_string unit_name in
          Printf.printf "  (loading %s)\n%!" s;
          List.assoc_opt s cmis
          |> Option.map (fun cmi ->
              { Persistent_env.Persistent_signature.filename = s ^ ".cmi";
                cmi;
                include_flags = { visibility = Visible; cmx_guaranteed = false }
              }));
  Fun.protect f ~finally:(fun () ->
      Persistent_env.Persistent_signature.load := saved;
      Current_unit.unset ())

let set_current_unit cu =
  Current_unit.set (Unit_info.make_dummy ~input_name:"current" cu)

(* The address that a persistent structure is bound to. *)
let address_reader _sign _name _uid ~shape:_ ~address ~flags:_ = address

let show_address : Persistent_env.address -> string = function
  | Aunit (cu, _) -> "the unit " ^ CU.full_path_as_string cu
  | Alocal _ -> "a runtime parameter"
  | Adot _ -> "a field"

let show_error f =
  Format.print_flush ();
  match f () with
  | () -> print_endline "fine"
  | exception Persistent_env.Error err ->
    Format.printf "@[%a@]@." Persistent_env.report_error err

(* A module can be declared as a parameter after its interface has been loaded,
   as long as it was compiled as one.

   CR-someday: the error for [N] says that it is a parameter that isn't declared
   as one, which is the error for the opposite mistake. *)
let () =
  print_endline "declaring loaded interfaces as parameters:";
  with_cmis
    ["P", cmi ~is_param:true "P"; "N", cmi ~is_param:false "N"]
    (fun () ->
      let penv : unit Persistent_env.t = Persistent_env.empty () in
      ignore
        (Persistent_env.find_import penv (name "P") : Persistent_env.import);
      ignore
        (Persistent_env.find_import penv (name "N") : Persistent_env.import);
      print_string "P, compiled as a parameter: ";
      show_error (fun () -> Persistent_env.register_parameter penv (param "P"));
      print_string "N, not compiled as a parameter: ";
      show_error (fun () -> Persistent_env.register_parameter penv (param "N")))

(* The unit of the predefined exceptions has no interface: it isn't looked
   for. *)
let () =
  print_endline "the predefined exceptions:";
  with_cmis [] (fun () ->
      let penv : unit Persistent_env.t = Persistent_env.empty () in
      match Persistent_env.find_import penv CU.Name.predef_exn with
      | _ -> print_endline "  found"
      | exception Not_found -> print_endline "  not found")

(* [M] takes the parameter [P]. A unit that also takes [P] gets [M] as a runtime
   parameter, but the instance [M[P:A]] itself gets the functor of [M], which it
   applies. *)
let () =
  let cmis =
    [ "P", cmi ~is_param:true "P";
      "M", cmi ~is_param:false ~params:[param "P"] "M" ]
  in
  let binding_of_m current =
    with_cmis cmis (fun () ->
        set_current_unit current;
        let penv = Persistent_env.empty () in
        Persistent_env.register_parameter penv (param "P");
        Persistent_env.find ~allow_hidden:false penv address_reader (global "M")
          ~allow_excess_args:false)
  in
  print_endline "M, in a unit X taking P:";
  print_endline ("  " ^ show_address (binding_of_m (CU.of_string "X")));
  print_endline "M, in the instance M[P:A]:";
  let instance =
    CU.create_instance (CU.of_string "M")
      [{ param = name "P"; value = CU.of_string "A" }]
  in
  print_endline ("  " ^ show_address (binding_of_m instance))

(* Run [f] with warning 49 [no-cmi-file] enabled, and the checks that
   [Persistent_env.check] delays run immediately. *)
let with_existence_checks f =
  let warnings = Warnings.backup () in
  let delayed = !Persistent_env.add_delayed_check_forward in
  Fun.protect
    ~finally:(fun () ->
      Warnings.restore warnings;
      Persistent_env.add_delayed_check_forward := delayed)
    (fun () ->
      ignore (Warnings.parse_options false "+no-cmi-file" : _ option);
      (Persistent_env.add_delayed_check_forward := fun check -> check ());
      f ())

let check_exists penv s =
  Persistent_env.check ~allow_hidden:false penv
    (fun _ _ _ ~shape:_ ~address:_ ~flags:_ -> ())
    ~loc:Location.none (global s)

(* Checking that a declared parameter exists, when its interface wasn't compiled
   as a parameter: warning 49 says why the interface isn't valid. *)
let () =
  print_endline "existence of a parameter compiled as a normal interface:";
  flush stdout;
  with_existence_checks (fun () ->
      with_cmis
        ["N", cmi ~is_param:false "N"]
        (fun () ->
          let penv : unit Persistent_env.t = Persistent_env.empty () in
          Persistent_env.register_parameter penv (param "N");
          check_exists penv "N";
          flush stdout;
          flush stderr))

(* An interface loaded only to check that it exists (for warning 49
   [no-cmi-file], under [-no-alias-deps]) isn't checked for consistency, so its
   CRC isn't recorded with the others; [crc_of_unit] still finds it, in the
   interface's own imports. *)
let () =
  print_endline "CRC of an interface only checked for existence:";
  with_existence_checks (fun () ->
      with_cmis
        ["Foo", cmi ~is_param:false "Foo"]
        (fun () ->
          let penv : unit Persistent_env.t = Persistent_env.empty () in
          check_exists penv "Foo";
          Printf.printf "  imported with a CRC: %b\n"
            (List.exists
               (fun i ->
                 CU.Name.equal (Import_info.Intf.name i) (name "Foo")
                 && Option.is_some (Import_info.Intf.info i))
               (Persistent_env.imports penv));
          Printf.printf "  the one in Foo's interface: %b\n"
            (Digest.equal
               (Persistent_env.crc_of_unit penv (name "Foo"))
               (crc_of "Foo"))))
