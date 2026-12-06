(* Normalising the instance names in a module path drops the arguments that a
   module doesn't take, also in the prefix of a projection. (The compiler builds
   such names by substituting arguments for parameters that it has approximated,
   but only as whole aliases: it normalises them before projecting their
   submodules.) *)

let () =
  let cu = Compilation_unit.of_string "Env_instance_plain" in
  ignore
    (Env.save_signature ~alerts:Misc.Stdlib.String.Map.empty
       ([], Mode.Staticity.Dynamic)
       (Compilation_unit.name cu)
       (Cmi_format.Normal { cmi_impl = cu; cmi_arg_signature = None })
       (Unit_info.cmi
          (Unit_info.make_dummy ~input_name:"env_instance_plain" cu)));
  Load_path.add_dir { visibility = Visible; cmx_guaranteed = false } ".";
  let instance =
    Global_module.Name.create_exn "Env_instance_plain"
      [ { param = Global_module.Parameter_name.of_string "P";
          value = Global_module.Name.create_no_args "Arg"
        } ]
  in
  let path = Path.Pdot (Pident (Ident.create_global instance), "Sub") in
  Printf.printf "%s normalises to %s\n" (Path.name path)
    (Path.name (Env.normalize_instance_names_in_module_path path))
