(* Helpers for the unit tests that build IR by hand. *)

let set_current_unit name =
  Env.set_current_unit
    (Unit_info.make ~source_file:(name ^ ".ml")
       ~for_pack_prefix:Compilation_unit.Prefix.empty Impl name)

let function_ =
  Fdo_counter.Function.create_original
    (Fdo_counter.Name.create ~name_str:"Test.f" ~discriminator:0)

let body_hash = Fdo_counter.Body_hash.of_int32 1l

let branch_counter index =
  Fdo_counter.of_position
    (Fdo_counter.Position.create_branch ~function_ ~body_hash ~index)

let call_counter index =
  Fdo_counter.of_position
    (Fdo_counter.Position.create_call ~function_ ~body_hash ~index)

let entry_counter =
  Fdo_counter.of_position (Fdo_counter.Position.create_function_entry function_)

let print_counters title counters =
  Format.printf "  @[<hov 2>%s:%a@]@." title
    (Format.pp_print_list
       ~pp_sep:(fun _ () -> ())
       (fun ppf counter ->
         Format.fprintf ppf "@ %s" (Fdo_counter.to_string counter)))
    counters
