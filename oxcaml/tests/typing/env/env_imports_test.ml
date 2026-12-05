(* The interfaces that the environment has imported, with their CRCs: an
   interface can only be imported with one CRC, and one that can't be found
   has none (even after the toplevel resets its cache). *)

open Env_test_util

let name = Compilation_unit.Name.of_string

let foo = name "Foo"

let foo_cu = Compilation_unit.of_string "Foo"

let crc1 = Digest.string "1"

let crc2 = Digest.string "2"

let () =
  ignore (Lazy.force Env.initial);
  Env.import_crcs ~source:"a"
    [| Import_info.Intf.create_normal foo foo_cu ~crc:crc1;
       Import_info.Intf.create_alias (name "Bar") |];
  Printf.printf "CRC of Foo is the imported one: %b\n"
    (Digest.equal (Env.crc_of_unit foo) crc1);
  Printf.printf "importing Foo with another CRC: %s\n"
    (match
       Env.import_crcs ~source:"b"
         [| Import_info.Intf.create_normal foo foo_cu ~crc:crc2 |]
     with
    | () -> "fine"
    | exception Persistent_env.Consistbl.Inconsistency { original_source; _ }
      ->
      "inconsistent with " ^ original_source);
  Printf.printf "CRC of Missing: %s\n"
    (outcome (fun () -> Env.crc_of_unit (name "Missing")) found);
  Env.reset_cache_toplevel ();
  Printf.printf "CRC of Missing after resetting the toplevel cache: %s\n"
    (outcome (fun () -> Env.crc_of_unit (name "Missing")) found);
  Printf.printf "P is an imported parameter: %b\n"
    (Env.is_imported_parameter (Global_module.Name.create_no_args "P"))
