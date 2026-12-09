(* Registers are marshaled into .cmir-cfg and .cmir-linear files, so a
   [Reg_type.t] constructor must keep the representation that the corresponding
   [Cmm.machtype_component] constructor had. *)
let tags : (Reg_type.t * int) list =
  [ Gc_root, 0;
    Derived_heap_pointer, 1;
    Bits64, 2;
    Out_of_heap_val, 3;
    Code_pointer, 4;
    Out_of_heap_data_pointer, 5;
    Float, 6;
    Vec128, 7;
    Vec256, 8;
    Vec512, 9;
    Mask, 10;
    Float32, 11;
    Gc_rootx2, 12 ]

let () =
  List.iter
    (fun (typ, tag) ->
      if
        not (String.equal (Marshal.to_string typ []) (Marshal.to_string tag []))
      then
        Misc.fatal_errorf "Reg_type.%s is not marshaled like %d"
          (Reg_type.to_string typ) tag)
    tags
