(* Checks that erasing the Cmm types of two words to register types and then
   joining them gives the same register type as joining and then erasing, for
   every pair of Cmm types that has a join. Naked integers of any two widths
   join, and all erase to the same register type. *)

let components : Cmm.machtype_component list =
  List.map (fun cls : Cmm.machtype_component -> Val cls) Scannable.Class.all
  @ ([ Out_of_heap_data_pointer;
       Addr;
       Naked_int Int64;
       Naked_int (Narrow Int32);
       Naked_int (Narrow Int16);
       Naked_int (Narrow Int8);
       Code_pointer;
       Float;
       Float32;
       Vec128;
       Vec256;
       Vec512;
       Mask ]
      : Cmm.machtype_component list)

let to_string component = Format.asprintf "%a" Printcmm.machtype [| component |]

let erase = Reg_type.of_cmm_component

(* A value or an address derived from one. *)
let is_pointer (component : Cmm.machtype_component) =
  match component with
  | Val _ | Out_of_heap_data_pointer | Addr -> true
  | Naked_int _ | Code_pointer | Float | Float32 | Vec128 | Vec256 | Vec512
  | Mask ->
    false

let () =
  assert (List.length Scannable.Class.all = 16);
  let joins = ref 0 in
  List.iter
    (fun a ->
      List.iter
        (fun b ->
          let fail fmt =
            Printf.ksprintf
              (fun msg ->
                failwith
                  (Printf.sprintf "%s and %s: %s" (to_string a) (to_string b)
                     msg))
              fmt
          in
          let lub = Cmm.lub_component_opt a b in
          let has_join =
            (is_pointer a && is_pointer b)
            || Cmm.equal_machtype_component a b
            ||
            match a, b with
            | Cmm.Naked_int _, Cmm.Naked_int _ -> true
            | _, _ -> false
          in
          (match lub with
          | None -> if has_join then fail "no join"
          | Some lub ->
            if not has_join then fail "unexpected join %s" (to_string lub);
            incr joins;
            (match a, b, lub with
            | Cmm.Naked_int width_a, Cmm.Naked_int width_b, Cmm.Naked_int width
              ->
              if
                Cmm.bits_of_int_width width
                <> Int.min
                     (Cmm.bits_of_int_width width_a)
                     (Cmm.bits_of_int_width width_b)
              then fail "the join %s is not the narrower width" (to_string lub)
            | _, _, _ -> ());
            let erased_lub = erase lub in
            let lub_of_erased = Reg_type.lub_component (erase a) (erase b) in
            if not (Reg_type.equal erased_lub lub_of_erased)
            then
              fail "the join %s erases to %s, but the erased types join to %s"
                (to_string lub)
                (Reg_type.to_string erased_lub)
                (Reg_type.to_string lub_of_erased));
          let commuted = Cmm.lub_component_opt b a in
          if not (Option.equal Cmm.equal_machtype_component lub commuted)
          then fail "the join is not commutative")
        components)
    components;
  (* 18 pointer types, 4 naked integers, and 7 other types that only join with
     themselves. *)
  assert (!joins = (18 * 18) + (4 * 4) + 7);
  (* [Gc_rootx2] has no Cmm type, and joins with nothing.
     [Reg_type.lub_component] reports this with [Misc.fatal_errorf], which
     prints to the standard error. *)
  let print, flush =
    Format.pp_get_formatter_output_functions Format.err_formatter ()
  in
  Format.pp_set_formatter_output_functions Format.err_formatter
    (fun _ _ _ -> ())
    (fun () -> ());
  let gc_rootx2_has_no_join =
    match Reg_type.lub_component Gc_rootx2 Gc_rootx2 with
    | (_ : Reg_type.t) -> false
    | exception Misc.Fatal_error -> true
  in
  Format.pp_print_flush Format.err_formatter ();
  Format.pp_set_formatter_output_functions Format.err_formatter print flush;
  assert gc_rootx2_has_no_join;
  (* The type of a narrow integer chunk has the width of its extension, and the
     chunk is the one that [memory_chunk_of_extension] gives back. *)
  List.iter
    (fun (chunk : Cmm.memory_chunk) ->
      match Cmm.extension_of_memory_chunk chunk with
      | None -> failwith "a narrow integer chunk has no extension"
      | Some (width, signedness) ->
        assert (
          Cmm.equal_machtype
            (Cmm.machtype_of_memory_chunk chunk)
            [| Naked_int (Narrow width) |]);
        assert (Cmm.memory_chunk_of_extension width signedness = chunk))
    [ Cmm.Byte_unsigned;
      Cmm.Byte_signed;
      Cmm.Sixteen_unsigned;
      Cmm.Sixteen_signed;
      Cmm.Thirtytwo_unsigned;
      Cmm.Thirtytwo_signed ];
  print_endline "OK"
