(* Checks that erasing the Cmm types of two words to register types and then
   joining them gives the same register type as joining and then erasing, for
   every pair of Cmm types that has a join. Naked integers of any two widths
   join, and all erase to the same register type. *)

let components : Cmm.type_component list =
  List.map (fun cls : Cmm.type_component -> Val cls) Scannable.Class.all
  @ ([ Out_of_heap_data_pointer;
       Addr;
       Naked_int Int64;
       Naked_int Int32;
       Naked_int Int16;
       Naked_int Int8;
       Code_pointer;
       Float;
       Float32;
       Vec128;
       Vec256;
       Vec512;
       Mask ]
      : Cmm.type_component list)

let to_string component = Format.asprintf "%a" Printcmm.typ [| component |]

let erase = Reg_type.of_cmm_component

(* A value or an address derived from one. *)
let is_pointer (component : Cmm.type_component) =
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
            || Cmm.equal_type_component a b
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
            let erased_lub = erase lub in
            let lub_of_erased = Reg_type.lub_component (erase a) (erase b) in
            if not (Reg_type.equal erased_lub lub_of_erased)
            then
              fail "the join %s erases to %s, but the erased types join to %s"
                (to_string lub)
                (Reg_type.to_string erased_lub)
                (Reg_type.to_string lub_of_erased));
          let commuted = Cmm.lub_component_opt b a in
          if not (Option.equal Cmm.equal_type_component lub commuted)
          then fail "the join is not commutative")
        components)
    components;
  (* 18 pointer types, 4 naked integers, and 7 other types that only join with
     themselves. *)
  assert (!joins = (18 * 18) + (4 * 4) + 7);
  print_endline "OK"
