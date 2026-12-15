(* The two instruction selectors join types in different places. The default one
   converts the Cmm types of two branches to register types and joins those
   ([Reg_type.lub_component]). The one under [-use-ssa] joins the Cmm types
   ([Cmm.lub_component]) and converts the result. A register type decides
   whether the GC scans the register, so the two must agree. *)

(* Every Cmm type, with the type of the register that holds it. *)
let components : (Cmm.machtype_component * Reg_type.t) list =
  [ Val, Gc_root;
    Addr, Derived_heap_pointer;
    Int, Bits64;
    Static_block, Static_block;
    Code_pointer, Code_pointer;
    Out_of_heap_data_pointer, Out_of_heap_data_pointer;
    Float, Float;
    Vec128, Vec128;
    Vec256, Vec256;
    Vec512, Vec512;
    Mask, Mask;
    Float32, Float32 ]

(* Fails to compile when [Cmm.machtype_component] gets a constructor, as a
   reminder to add it to [components]. *)
let _all_listed (component : Cmm.machtype_component) =
  match component with
  | Val | Addr | Int | Static_block | Code_pointer | Out_of_heap_data_pointer
  | Float | Vec128 | Vec256 | Vec512 | Mask | Float32 ->
    ()

let to_string component =
  Format.asprintf "%a" Printcmm.machtype_component component

(* [Reg_type.lub_component] reports two types that have no join with
   [Misc.fatal_errorf], which prints to the standard error. *)
let has_no_join reg_type1 reg_type2 =
  let print, flush =
    Format.pp_get_formatter_output_functions Format.err_formatter ()
  in
  Format.pp_set_formatter_output_functions Format.err_formatter
    (fun _ _ _ -> ())
    (fun () -> ());
  let result =
    match Reg_type.lub_component reg_type1 reg_type2 with
    | (_ : Reg_type.t) -> false
    | exception Misc.Fatal_error -> true
  in
  Format.pp_set_formatter_output_functions Format.err_formatter print flush;
  result

let () =
  List.iter
    (fun (component, expected) ->
      let reg_type = Reg_type.of_cmm_component component in
      if not (Reg_type.equal reg_type expected)
      then
        Misc.fatal_errorf "%s converts to %s, not to %s" (to_string component)
          (Reg_type.to_string reg_type)
          (Reg_type.to_string expected))
    components

let () =
  let joins = ref 0 in
  List.iter
    (fun (a, reg_type_a) ->
      List.iter
        (fun (b, reg_type_b) ->
          match Cmm.lub_component_opt a b with
          | None ->
            if not (has_no_join reg_type_a reg_type_b)
            then
              Misc.fatal_errorf
                "%s and %s have no join, but their register types have one"
                (to_string a) (to_string b)
          | Some lub ->
            incr joins;
            let converted_lub = Reg_type.of_cmm_component lub in
            let lub_of_converted =
              Reg_type.lub_component reg_type_a reg_type_b
            in
            if not (Reg_type.equal converted_lub lub_of_converted)
            then
              Misc.fatal_errorf
                "%s and %s: their join %s converts to %s, but their register \
                 types join to %s"
                (to_string a) (to_string b) (to_string lub)
                (Reg_type.to_string converted_lub)
                (Reg_type.to_string lub_of_converted))
        components)
    components;
  (* [Val], [Addr], [Int], [Static_block] and [Out_of_heap_data_pointer] all
     join with each other, and each of the seven other types only with
     itself. *)
  assert (!joins = (5 * 5) + 7);
  (* [Gc_rootx2] has no Cmm type, and joins with nothing. *)
  assert (has_no_join Gc_rootx2 Gc_rootx2)
