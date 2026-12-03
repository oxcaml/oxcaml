(* Polymorphic variant types whose row fields are shared or linked, built by
   hand: [Btype.copy_row] with [keep] shares the extension of each [Reither]
   field of the copy with the original field, and unification links fields to
   others. (Copies sharing fields also share their row variable, so the
   compiler doesn't compare their fields.) *)

open Test_util

let env = Lazy.force Env.initial

(* A field and a copy sharing its extension are the same field: unifying two
   variant types made of them (with different row variables) leaves the field
   as it is, rather than conjoining the two lists of argument types. *)
let () =
  let a = var () and b = var () in
  let f = Types.rf_either [a] ~no_arg:false ~matched:false in
  let f' = Types.rf_either [b] ~use_ext_of:f ~no_arg:false ~matched:false in
  let more () = Ctype.newvar (Jkind.Builtin.value ~why:Row_variable) in
  let t1 = variant ~more:(more ()) ["A", f] in
  let t2 = variant ~more:(more ()) ["A", f'] in
  Printf.printf "unify [< `A of 'a ] with its copy [< `A of 'b ]: %b\n"
    (unifies env t1 t2);
  Printf.printf "  'a and 'b unified: %b\n" (Types.eq_type a b)

(* A tag absent from both a pattern and a subject doesn't prevent the pattern
   from being more general. The pattern is not generic, so [is_moregeneral]
   doesn't copy it, and its absent field is a field linked to [Rabsent]. *)
let () =
  let absent () =
    let f = Types.rf_either [] ~no_arg:true ~matched:false in
    Types.link_row_field_ext ~inside:f Types.rf_absent;
    f
  in
  let a_but_not_b () = variant ["A", Types.rf_present None; "B", absent ()] in
  Printf.printf "is_moregeneral [ `A ] [ `A ] (`B absent from both): %b\n"
    (Ctype.is_moregeneral env true (a_but_not_b ()) (a_but_not_b ()))
