(* Checks that the generic functions ([caml_curry], [caml_apply]) do not depend
   on the class of a value: a function on integers and a polymorphic function
   share them. *)

module Stub_type = Cmm_helpers.Stub_type

let curry_name args result =
  (Cmm_helpers.curry_function_sym (Lambda.Curried { nlocal = 0 }) args result)
    .sym_name

let () =
  List.iter
    (fun cls ->
      match Stub_type.of_machtype_component (Val cls) with
      | Val -> ()
      | Naked_int64 | Float | Float32 | Vec128 | Vec256 | Vec512 | Mask ->
        failwith
          (Format.asprintf "val[%a] is not a [Val] in a generic function"
             Scannable.Class.print cls))
    Scannable.Class.all;
  let polymorphic = curry_name [Cmm.typ_val; Cmm.typ_val] Cmm.typ_val in
  List.iter
    (fun cls ->
      let ty = Cmm.machtype_of_scannable_class cls in
      assert (String.equal polymorphic (curry_name [ty; ty] ty)))
    Scannable.Class.all;
  let on_naked_ints =
    curry_name [Cmm.typ_naked_int; Cmm.typ_naked_int] Cmm.typ_naked_int
  in
  assert (not (String.equal polymorphic on_naked_ints));
  Printf.printf "%s\n%s\n" polymorphic on_naked_ints
