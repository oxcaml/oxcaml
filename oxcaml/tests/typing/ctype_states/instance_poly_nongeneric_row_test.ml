(* [Ctype.instance_poly] on a polymorphic variant that mentions a bound
   univar: the instance gets a fresh row variable if the variant's row
   variable is generic, and keeps the row variable if it isn't (it is shared
   with types outside the scheme). The compiler only instantiates
   polymorphic types whose rows are generic or univars, so the shared case is
   tested here. *)

open Types

let () = ignore Printtyp.type_expr

let value = Jkind.Builtin.value ~why:(Unknown "instance_poly_test")

let row_variable_kept ~generic_row =
  let a = Btype.newgenty (Tunivar { name = Some "a"; jkind = value }) in
  let more =
    if generic_row then Btype.newgenvar value else Ctype.newvar value
  in
  let row =
    create_row ~fields:[ "A", rf_present (Some a) ] ~more ~closed:false
      ~fixed:None ~name:None
  in
  let variant = Btype.newgenty (Tvariant row) in
  (* ['a. 'a * [> `A of 'a ]] *)
  let scheme = Btype.newgenty (Ttuple [ None, a; None, variant ]) in
  match get_desc (Ctype.instance_poly [ a ] scheme) with
  | Ttuple [ _; (_, variant') ] -> (
    match get_desc variant' with
    | Tvariant row' -> eq_type (row_more row') more
    | _ -> assert false)
  | _ -> assert false

let () =
  Printf.printf "generic row variable kept: %b\n"
    (row_variable_kept ~generic_row:true);
  Printf.printf "non-generic row variable kept: %b\n"
    (row_variable_kept ~generic_row:false)
