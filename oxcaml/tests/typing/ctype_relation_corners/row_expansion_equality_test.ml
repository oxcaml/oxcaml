(* [Ctype.equal] expands the row of the second type when it is an abbreviation
   of an object or variant type: the type then has the fields of the expansion.
   ([Includecore.type_manifest] used to compare private row types this way,
   after substituting the implementation's type for the abstract row; it now
   compares private object and variant types itself, so the compiler doesn't
   reach this case.) *)

open Test_util

let env =
  typecheck "type o = < m : int; n : bool > type v = [ `A of int | `B ]"

let equal name ty1 ty2 =
  Printf.printf "%s: %b\n" name
    (match Ctype.equal env false [ty1] [ty2] with
     | () -> true
     | exception Ctype.Equality _ -> false)

let () =
  (* [< m : int; o >], with row [o]: its fields are those of [o]. *)
  let m_and_o = obj (field "m" Predef.type_int (constr env "o" [])) in
  equal "< m : int; n : bool > = < m : int; o >" (manifest env "o") m_and_o;
  let m_n_int =
    obj (field "m" Predef.type_int
           (field "n" Predef.type_int (Ctype.newty Tnil)))
  in
  equal "< m : int; n : int > = < m : int; o >" m_n_int m_and_o

let () =
  (* [[ `B | v ]], with row [v]: its tags are those of [v]. *)
  let b_and_v =
    variant ~more:(constr env "v" []) ["B", Types.rf_present None]
  in
  equal "[ `A of int | `B ] = [ `B | v ]" (manifest env "v") b_and_v;
  let a_bool_b =
    variant ["A", Types.rf_present (Some Predef.type_bool);
             "B", Types.rf_present None]
  in
  equal "[ `A of bool | `B ] = [ `B | v ]" a_bool_b b_and_v
