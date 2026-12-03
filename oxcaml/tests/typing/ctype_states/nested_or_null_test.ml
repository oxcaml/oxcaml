(* [Ctype.get_unboxed_type_representation] unwraps one [or_null], but not
   two: a nested [or_null] is ill-kinded, but [Typecore.type_approx] can
   build one (see [Ctype.unwrapped_type_expr]). Unwrapping then stops, and
   the result is the type before the last unwrapping, together with the
   outer [or_null] (as when the declaration of the payload is missing). This
   records the current behaviour; what the fallback should be is described
   in [Ctype.unwrapped_type_expr]. *)

let () = ignore Printtyp.type_expr

let () =
  let env = Lazy.force Env.initial in
  let or_null ty = Ctype.newconstr Predef.path_or_null [ ty ] in
  let show ty =
    match Ctype.get_unboxed_type_representation env ty with
    | Ok { ty = ty'; or_null; _ } ->
      Printf.printf "%s: %s%s\n"
        (Format.asprintf "%a" Printtyp.type_expr ty)
        (Format.asprintf "%a" Printtyp.type_expr ty')
        (if Option.is_some or_null then ", under or_null" else "")
    | Error _ -> print_endline "error"
  in
  show (or_null Predef.type_int);
  show (or_null (or_null Predef.type_int))
