(* Exported functions of [Ctype] that the type checker doesn't call, or not in
   these states, so no source program tests them. *)

open Types

let () = ignore Printtyp.type_expr

let section name = Printf.printf "== %s\n" name

let bool b = if b then "true" else "false"

let typecheck src =
  let lexbuf = Lexing.from_string src in
  Location.init lexbuf "test.ml";
  let str = Parse.implementation lexbuf in
  let _, _, _, _, _, env =
    Typemod.type_structure (Lazy.force Env.initial) str
  in
  env

let env =
  typecheck "type t = int type 'a u = 'a list class c = object method m = 1 end"

let lookup name =
  fst (Env.lookup_type ~loc:Location.none (Longident.Lident name) env)

let type_to_string ty = Format.asprintf "%a" Printtyp.type_expr ty

let value = Jkind.Builtin.value ~why:(Unknown "ctype_api_test")

let () =
  section "mark_persistent_in_quotations";
  (* Types defined before the mark may be used inside quotations. *)
  let t = lookup "t" in
  Printf.printf "t before: %s\n"
    (bool (Env.path_is_persistent_in_quotations env t));
  let env' = Ctype.mark_persistent_in_quotations env in
  Printf.printf "t after: %s\n"
    (bool (Env.path_is_persistent_in_quotations env' t))

let () =
  section "with_local_level_iter_if_principal";
  (* [post] is applied to each returned element only in principal mode. *)
  let run principal =
    let old = !Clflags.principal in
    Clflags.principal := principal;
    Fun.protect
      ~finally:(fun () -> Clflags.principal := old)
      (fun () ->
        let posted = ref [] in
        let r =
          Ctype.with_local_level_iter_if_principal
            (fun () -> "result", [1; 2])
            ~post:(fun x -> posted := x :: !posted)
        in
        Printf.printf "principal %s: %s, post applied to [%s]\n"
          (bool principal) r
          (String.concat "; " (List.rev_map string_of_int !posted)))
  in
  run false;
  run true

let () =
  section "remove_object_name";
  let named ty =
    match get_desc ty with
    | Tobject (_, nm) -> bool (Option.is_some !nm)
    | _ -> "not an object"
  in
  let obj =
    Btype.newgenty (Tobject (Btype.newgenty Tnil, ref (Some (lookup "c", []))))
  in
  Printf.printf "named before: %s\n" (named obj);
  Ctype.remove_object_name obj;
  Printf.printf "named after: %s\n" (named obj);
  (* A type constructor has no object name to remove. *)
  let t = Ctype.newconstr (lookup "t") [] in
  Ctype.remove_object_name t;
  Printf.printf "constructor: %s\n" (type_to_string t)

let () =
  section "new_local_jkind";
  let decl = Ctype.new_local_jkind () in
  Printf.printf "default location is none: %s\n"
    (bool (decl.jkind_loc = Location.none))

let () =
  section "apply";
  let a = Ctype.newvar value in
  let body = Ctype.newconstr Predef.path_list [a] in
  Printf.printf "('a list) [int]: %s\n"
    (type_to_string (Ctype.apply env [a] body [Predef.type_int]));
  Printf.printf "('a list) []: %s\n"
    (match Ctype.apply env [a] body [] with
    | ty -> type_to_string ty
    | exception Ctype.Cannot_apply -> "Cannot_apply");
  (* The arguments must unify with the parameters. *)
  let a = Ctype.newvar value in
  let pair = Ctype.newty (Ttuple [None, a; None, a]) in
  Printf.printf "(fun 'a 'a -> 'a * 'a) [int; string]: %s\n"
    (match
       Ctype.apply env [a; a] pair [Predef.type_int; Predef.type_string]
     with
    | ty -> type_to_string ty
    | exception Ctype.Cannot_apply -> "Cannot_apply")

let () =
  section "expand_head_once";
  let ty = Ctype.newconstr (lookup "u") [Ctype.newconstr (lookup "t") []] in
  Printf.printf "%s expands once to %s\n" (type_to_string ty)
    (type_to_string (Ctype.expand_head_once env ty))

let () =
  section "mk_jkind_context";
  let context = Ctype.mk_jkind_context env (fun _ -> None) in
  let found p =
    match context.lookup_type p with Some _ -> "found" | None -> "not found"
  in
  Printf.printf "t: %s\n" (found (lookup "t"));
  Printf.printf "unbound: %s\n" (found (Path.Pident (Ident.create_local "v")))

let () =
  section "occur_in";
  let a = Ctype.newvar value and b = Ctype.newvar value in
  let ty = Ctype.newconstr Predef.path_list [a] in
  Printf.printf "'a in 'a list: %s\n" (bool (Ctype.occur_in env a ty));
  Printf.printf "'b in 'a list: %s\n" (bool (Ctype.occur_in env b ty))

let () =
  section "equal";
  (* Lists of different lengths are not equal. *)
  (* CR-someday: [Ctype.equal] should raise [Equality] here, but raises its
     internal [Equality_trace] exception. *)
  Printf.printf "[int] = []: %s\n"
    (match Ctype.equal env false [Predef.type_int] [] with
    | () -> "equal"
    | exception Ctype.Equality _ -> "not equal (Equality)"
    | exception _ -> "not equal (another exception)")

let () =
  section "arity";
  let arrow a b =
    Ctype.newty
      (Tarrow
         ( (Nolabel, Mode.With_locality.legacy, Mode.With_locality.legacy),
           a,
           b,
           Types.commu_ok ))
  in
  let int = Predef.type_int in
  Printf.printf "int: %d\n" (Ctype.arity int);
  Printf.printf "int -> int -> int: %d\n"
    (Ctype.arity (arrow int (arrow int int)))

let () =
  section "unalias";
  (* [unalias] copies an object type, replacing an abstract row by a fresh
     variable and keeping a universal row variable. *)
  let env = typecheck "type p = private < m : int; .. >" in
  let p = fst (Env.lookup_type ~loc:Location.none (Longident.Lident "p") env) in
  let obj = Ctype.expand_head env (Ctype.newconstr p []) in
  Printf.printf "private row: %s\n" (type_to_string (Ctype.unalias obj));
  let univar = Btype.newgenty (Tunivar { name = Some "r"; jkind = value }) in
  let obj =
    Btype.newgenty
      (Tobject
         ( Btype.newgenty (Tfield ("m", field_public, Predef.type_int, univar)),
           ref None ))
  in
  let row ty =
    match get_desc ty with
    | Tobject (fi, _) ->
      let rec last ty =
        match get_desc ty with Tfield (_, _, _, r) -> last r | _ -> ty
      in
      last fi
    | _ -> ty
  in
  Printf.printf "universal row kept: %s\n"
    (bool (eq_type (row (Ctype.unalias obj)) univar))

let () =
  section "cross_right";
  (* [int] crosses every axis, a type variable of kind [value] none. *)
  let m = Mode.With_regionality.(disallow_left legacy) in
  let ceil m = Mode.With_regionality.zap_to_ceil m in
  let a = Ctype.newvar value in
  Printf.printf "int: %s\n"
    (if ceil (Ctype.cross_right env Predef.type_int m) = ceil m
     then "unchanged"
     else "changed");
  Printf.printf "'a: %s\n"
    (if ceil (Ctype.cross_right env a m) = ceil m
     then "unchanged"
     else "changed")
