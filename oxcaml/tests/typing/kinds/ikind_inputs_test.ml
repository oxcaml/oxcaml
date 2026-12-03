(* [Ikind] functions given inputs that the type checker does not give them. *)

(* Link the printers that [Jkind] calls through references. *)
let () = ignore Printtyp.type_expr

let section name = Printf.printf "== %s\n" name

(* Type-check [src], returning the extended environment. *)
let typecheck src =
  let lexbuf = Lexing.from_string src in
  Location.init lexbuf "test.ml";
  let str = Parse.implementation lexbuf in
  let _, _, _, _, _, env =
    Typemod.type_structure (Lazy.force Env.initial) str
  in
  env

(* Print as an error message would be: in a vertical box, with a margin of
   78. *)
let to_lines pp x =
  let b = Buffer.create 80 in
  let ppf = Format.formatter_of_buffer b in
  Format.pp_set_margin ppf 78;
  Format.fprintf ppf "@[<v>%a@]@?" (Format_doc.compat pp) x;
  Buffer.contents b

(* [check_type_decl_bound] checks [actual], the kind of [decl], against [bound].
   When that fails, it looks for the causes by recomputing the kind of [decl]'s
   right-hand side. Here [actual] is not the kind of the right-hand side, [int],
   which is within [bound]: no cause is found, and the error is [Jkind]'s. *)
let () =
  section "check_type_decl_bound with an [actual] above the right-hand side";
  let env = typecheck "type t = int" in
  let _, decl = Env.find_type_by_name (Longident.Lident "t") env in
  match
    Ikind.check_type_decl_bound ~type_equal:(Ctype.type_equal env)
      ~context:(Ctype.mk_jkind_context_always_principal env)
      env ~decl
      ~actual:(Jkind.Builtin.mutable_data ~why:Boxed)
      ~bound:(Jkind.Builtin.immutable_data ~why:Boxed)
  with
  | Ok () -> print_endline "ok"
  | Error (Mode_crossing_error _) -> print_endline "mode crossing error"
  | Error (Jkind_error _ as err) ->
    print_string
      (to_lines (Ikind.report_subjkind_error_with_name ~name:"t" env) err);
    print_newline ()

(* [substitute_decl_ikind_with_lookup] inlines the type functions that
   [lookup_type] gives for the atoms of an ikind, but not within their own
   bodies. *)
let () =
  section "substitute_decl_ikind_with_lookup with a recursive type function";
  let p = Path.Pident (Ident.create_local "p") in
  let a = Btype.newgenvar (Jkind.Builtin.value ~why:Boxed) in
  let p_of_a = Btype.newgenty (Tconstr (p, [a], ref Types.Mnil)) in
  let atom =
    Types.Ldd.node_of_var (Types.Ldd.rigid (Types.Rigid_name.atomic p 0))
  in
  let lookup_type path : Subst.Ikind_substitution.type_lookup_result =
    if Path.same path p then Lookup_type_fun ([a], p_of_a) else Lookup_identity
  in
  match
    Ikind.substitute_decl_ikind_with_lookup ~lookup_type
      ~lookup_jkind:(fun _ -> Lookup_jkind_identity)
      (Constructor_ikind { base = atom; coeffs = [||] })
  with
  | No_constructor_ikind reason -> print_endline reason
  | Constructor_ikind { base; coeffs } ->
    let equal x y =
      Types.Ldd.leq_with_reason x y = [] && Types.Ldd.leq_with_reason y x = []
    in
    Printf.printf "base unchanged: %b, coeffs: %d\n" (equal base atom)
      (Array.length coeffs)
