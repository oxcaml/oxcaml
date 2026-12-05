(* [Out_type]'s printers on states that the type checker builds only
   transiently, or that other users of [Out_type] can build: rows of objects
   being defined, declarations whose variant is named after themselves, layouts
   of sort variables inside boxes, internal names out of their scope, and paths
   that are ambiguous with those of an opened functor application. *)

let () = ignore Printtyp.type_expr

let typecheck ?(env = Lazy.force Env.initial) src =
  let lexbuf = Lexing.from_string src in
  Location.init lexbuf "test.ml";
  let str = Parse.implementation lexbuf in
  let _, sg, _, _, _, env = Typemod.type_structure env str in
  sg, env

let newty = Btype.newgenty

let var name = newty (Tvar { name; jkind = Jkind.Builtin.value ~why:Univar })

(* The fields of an object are printed without its private ones, as the private
   methods of a class are not part of the type of its objects; the variables of
   a private field are not printed, so they take no name. *)
let () =
  let row =
    newty
      (Tfield
         ( "p",
           Types.field_private (),
           var (Some "a"),
           newty (Tfield ("m", Types.field_public, var None, var None)) ))
  in
  Format.printf "row with a private field: %a@." Printtyp.type_expr row

(* A declaration whose variant is named after itself is printed with the
   variant, not as an abbreviation of itself. [Env] names the variants of module
   components after their paths in this way. *)
let () =
  let sg, env = typecheck "type t = [ `A | `B ]" in
  match sg with
  | [Sig_type (id, decl, rs, _)] ->
    Btype.set_static_row_name decl (Pident id);
    Out_type.wrap_printing_env ~error:false env (fun () ->
        Format.printf "variant named after itself: %a@."
          (Format_doc.compat !Oprint.out_sig_item)
          (Out_type.tree_of_type_declaration id decl rs))
  | _ -> assert false

(* Sort variables are printed with a number that depends on what was printed
   before: print ['s] instead. *)
let erase_var_numbers s =
  let prefix = "'_representable_layout_" in
  let n = String.length prefix in
  let b = Buffer.create (String.length s) in
  let rec go i =
    if i < String.length s
    then
      if i + n <= String.length s && String.sub s i n = prefix
      then begin
        Buffer.add_string b "'s";
        let j = ref (i + n) in
        while !j < String.length s && '0' <= s.[!j] && s.[!j] <= '9' do
          incr j
        done;
        go !j
      end
      else begin
        Buffer.add_char b s.[i];
        go (i + 1)
      end
  in
  go 0;
  Buffer.contents b

(* The layouts of boxes of sort variables are built by the type checker's
   inference, never written: a box is addressable, so [addressable] adds nothing
   to it. *)
let () =
  let module L = Jkind_types.Layout in
  let max = Jkind_types.Scannable_axes.max in
  let var () = Jkind.Sort.of_var (Jkind.Sort.new_var ~level:1) in
  let env = Lazy.force Env.initial in
  List.iter
    (fun (name, (l : Jkind.Sort.t L.t)) ->
      let jkind = Jkind.set_layout (Jkind.Builtin.value ~why:Boxed) l in
      Format.printf "%s: %s@." name
        (erase_var_numbers
           (Format.asprintf "%a"
              (Format_doc.compat !Oprint.out_jkind)
              (Out_type.out_jkind_of_jkind env jkind))))
    [ "'s box", L.Box (L.Sort (var (), max), max);
      "'s box addressable", L.Addressable (L.Box (L.Sort (var (), max), max)) ]

(* Internal names are explained by the types they name in the environment: one
   that is not in the environment is not explained. *)
let () =
  let in_scope = Ident.create_local "$a" in
  let out_of_scope = Ident.create_local "$b" in
  let decl =
    Ctype.new_local_type (Existential "E") (Jkind.Builtin.value ~why:Boxed)
  in
  let env = Env.add_type ~check:false in_scope decl (Lazy.force Env.initial) in
  Out_type.Internal_names.reset ();
  Out_type.Internal_names.add (Pident in_scope);
  Out_type.Internal_names.add (Pident out_of_scope);
  Format.printf "explanations:%a@."
    (Format_doc.compat (fun ppf () ->
         Out_type.Internal_names.print_explanations env ppf))
    ();
  Out_type.Internal_names.reset ()

(* A type constructor out of scope is printed by its name, under -short-paths,
   even when that name is ambiguous between a type in scope and one of an opened
   functor application (as signatures can open). *)
let () =
  let _, env =
    typecheck
      "module F (X : sig end) = struct type t = A end\n\
       module X = struct end\n\
       type t = B"
  in
  let lid =
    Longident.Lapply
      ( Location.mknoloc (Longident.Lident "F"),
        Location.mknoloc (Longident.Lident "X") )
  in
  let _, _, env =
    Env.open_signature ~used_slot:(ref false) ~loc:Location.none ~toplevel:false
      Fresh (Location.mknoloc lid) env
  in
  let ty =
    newty (Tconstr (Pident (Ident.create_local "t"), [], ref Types.Mnil))
  in
  Clflags.real_paths := false;
  Fun.protect
    ~finally:(fun () -> Clflags.real_paths := true)
    (fun () ->
      Out_type.wrap_printing_env ~error:false env (fun () ->
          Format.printf "out of scope, ambiguous: %a@." Printtyp.type_expr ty))
