(* The explanations that kind errors give for where a kind comes from
   ([Jkind.format_history]), for the creation reasons that no source program in
   the testsuite prints. Some of them can't be reached from source programs
   (they say "Please notify the Jane Street compilers group"); the others need
   unusual programs. Each reason should be explained by its message. *)

module H = Jkind.History

(* Link the printers that [Jkind] calls through references. *)
let () = ignore Printtyp.type_expr

let env = Lazy.force Env.initial

let t = Path.Pident (Ident.create_local "t")

let id name = Ident.create_local name

let cases : (string * H.creation_reason) list =
  [ "Record_functional_update", Concrete_creation Record_functional_update;
    "Idx_element", Concrete_creation Idx_element;
    "Typing_recovery", Concrete_creation Typing_recovery;
    "legacy Wildcard", Concrete_legacy_creation Wildcard;
    "legacy Unification_var", Concrete_legacy_creation Unification_var;
    "Jkind_declaration", Annotated (Jkind_declaration t, Location.none);
    "Initial_typedecl_env", Any_creation Initial_typedecl_env;
    "any Wildcard", Any_creation Wildcard;
    "any Unification_var", Any_creation Unification_var;
    "any Dummy_jkind", Any_creation Dummy_jkind;
    "Type_expression_call", Any_creation Type_expression_call;
    (* CR-someday lwhite: this message isn't a sentence after "because". *)
    "Inside_of_Tarrow", Any_creation Inside_of_Tarrow;
    (* The position of a type argument is only given when there are several. *)
    ( "any Type_argument 1/3",
      Any_creation (Type_argument { parent_path = t; position = 1; arity = 3 })
    );
    "Inside_quote", Any_creation Inside_quote;
    "Evaluated_quote", Any_creation Evaluated_quote;
    "Old_style_unboxed_type", Any_creation Old_style_unboxed_type;
    "immediate Primitive", Immediate_creation (Primitive (id "imm"));
    ( "immediate_or_null Primitive",
      Immediate_or_null_creation (Primitive (id "imm_or_null")) );
    "scannable Dummy_jkind", Scannable_creation Dummy_jkind;
    "value_or_null Primitive", Value_or_null_creation (Primitive (id "von"));
    (* CR-someday lwhite: this message isn't a sentence after "because". *)
    "Separability_check", Value_or_null_creation Separability_check;
    "V1_safety_check", Value_or_null_creation V1_safety_check;
    "Probe", Value_or_null_creation Probe;
    "Recmod_fun_arg", Value_or_null_creation Recmod_fun_arg;
    (* CR-someday lwhite: "idx or mut_idx" should be "idx_imm or idx_mut", as in
       the message for [Idx_element]. *)
    "Idx_base", Value_or_null_creation Idx_base;
    ( "value_or_null Type_argument 2/3",
      Value_or_null_creation
        (Type_argument { parent_path = t; position = 2; arity = 3 }) );
    ( "value Type_argument 11/12",
      Value_creation
        (Type_argument { parent_path = t; position = 11; arity = 12 }) );
    ( "Imported_type_argument 3/4",
      Imported_type_argument { parent_path = t; position = 3; arity = 4 } );
    "Class_let_binding", Value_creation Class_let_binding;
    "Row_variable", Value_creation Row_variable;
    "Tfield", Value_creation Tfield;
    "Tnil", Value_creation Tnil;
    "Debug_printer_argument", Value_creation Debug_printer_argument;
    "Unknown", Value_creation (Unknown "some explanation");
    "Array_type_kind", Value_creation Array_type_kind;
    ( "Missing_cmi",
      Missing_cmi (Path.Pdot (Path.Pident (Ident.create_persistent "Foo"), "t"))
    );
    "Abbreviation", Abbreviation ]

(* Wide enough for every message to be on one line after the intro. *)
let print (name, reason) =
  let jk = H.update_reason (Jkind.Builtin.value ~why:Boxed) reason in
  let intro = Format_doc.dprintf "The kind of x is value" in
  Format.printf "%s:@.  @[<v>%a@]@.@." name
    (Format_doc.compat (Jkind.format_history ~intro env))
    jk

let () =
  Format.set_margin 200;
  List.iter print cases
