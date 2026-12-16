%{
open! Fexpr

let make_loc (startpos, endpos) =
  Debuginfo.Scoped_location.of_location
    ~scopes:Debuginfo.Scoped_location.empty_scopes
    {
      Location.loc_start = startpos;
      Location.loc_end = endpos;
      Location.loc_ghost = false;
    }

let make_located txt (startpos, endpos) =
  let loc = make_loc (startpos, endpos) in
  { txt; loc }

let make_plain_int = function
  | s, None -> Int64.of_string s |> Int64.to_int
  | _, Some _ ->
    Misc.fatal_errorf "No modifier expected here"

let make_targetint = function
  | s, None -> Int64.of_string s
  | _, Some _ ->
    Misc.fatal_errorf "No modifier expected here"

let make_int8 = function
  | s, Some 's' -> Numeric_types.Int8.of_int @@ int_of_string s
  | _, _ ->
    Misc.fatal_errorf "Expected int8 modifier"

let make_int16 = function
  | s, Some 'S' -> Numeric_types.Int16.of_int @@ int_of_string s
  | _, _ ->
    Misc.fatal_errorf "Expected int16 modifier"

let make_int32 = function
  | s, Some 'l' -> Int32.of_string s
  | _, _ ->
    Misc.fatal_errorf "Expected int32 modifier"

let make_int64 = function
  | s, Some 'L' -> Int64.of_string s
  | _, _ ->
    Misc.fatal_errorf "Expected int64 modifier"

let make_nativeint = function
  | s, Some 'n' -> Int64.of_string s
  | _, _ ->
    Misc.fatal_errorf "Expected nativeint modifier"

let make_float = function
  | s, None | s, Some 's' -> s
  | _, _ ->
    Misc.fatal_errorf "Expected float modifier"

let make_tag ~loc:_ = function
  | s, None -> int_of_string s
  | _, Some _ ->
    Misc.fatal_errorf "No modifier allowed for tags"

let make_const_int (i, m) : const =
  let i' = int_of_string i in
  match m with
  | None -> Tagged_immediate i
  | Some 'i' -> Naked_immediate i
  | Some 'n' -> Naked_nativeint (Int64.of_string i)
  | Some 's' -> Naked_int8 (Numeric_types.Int8.of_int i')
  | Some 'S' -> Naked_int16 (Numeric_types.Int16.of_int i')
  | Some 'l' -> Naked_int32 (Int32.of_string i)
  | Some 'L' -> Naked_int64 (Int64.of_string i)
  | Some c -> Misc.fatal_errorf "Unknown int modifier: %c" c

let make_boxed_const_int (i, m) : static_data =
  match m with
  | None -> Misc.fatal_errorf "Need int modifier for static data"
  | Some 'n' -> Boxed_nativeint (Const (Int64.of_string i))
  | Some 'l' -> Boxed_int32 (Const (Int32.of_string i))
  | Some 'L' -> Boxed_int64 (Const (Int64.of_string i))
  | Some c -> Misc.fatal_errorf "Bad int modifier for static data: %c" c

%}

/* Tokens */

%token AMP   [@symbol "&"]
%token AT    [@symbol "@"]
%token BLANK [@symbol "_"]
%token CARET [@symbol "^"]
%token COLON  [@symbol ":"]
%token COMMA [@symbol ","]
%token DOT   [@symbol "."]
%token EQUAL [@symbol "="]
%token <float * char option> FLOAT
%token <string> IDENT
%token <string * char option> INT
%token LBRACE [@symbol "{"]
%token LBRACK [@symbol "["]
%token LBRACKPIPE [@symbol "[|"]
%token LPAREN [@symbol "("]
%token MINUSGREATER [@symbol "->"]
%token PIPE [@symbol "|"]
%token RBRACE [@symbol "}"]
%token RBRACK [@symbol "]"]
%token QMARK [@symbol "?"]
%token RBRACKPIPE [@symbol "|]"]
%token RPAREN [@symbol ")"]
%token SEMICOLON [@symbol ";"]
%token STAR   [@symbol "*"]
%token<string> STRING
%token<Fexpr.qualname> SYMBOL
%token TILDE [@symbol "~"]
%token EOF

%token KWD_ALWAYS [@symbol "always"]
%token KWD_AND   [@symbol "and"]
%token KWD_ANDWHERE [@symbol "andwhere"]
%token KWD_ANY   [@symbol "any"]
%token KWD_APPLY [@symbol "apply"]
%token KWD_ARRAY [@symbol "array"]
%token KWD_AVAILABLE [@symbol "available"]
%token KWD_BOXED [@symbol "boxed"]
%token KWD_CCALL  [@symbol "ccall"]
%token KWD_MCALL  [@symbol "mcall"]
%token KWD_SELF  [@symbol "self"]
%token KWD_PUBLIC  [@symbol "public"]
%token KWD_CACHED  [@symbol "cached"]
%token KWD_CLOSURE  [@symbol "closure"]
%token KWD_CODE  [@symbol "code"]
%token KWD_DEFAULT [@symbol "default"]
%token KWD_DEFINE_ROOT_SYMBOL [@symbol "define_root_symbol"]
%token KWD_DELETED [@symbol "deleted"]
%token KWD_DEPTH [@symbol "depth"]
%token KWD_DIRECT [@symbol "direct"]
%token KWD_DO_NOT_INLINE [@symbol "do_not_inline"]
%token KWD_DONE  [@symbol "done"]
%token KWD_END   [@symbol "end"]
%token KWD_EXN   [@symbol "exn"]
%token KWD_FAT_PTR [@symbol "fat_ptr"]
%token KWD_FLOAT [@symbol "float"]
%token KWD_FLOAT32 [@symbol "float32"]
%token KWD_FORWARD [@symbol "forward"]
%token KWD_GOTO  [@symbol "goto"]
%token KWD_HCF   [@symbol "halt_and_catch_fire"]
%token KWD_HINT  [@symbol "hint"]
%token KWD_ID    [@symbol "id"]
%token KWD_IMM   [@symbol "imm" ]
%token KWD_IMMUTABLE_UNIQUE [@symbol "immutable_unique"]
%token KWD_IN    [@symbol "in"]
%token KWD_INF   [@symbol "inf"]
%token KWD_INLINE [@symbol "inline"]
%token KWD_INLINED [@symbol "inlined"]
%token KWD_INLINING_STATE [@symbol "inlining_state"]
%token KWD_INT   [@symbol "int"]
%token KWD_INT8  [@symbol "int8"]
%token KWD_INT16 [@symbol "int16"]
%token KWD_INT32 [@symbol "int32"]
%token KWD_INT64 [@symbol "int64"]
%token KWD_INVALID [@symbol "invalid"]
%token KWD_LET   [@symbol "let"]
%token KWD_LOOPIFY [@symbol "loopify"]
%token KWD_MASK [@symbol "mask"]
%token KWD_MUTABLE [@symbol "mutable"]
%token KWD_NATIVEINT [@symbol "nativeint"]
%token KWD_NEEDED_BY_PHANTOM_LET [@symbol "needed_by_phantom_let"]
%token KWD_NEVER  [@symbol "never"]
%token KWD_NEWER_VERSION_OF [@symbol "newer_version_of"]
%token KWD_NOALLOC [@symbol "noalloc"]
%token KWD_NOTRACE [@symbol "notrace"]
%token KWD_NULL [@symbol "null"]
%token KWD_OF     [@symbol "of"]
%token KWD_PHANTOM [@symbol "phantom"]
%token KWD_POISON [@symbol "poison"]
%token KWD_POP    [@symbol "pop"]
%token KWD_PRODUCT   [@symbol "product"]
%token KWD_PUSH   [@symbol "push"]
%token KWD_REC    [@symbol "rec"]
%token KWD_REC_INFO [@symbol "rec_info"]
%token KWD_RET [@symbol "ret"]
%token KWD_REGION [@symbol "region"]
%token KWD_REGULAR [@symbol "regular"]
%token KWD_RERAISE [@symbol "reraise"]
%token KWD_SET_OF_CLOSURES [@symbol "set_of_closures"]
%token KWD_SIZE   [@symbol "size"]
%token KWD_STACK  [@symbol "stack"]
%token KWD_SUCC   [@symbol "succ"]
%token KWD_STUB   [@symbol "stub"]
%token KWD_SWITCH [@symbol "switch"]
%token KWD_TAGGED [@symbol "tagged"]
%token KWD_TAILREC [@symbol "tailrec"]
%token KWD_TUPLED [@symbol "tupled"]
%token KWD_UNIT   [@symbol "unit"]
%token KWD_UNREACHABLE [@symbol "unreachable"]
%token KWD_UNROLL [@symbol "unroll"]
%token KWD_VAL    [@symbol "val"]
%token KWD_VEC128 [@symbol "vec128"]
%token KWD_VEC256 [@symbol "vec256"]
%token KWD_VEC512 [@symbol "vec512"]
%token KWD_WHERE  [@symbol "where"]
%token KWD_WITH   [@symbol "with"]

%token<string> PRIM

%token STATIC_CONST_BLOCK [@symbol "Block"]
%token STATIC_CONST_VALUE_ARRAY [@symbol "Value_array"]
%token STATIC_CONST_INT_ARRAY [@symbol "Int_array"]
%token STATIC_CONST_INT8_ARRAY [@symbol "Int8_array"]
%token STATIC_CONST_INT16_ARRAY [@symbol "Int16_array"]
%token STATIC_CONST_INT32_ARRAY [@symbol "Int32_array"]
%token STATIC_CONST_INT64_ARRAY [@symbol "Int64_array"]
%token STATIC_CONST_NATIVEINT_ARRAY [@symbol "Nativeint_array"]
%token STATIC_CONST_FLOAT_ARRAY [@symbol "Float_array"]
%token STATIC_CONST_FLOAT32_ARRAY [@symbol "Float32_array"]
%token STATIC_CONST_VEC128_ARRAY [@symbol "Vec128_array"]
%token STATIC_CONST_VEC256_ARRAY [@symbol "Vec256_array"]
%token STATIC_CONST_VEC512_ARRAY [@symbol "Vec512_array"]
%token STATIC_CONST_FLOAT_BLOCK [@symbol "Float_block"]
%token STATIC_CONST_EMPTY_ARRAY [@symbol "Empty_array"]

%start flambda_unit
%type <Fexpr.alloc_mode_for_allocations> alloc_mode_for_allocations
%type <Fexpr.variable Fexpr.alloc_mode_for_applications>
  alloc_mode_for_applications
%type <Fexpr.empty_array_kind> empty_array_kind
%type <Fexpr.const> const
%type <Fexpr.continuation> continuation
%type <Fexpr.field_of_block> field_of_block
%type <Fexpr.flambda_unit> flambda_unit
%type <Fexpr.continuation_sort option> continuation_sort
%type <Fexpr.kind_with_subkind> kind_with_subkind
%type <Fexpr.kind_with_subkind list> kinds_with_subkinds
%type <Fexpr.loopify_attribute> loopify
%type <Fexpr.mutability> mutability
%type <Flambda_kind.Naked_number_kind.t> naked_number_kind
%type <Fexpr.named> named
%type <Fexpr.rec_info> rec_info
%type <Fexpr.rec_info> rec_info_atom
%type <Fexpr.special_continuation> special_continuation
%type <Fexpr.static_data> static_data
%type <Fexpr.static_data_binding> static_data_binding
%type <Fexpr.subkind> subkind
%type <Fexpr.kind_with_subkind list> kinds_with_subkinds_nonempty
%type <Fexpr.variable -> Fexpr.static_data> static_data_kind
%type <Fexpr.symbol_binding> symbol_binding
%type <Fexpr.is_cont_recursive> cont_recursive
%%

(* CR-someday lmaurer: Modularize and generally clean up *)

flambda_unit:
  | body = module_
    EOF
    { body }
;

(* XCR lwhite: Probably easier to just use some default names for these
   continuations

   lmaurer: Makes sense. I went with "done" and "error" for the names. *)
module_:
  | body = expr
    { { body } }
;

exn_extra_arg:
  | s = simple; k = kind_with_subkind { s, k }

exn_extra_args:
  | LPAREN; ea = separated_nonempty_list(COMMA, exn_extra_arg); RPAREN
    { ea }

exn_continuation:
  | STAR; cont = continuation; ea = loption(exn_extra_args) { cont, ea }

let_symbol(body):
  | KWD_LET;
    bindings = separated_nonempty_list(KWD_AND, symbol_binding);
    value_slots = with_value_slots_opt;
    KWD_IN; body = body; { { bindings; value_slots; body } }
;

symbol_binding:
  | s = static_data_binding { Data s }
  | code = code { Code code }
  | code_id = deleted_code { Deleted_code code_id }
  | s = static_closure_binding { Closure s }
  | s = static_set_of_closures { Set_of_closures s }
;

deleted_code:
  | KWD_CODE; code_id = code_id; KWD_DELETED { code_id }
;

code:
  | header = code_header;
    params = kinded_args;
    code_vars = option(code_vars);
    ret_arity = return_arity;
    result_mode = boption(KWD_STACK);
    EQUAL; body = expr;
    { let
        recursive, inline, loopify, id, newer_version_of, code_size, is_tupled,
        stub
        =
        header
      in
      let result_mode : alloc_mode_for_return =
        if result_mode then Maybe_alloc_stack else Not_alloc_stack
      in
      let closure_var, region_vars, depth_var =
        match code_vars with
        | Some vars -> vars
        | None ->
          (* If no variables are provided, use their implicit names. *)
          let make name =
            make_located name ($startpos(code_vars), $endpos(code_vars))
          in
          let region_vars : variable alloc_mode_for_applications =
            match result_mode with
            | Not_alloc_stack ->
              Not_alloc_stack { alloc_region = make my_alloc_region }
            | Maybe_alloc_stack ->
              Maybe_alloc_stack
                { alloc_region = make my_alloc_region
                ; region = make my_region
                ; ghost_region = make my_ghost_region }
          in
          make my_closure, region_vars, make my_depth
      in
      { id; newer_version_of; param_arity = None; ret_arity; recursive; inline;
        params_and_body = { params; closure_var; region_vars; depth_var;
                            body };
        code_size; is_tupled; stub; loopify; result_mode;
        (* CR yusumez: parse FDO annotations *)
        fdo_entry_annotation = None; } }
;

code_vars:
  | closure_var = variable;
    region_vars = explicit_alloc_mode_for_applications;
    depth_var = variable;
    { closure_var, region_vars, depth_var }
;

code_header:
  | KWD_CODE;
    recursive = recursive;
    inline = ioption(inline);
    loopify = loopify_opt;
    code_size = ioption(code_size_annotation);
    newer_version_of = ioption(newer_version_of);
    is_tupled = iboption(KWD_TUPLED);
    stub = iboption(KWD_STUB);
    id = code_id;
    { recursive, inline, loopify, id, newer_version_of, code_size, is_tupled,
      stub }
;

newer_version_of:
  | KWD_NEWER_VERSION_OF LPAREN; id = code_id; RPAREN { id };

static_closure_binding:
  | symbol = symbol; EQUAL; fun_decl = fun_decl;
    { { symbol; fun_decl } }
;

static_set_of_closures:
  | KWD_SET_OF_CLOSURES;
    bindings = separated_nonempty_list(KWD_AND, static_closure_binding);
    elements = with_value_slots_opt;
    KWD_END
    { { bindings; elements } }

%inline recursive:
  | { (Nonrecursive : is_recursive) }
  | KWD_REC { (Recursive : is_recursive) }
;

mutability:
  | KWD_MUTABLE { Mutable }
  | KWD_IMMUTABLE_UNIQUE { Immutable_unique }
  | { Immutable }

empty_array_kind:
  | { Values_or_immediates_or_naked_floats }
  | KWD_FLOAT32 { Naked_float32s }
  | KWD_INT { Naked_ints }
  | KWD_INT8 { Naked_int8s }
  | KWD_INT16 { Naked_int16s }
  | KWD_INT32 { Naked_int32s }
  | KWD_INT64 { Naked_int64s }
  | KWD_NATIVEINT { Naked_nativeints }
  | KWD_VEC128 { Naked_vec128s }
  | KWD_VEC256 { Naked_vec256s }
  | KWD_VEC512 { Naked_vec512s }
  | KWD_MASK { Naked_masks }
  | KWD_PRODUCT { Unboxed_products }

alloc_mode_for_allocations:
  | { Heap { alloc_region = make_located my_alloc_region ($startpos, $endpos) } }
  | AMP; alloc_region = variable { Heap { alloc_region } }
  | AMP; alloc_region = variable; AMP; region = variable
    { Local { alloc_region; region } }

explicit_alloc_mode_for_applications:
  | AMP; alloc_region = variable
    { (Not_alloc_stack { alloc_region } : _ alloc_mode_for_applications) }
  | AMP; alloc_region = variable;
    AMP; region = variable;
    AMP;
    ghost_region = variable
    { (Maybe_alloc_stack { alloc_region; region; ghost_region }
       : _ alloc_mode_for_applications) }

alloc_mode_for_applications:
  | { Not_alloc_stack
      { alloc_region = make_located my_alloc_region ($startpos, $endpos) }
    }
  | alloc_mode = explicit_alloc_mode_for_applications { alloc_mode }

prim_param_val:
  | i = IDENT { make_located i ($startpos, $endpos) }
  | i = INT { make_located (fst i) ($startpos, $endpos)}

prim_param:
  | flag = prim_param_val { Labeled (flag, []) }
  | label = prim_param_val; LBRACK;
      subvals = separated_nonempty_list(COMMA, prim_param);
    RBRACK
    { Labeled (label, subvals) }
  | LBRACK; ps = separated_nonempty_list(COMMA, prim_param); RBRACK
    { Anonymous ps }

prim_op:
  | prim = PRIM; ps = pair(DOT, prim_param)*
    { { prim; params = List.map snd ps } }

named:
  | s = simple { Simple s }
  | p = prim_op; args = simple_args { Prim (p, args) }
  | c = fun_decl { Closure c }
  (* CR lmaurer: This strikes me as a bit ugly, but it's necessary because
     [let x = y] could be assigning either a simple or a rec_info. We could
     also give a prefix to depth variables, but there are enough (too many?)
     magic prefixes in the language as is. Could also leave it ambiguous and
     infer from the kind of the variable. *)
  | KWD_REC_INFO; ri = rec_info_atom { Rec_info ri }
;


switch_case:
  | i = tag; MINUSGREATER; ac = apply_cont_expr
    (* CR yusumez: parse branch annotations *)
    { { tag = i; action = Named_cont ac;
        annotations = Branch_annotations.default } }
  | i = tag; MINUSGREATER; b = atomic_body
    (* CR yusumez: parse branch annotations *)
    { { tag = i; action = Inlined_goto b;
        annotations = Branch_annotations.default } }
;

switch:
  | option(PIPE); cs = separated_list(PIPE, switch_case) { cs }
;
naked_number_kind:
  | KWD_IMM { Naked_immediate }
  | KWD_FLOAT { Naked_float }
  | KWD_FLOAT32 { Naked_float32 }
  | KWD_INT8 { Naked_int8 }
  | KWD_INT16 { Naked_int16 }
  | KWD_INT32 { Naked_int32 }
  | KWD_INT64 { Naked_int64 }
  | KWD_NATIVEINT { Naked_nativeint }
  | KWD_VEC128 { Naked_vec128 }
  | KWD_VEC256 { Naked_vec256 }
  | KWD_VEC512 { Naked_vec512 }
  | KWD_MASK { Naked_mask }
;
(*
kind:
  | KWD_VAL { Flambda_kind.value }
  | nnk = naked_number_kind { Flambda_kind.naked_number nnk }
  | KWD_REGION { Flambda_kind.region }
  | KWD_REC_INFO { Flambda_kind.rec_info }
;
*)
kind_with_subkind:
  | nnk = naked_number_kind { Naked_number nnk }
  | subkind = subkind; nullable = nullable { Value (subkind, nullable) }
  | KWD_REGION { Region }
  | KWD_REC_INFO { Rec_info }
;
nullable:
  | { Non_nullable }
  | QMARK { Nullable }
;
kinds_with_subkinds :
  | KWD_UNIT { [] }
  | ks = separated_nonempty_list(STAR, kind_with_subkind) { ks }
;
subkind:
  | KWD_VAL { Anything }
  | KWD_FLOAT KWD_BOXED { Boxed_float }
  | KWD_FLOAT32 KWD_BOXED { Boxed_float32 }
  | KWD_INT32 KWD_BOXED { Boxed_int32 }
  | KWD_INT64 KWD_BOXED { Boxed_int64 }
  | KWD_NATIVEINT KWD_BOXED { Boxed_nativeint }
  | KWD_IMM KWD_TAGGED { Tagged_immediate }
  | KWD_FLOAT; CARET; num_fields = plain_int { Float_block { num_fields } }
  | LBRACK; ctors = ctors; RBRACK
    { let consts, non_consts = ctors in Variant { consts; non_consts; }}
  | KWD_FLOAT KWD_ARRAY { Float_array }
  | KWD_IMM KWD_ARRAY { Immediate_array }
  | KWD_VAL KWD_ARRAY { Value_array }
  | KWD_ANY KWD_ARRAY { Generic_array }
  | KWD_FLOAT32 KWD_ARRAY { Unboxed_float32_array }
  | KWD_INT KWD_ARRAY { Untagged_int_array }
  | KWD_INT8 KWD_ARRAY { Untagged_int8_array }
  | KWD_INT16 KWD_ARRAY { Untagged_int16_array }
  | KWD_INT32 KWD_ARRAY { Unboxed_int32_array }
  | KWD_INT64 KWD_ARRAY { Unboxed_int64_array }
  | KWD_NATIVEINT KWD_ARRAY { Unboxed_nativeint_array }
  | KWD_VEC128 KWD_ARRAY { Unboxed_vec128_array }
  | KWD_VEC256 KWD_ARRAY { Unboxed_vec256_array }
  | KWD_VEC512 KWD_ARRAY { Unboxed_vec512_array }
  | KWD_MASK KWD_ARRAY { Unboxed_mask_array }
  | KWD_PRODUCT KWD_ARRAY { Unboxed_product_array }
;
kinds_with_subkinds_nonempty:
  | sks = separated_nonempty_list(STAR, kind_with_subkind) { sks }
;
(* LR(1) restrictions make this a bit awkward to write *)
ctors:
  | { [], [] }
  | ctors = ctors_nonempty { ctors }
ctors_nonempty:
  | tag = targetint { [ tag ], [] }
  | tag = targetint; PIPE; ctors = ctors_nonempty
      { let (c, nc) = ctors in (tag :: c, nc) }
  | nonconsts = nonconst_ctors_nonempty { [], nonconsts }
nonconst_ctors_nonempty:
  | ctors = separated_nonempty_list(PIPE, nonconst_ctor) { ctors }
;
nonconst_ctor:
  | tag = tag; KWD_OF; kinds = kinds_with_subkinds_nonempty
      { tag, Some kinds }
  | tag = tag; KWD_OF; KWD_ANY { tag, None }
;
return_arity:
  | { None }
  | COLON k = kinds_with_subkinds { Some k }
;

/* expr is staged so that let and where play nicely together. In particular, in
   let ... in ... where, we want the where to be on the inside so that the
   continuation can refer to the let-bound variables (and the defining
   expressions can't refer to continuations anyway); and in where ... where, we
   want both wheres to be at the same level (as it's easier to use parens to
   force them to nest than it is force them to un-nest). The straightforward way
   to achieve this is to have an expression be a let expression or an inner
   expression, and to have where be an inner expression. Then we say that the
   body of a continuation can have let but can't have where (without
   parentheses, that is). Unfortunately, it's hard to say "a let whose body is
   not a where" in a grammar, but we can get close by parameterizing let_expr by
   what nonterminal its body should be. */

expr:
  | l = let_expr(expr) { l }
  | i = inner_expr { i }
;

let_expr(body):
  | KWD_LET l = let_(body) { Let l }
  | ls = let_symbol(body) { Let_symbol ls }
;

inner_expr:
  | w = where_expr { w }
  | s = inlined_expr { s }
;

where_expr:
  | body = inner_expr; KWD_WHERE; recursive = cont_recursive;
    bindings = separated_list(KWD_ANDWHERE, continuation_binding)
    { Let_cont { recursive; body; bindings } }
;

continuation_body:
  | l = let_expr(continuation_body) { l }
  | s = inlined_expr { s }
;

atomic_body:
  | l = let_expr(atomic_body) { l }
  | a = atomic_expr { a }

inlined_expr:
  | a = atomic_expr { a }
  | KWD_SWITCH; scrutinee = simple; cases = switch
    { Switch {scrutinee; cases} }
;

atomic_expr:
  | KWD_HCF { Invalid }
  | KWD_UNREACHABLE { Invalid }
  | KWD_INVALID { Invalid }
  | KWD_GOTO; ac = apply_cont_expr { Apply_cont ac }
  | KWD_APPLY e = apply_expr { Apply e }
  | LPAREN; e = expr; RPAREN { e }
;

let_(body):
  | is_phantom = boption(KWD_PHANTOM);
    bindings = separated_nonempty_list(KWD_AND, let_binding);
(*  CR lwhite: I think this closure elements stuff is a bit of a hangover from
    when closures definitions contained the code as well. I imagine the closures
    used to look like:

    let f a b c =
      ...
    and g x y z =
      ...
    with { i = j; ... } in
    ...

    but now they should probably just look something like:

      let (f', g') = closure({f, g}, {i = j; ...}) in
      ...

    lmaurer: Let_symbol_expr.t still allows code and closure definitions to be
    mutually recursive, though, so we need some syntax that bundles them
    together. Also, several sets of closures can share the same value slots.
 *)
    value_slots = with_value_slots_opt;
    KWD_IN body = body;
    { ({ bindings; value_slots; body; is_phantom } : let_) }
;

let_binding:
  | needed_by_phantom_let = boption(KWD_NEEDED_BY_PHANTOM_LET);
    var = variable EQUAL defining_expr = named
    { { var; defining_expr; needed_by_phantom_let } }
;

with_value_slots_opt:
  | { None }
  | KWD_WITH LBRACE;
      elements = separated_list(SEMICOLON, value_slot);
    RBRACE;
    { Some elements }
;

value_slot:
  | var = value_slot_for_projection; EQUAL; value = simple;
    { { var; value; kind = None } }
  | var = value_slot_for_projection; COLON; kind = naked_number_kind;
    EQUAL; value = simple;
    { { var; value; kind = Some kind } }
;

fun_decl:
  | KWD_CLOSURE; code_id = code_id;
    function_slot = function_slot_opt;
    alloc = alloc_mode_for_allocations;
    { { code_id; function_slot; alloc; } }
;

apply_expr:
  | call_kind_and_alloc_mode = call_kind;
    inlined = option(inlined);
    inlining_state = option(inlining_state);
    func = func_name_with_optional_arities;
    args = simple_args;
    conts = apply_continuations
     { let (func, arities) = func in
       let (r, e) = conts in
       let (call_kind, alloc_mode) = call_kind_and_alloc_mode in {
       func;
          continuation = r;
          exn_continuation = e;
          args = args;
          call_kind;
          alloc_mode;
          inlined;
          inlining_state;
          arities;
          (* CR yusumez: parse FDO counters *)
          callsite_counter = None;
     } }
;

method_kind:
  | KWD_SELF { Call_kind.Method_kind.Self }
  | KWD_PUBLIC { Call_kind.Method_kind.Public }
  | KWD_CACHED { Call_kind.Method_kind.Cached }

call_kind:
  | alloc = alloc_mode_for_applications; { (Function Indirect, alloc) }
  | KWD_DIRECT; LPAREN;
      code_id = code_id;
      function_slot = function_slot_opt;
      alloc = alloc_mode_for_applications;
    RPAREN
    { (Function (Direct { code_id; function_slot; }), alloc) }
  | KWD_CCALL; noalloc = boption(KWD_NOALLOC);
    fat_ptr_arg_starts = loption(fat_ptr_arg_starts);
    alloc = alloc_mode_for_applications
    { (C_call { alloc = not noalloc; fat_ptr_arg_starts }, alloc) }
  | KWD_MCALL LPAREN; kind = method_kind; obj = simple; RPAREN;
      alloc = alloc_mode_for_applications
    { (Method { kind; obj }, alloc) }
;

inline:
  | KWD_INLINE LPAREN KWD_ALWAYS RPAREN { Always_inline }
  | KWD_INLINE LPAREN KWD_AVAILABLE RPAREN { Available_inline }
  | KWD_INLINE LPAREN KWD_NEVER RPAREN { Never_inline }
  | KWD_UNROLL LPAREN; i = plain_int; RPAREN { Inline_attribute.Unroll i }
  | KWD_INLINE LPAREN KWD_DEFAULT RPAREN { Default_inline }

inlined:
  | KWD_INLINED LPAREN KWD_ALWAYS RPAREN { Always_inlined }
  | KWD_INLINED LPAREN KWD_HINT RPAREN { Hint_inlined }
  | KWD_INLINED LPAREN KWD_NEVER RPAREN { Never_inlined }
  | KWD_INLINED LPAREN KWD_FORWARD RPAREN { Forward_inlined }
  | KWD_UNROLL LPAREN; i = plain_int; RPAREN { Unroll i }
  | KWD_INLINED LPAREN KWD_DEFAULT RPAREN { Default_inlined }

inlining_state:
  | KWD_INLINING_STATE LPAREN; depth = inlining_state_depth; RPAREN
    {
      (* CR poechsel: Parse the inlining arguments *)
      { depth }
    }

inlining_state_depth:
  | KWD_DEPTH LPAREN; i = plain_int; RPAREN { i }
;

%inline loopify_opt:
  | { None }
  | KWD_LOOPIFY LPAREN; l = loopify; RPAREN { Some l }
;

loopify:
  | KWD_ALWAYS { Always_loopify }
  | KWD_NEVER { Never_loopify }
  | KWD_DONE { Already_loopified }
  | KWD_DEFAULT KWD_TAILREC { Default_loopify_and_tailrec }
  | KWD_DEFAULT { Default_loopify_and_not_tailrec }
;

result_continuation:
  | c = continuation { Return c }
  | KWD_NEVER { Never_returns }
;

apply_continuations:
  | MINUSGREATER; r = blank_or(result_continuation);
    e = option(apply_exn_continuation)
    { Option.value r ~default:(Return (Special Done)),
      Option.value e ~default:(Special Error, []) }
;

apply_exn_continuation:
  | STAR; BLANK { Special Error, [] }
  | e = exn_continuation { e }
;

apply_cont_expr:
  | cont = continuation; trap_action = option(trap_action); args = simple_args
    { { cont; args; trap_action } }
;

trap_action:
  | KWD_PUSH; LPAREN; exn_handler = continuation; RPAREN { Push { exn_handler } }
  | KWD_POP; LPAREN;
      raise_kind = option(raise_kind); exn_handler = continuation;
    RPAREN
    { Pop { exn_handler; raise_kind } }
;

raise_kind:
  | KWD_REGULAR { Regular }
  | KWD_RERAISE { Reraise }
  | KWD_NOTRACE { No_trace }

cont_recursive:
  | { Nonrecursive }
  | KWD_REC params = kinded_args
    { (Recursive params : Fexpr.is_cont_recursive) }
;

continuation_sort:
  | { None }
  | KWD_EXN { Some Exn }
  | KWD_DEFINE_ROOT_SYMBOL { Some Define_root_symbol }
;

continuation_binding:
  | name = continuation_id; sort = continuation_sort;
    params = kinded_args; EQUAL; handler = continuation_body
    { { name; params; handler; sort } }
;

kinded_args:
  | { [] }
  | LPAREN; vs = separated_nonempty_list(COMMA, kinded_variable); RPAREN { vs }
;

static_data_binding:
  | s = symbol EQUAL sp = static_data
    { { symbol = s; defining_expr = sp } }
;

float: f = FLOAT { make_float f };
int8: i = INT { make_int8 i };
int16: i = INT { make_int16 i };
int32: i = INT { make_int32 i };
int64: i = INT { make_int64 i };
nativeint: i = INT { make_nativeint i };
targetint: i = INT { make_targetint i };

vec128:
| KWD_VEC128 LBRACK; w0 = INT; COLON; w1 = INT; RBRACK
 { Vector_types.Vec128.Bit_pattern.{
     word0 = make_int64 w0;
     word1 = make_int64 w1;
 }}
;
vec256:
| KWD_VEC256 LBRACK; w0 = INT; COLON; w1 = INT;
  COLON; w2 = INT; COLON; w3 = INT; RBRACK
 { Vector_types.Vec256.Bit_pattern.{
     word0 = make_int64 w0;
     word1 = make_int64 w1;
     word2 = make_int64 w2;
     word3 = make_int64 w3;
 }}
;
vec512:
| KWD_VEC512 LBRACK; w0 = INT; COLON; w1 = INT;
  COLON; w2 = INT; COLON; w3 = INT;
  COLON; w4 = INT; COLON; w5 = INT;
  COLON; w6 = INT; COLON; w7 = INT; RBRACK
 { Vector_types.Vec512.Bit_pattern.{
     word0 = make_int64 w0;
     word1 = make_int64 w1;
     word2 = make_int64 w2;
     word3 = make_int64 w3;
     word4 = make_int64 w4;
     word5 = make_int64 w5;
     word6 = make_int64 w6;
     word7 = make_int64 w7;
 }}
;
static_data:
  | STATIC_CONST_BLOCK; m = mutability; tag = tag; LPAREN;
    elements = separated_list(COMMA, field_of_block); RPAREN
    { (Block { tag; mutability = m; elements } : static_data) }
  | f = FLOAT {
    match snd f with
    | None -> Boxed_float (Const (fst f))
    | Some 's' -> Boxed_float32 (Const (fst f))
    | Some c -> Misc.fatal_errorf "Invalid float modifier '%c'" c }
  | i = INT { make_boxed_const_int i }
  | v = variable; COLON; k = static_data_kind { k v }
  | STATIC_CONST_FLOAT_BLOCK; LPAREN;
    fs = separated_list(COMMA, or_variable(float));
    RPAREN
    { Immutable_float_block fs }
  | STATIC_CONST_FLOAT_ARRAY; LBRACKPIPE;
    fs = separated_list(SEMICOLON, or_variable(float));
    RBRACKPIPE
    { Immutable_float_array fs }
  | STATIC_CONST_FLOAT32_ARRAY; LBRACKPIPE;
    fs = separated_list(SEMICOLON, or_variable(float));
    RBRACKPIPE
    { Immutable_float32_array fs }
  | STATIC_CONST_VALUE_ARRAY; LBRACKPIPE;
    fs = separated_list(SEMICOLON, field_of_block);
    RBRACKPIPE
    { Immutable_value_array fs }
  | STATIC_CONST_INT_ARRAY; LBRACKPIPE;
    is = separated_list(SEMICOLON, or_variable(targetint));
    RBRACKPIPE
    { Immutable_int_array is }
  | STATIC_CONST_INT8_ARRAY; LBRACKPIPE;
    is = separated_list(SEMICOLON, or_variable(int8));
    RBRACKPIPE
    { Immutable_int8_array is }
  | STATIC_CONST_INT16_ARRAY; LBRACKPIPE;
    is = separated_list(SEMICOLON, or_variable(int16));
    RBRACKPIPE
    { Immutable_int16_array is }
  | STATIC_CONST_INT32_ARRAY; LBRACKPIPE;
    is = separated_list(SEMICOLON, or_variable(int32));
    RBRACKPIPE
    { Immutable_int32_array is }
  | STATIC_CONST_INT64_ARRAY; LBRACKPIPE;
    is = separated_list(SEMICOLON, or_variable(int64));
    RBRACKPIPE
    { Immutable_int64_array is }
  | STATIC_CONST_NATIVEINT_ARRAY; LBRACKPIPE;
    is = separated_list(SEMICOLON, or_variable(nativeint));
    RBRACKPIPE
    { Immutable_nativeint_array is }
  | STATIC_CONST_VEC128_ARRAY; LBRACKPIPE;
    is = separated_list(SEMICOLON, or_variable(vec128));
    RBRACKPIPE
    { Immutable_vec128_array is }
  | STATIC_CONST_VEC256_ARRAY; LBRACKPIPE;
    is = separated_list(SEMICOLON, or_variable(vec256));
    RBRACKPIPE
    { Immutable_vec256_array is }
  | STATIC_CONST_VEC512_ARRAY; LBRACKPIPE;
    is = separated_list(SEMICOLON, or_variable(vec512));
    RBRACKPIPE
    { Immutable_vec512_array is }
  | STATIC_CONST_EMPTY_ARRAY kind=empty_array_kind { Empty_array kind }
  | s = STRING { Immutable_string s }
;

static_data_kind:
  | KWD_FLOAT KWD_BOXED { fun v -> Boxed_float (Var v) }
  | KWD_FLOAT32 KWD_BOXED { fun v -> Boxed_float32 (Var v) }
  | KWD_INT32 KWD_BOXED { fun v -> Boxed_int32 (Var v) }
  | KWD_INT64 KWD_BOXED { fun v -> Boxed_int64 (Var v) }
  | KWD_NATIVEINT KWD_BOXED { fun v -> Boxed_nativeint (Var v) }
  | KWD_VEC128 KWD_BOXED { fun v -> Boxed_vec128 (Var v) }
  | KWD_VEC256 KWD_BOXED { fun v -> Boxed_vec256 (Var v) }
  | KWD_VEC512 KWD_BOXED { fun v -> Boxed_vec512 (Var v) }

or_variable(cst):
  | c = cst { (Const c : _ Fexpr.or_variable) }
  | v = variable { (Var v : _ Fexpr.or_variable) }

tag:
  tag = INT { make_tag ~loc:(make_loc ($startpos, $endpos)) tag }
;

plain_int:
  i = INT { make_plain_int i }
;

fat_ptr_arg_starts:
  | KWD_FAT_PTR; LPAREN; starts = separated_list(COMMA, plain_int); RPAREN
    { starts }
;

field_of_block:
  | s = symbol { Symbol s }
  | v = variable { Dynamically_computed v }
  | c = const { Const c }
;

kinded_variable:
  | needed_by_phantom_let = boption(KWD_NEEDED_BY_PHANTOM_LET);
    param = variable; kind = kind_with_subkind_opt
    { { param; kind; needed_by_phantom_let } }
;

kind_with_subkind_opt:
  | { None }
  | COLON; kind = kind_with_subkind { Some kind }

simple_args:
  | { [] }
  | LPAREN s = separated_list(COMMA, simple); RPAREN { s }
;

const:
  | c = INT { make_const_int c }
  | f = FLOAT {
    match snd f with
    | None -> Naked_float (fst f)
    | Some 's' -> Naked_float32 (fst f)
    | Some c -> Misc.fatal_errorf "Invalid float modifier '%c'" c }
  | KWD_NULL { Null }
  | KWD_POISON; DOT; k = kind_with_subkind; DOT; s = IDENT { Poison (k, s) }
;

%inline func_name_with_optional_arities:
  | s = ioption(simple) { s, None }
  | LPAREN;
      s = simple; COLON; params_arity = blank_or(kinds_with_subkinds);
      MINUSGREATER; ret_arity = kinds_with_subkinds;
    RPAREN
    { Some s, Some ({ params_arity; ret_arity } : function_arities) }
;

blank_or(a):
  | BLANK { None }
  | a = a { Some a }
;

simple:
  | s = symbol { Symbol s }
  | v = variable { Var v }
  | c = const { Const c }
  | s = simple; TILDE; c = coercion { Coerce (s, c) }
;

coercion:
  | KWD_ID { Id }
  | KWD_DEPTH; from = rec_info; MINUSGREATER; to_ = rec_info
    { Change_depth { from; to_; } }
;

rec_info_atom:
  | i = plain_int { Depth i }
  | KWD_INF { Infinity }
  | KWD_DO_NOT_INLINE { Do_not_inline }
  | dv = variable { Var dv }
  | LPAREN; ri = rec_info; RPAREN { ri }
;

rec_info:
  | ri = rec_info_atom { ri }
  | KWD_SUCC; ri = rec_info_atom { Succ ri }
  | KWD_UNROLL; d = plain_int; ri = rec_info_atom { Unroll (d, ri) }
;

code_id:
  | v = variable { v }
;

code_size:
  | i = plain_int { i }
;

%inline iboption(X):
  | { false }
  | X { true }
;

code_size_annotation:
  | KWD_SIZE LPAREN; size = code_size; RPAREN { size }

function_slot:
  | v = variable { v }
;

function_slot_opt :
  | { None }
  | AT; cid = function_slot { Some cid }
;

symbol:
  | e = SYMBOL { make_located e ($startpos, $endpos) }
;

variable:
  | e = IDENT { make_located e ($startpos, $endpos) }
;

continuation_id :
  | e = IDENT { make_located e ($startpos, $endpos) }
;

continuation:
  | e = continuation_id { Named e }
  | s = special_continuation { Special s }
;

special_continuation:
  | KWD_RET { Done }
  | KWD_EXN { Error }
;

value_slot_for_projection:
  | e = IDENT { make_located e ($startpos, $endpos) }
;

%%
