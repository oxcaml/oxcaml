/**************************************************************************/
/*                                                                        */
/*                                 OCaml                                  */
/*                                                                        */
/*             Xavier Leroy, projet Cristal, INRIA Rocquencourt           */
/*                                                                        */
/*   Copyright 1996 Institut National de Recherche en Informatique et     */
/*     en Automatique.                                                    */
/*                                                                        */
/*   All rights reserved.  This file is distributed under the terms of    */
/*   the GNU Lesser General Public License version 2.1, with the          */
/*   special exception on linking described in the file LICENSE.          */
/*                                                                        */
/**************************************************************************/

/* A simple parser for C-- */

%{
[@@@ocaml.warning "-w-27-33"]

open Cmm
open Parsecmmaux

let rec make_letdef def body =
  match def with
    [] -> body
  | (id, def) :: rem ->
      unbind_ident id;
      Clet(id, def, make_letdef rem body)

let make_switch n selector caselist =
  let index = Array.make n 0 in
  let casev = Array.of_list caselist in
  let dbg = Debuginfo.none in
  let actv =
    Array.make
      (Array.length casev)
      (Cexit(Cmm.Lbl Static_label.fail,[],[]), dbg, Branch_annotations.default)
  in
  for i = 0 to Array.length casev - 1 do
    let (posl, e) = casev.(i) in
    List.iter (fun pos -> index.(pos) <- i) posl;
    actv.(i) <- (e, dbg, Branch_annotations.default)
  done;
  Cswitch(selector, index, actv, dbg)

let access_array base numelt size =
  match numelt with
    Cconst_int (0, _) -> base
  | Cconst_int (n, _) ->
      let dbg = Debuginfo.none in
      Cop(Cadda, [base; Cconst_int(n * size, dbg)], dbg)
  | _ ->
      let dbg = Debuginfo.none in
      Cop(Cadda, [base;
                  Cop(Clsl, [numelt; Cconst_int(Misc.log2 size, dbg)],
                  dbg)],
          dbg)

%}

%token ABSF
%token ADDA
%token ADDF
%token ADDI
%token ADDV
%token ADDR
%token ALIGN
%token ALLOC
%token AND
%token APPLY
%token ASR
%token ASSIGN
%token BYTE
%token CASE
%token CATCH
%token STATIC_BLOCK
%token CODE_POINTER
%token OUT_OF_HEAP_DATA_POINTER
%token COLON
%token DATA
%token DIVF
%token DIVI
%token EOF
%token EQA
%token EQF
%token EQI
%token EXIT
%token EXTCALL
%token FLOAT
%token FLOAT32
%token FLOAT64
%token <string> FLOATCONST
%token FLOATOFINT
%token FUNCTION
%token GEA
%token GEF
%token GEI
%token GLOBAL
%token GTA
%token GTF
%token GTI
%token HALF
%token <string> IDENT
%token IF
%token INT
%token INT32
%token INT64_OF_POINTER
%token <int> INTCONST
%token INTOFFLOAT
%token INTOFVALUE
%token KSTRING
%token LBRACKET
%token LEA
%token LEF
%token LEI
%token LET
%token LETMUT
%token LOAD
%token <Location.t> LOCATION
%token LPAREN
%token LSL
%token LSR
%token LTA
%token LTF
%token LTI
%token MODI
%token MULF
%token MULH
%token MULI
%token NEA
%token NEF
%token NEI
%token NGEF
%token NGTF
%token NLEF
%token NLTF
%token OR
%token PROJ
%token <Lambda.raise_kind> RAISE
%token RBRACKET
%token RPAREN
%token SEQ
%token SIGNED
%token SKIP
%token STAR
%token STORE
%token <string> STRING
%token SUBF
%token SUBI
%token SWITCH
%token TRY
%token UGEI
%token UGTI
%token ULEI
%token ULTI
%token UNIT
%token UNSIGNED
%token VAL
%token VALUEOFINT
%token WHILE
%token WITH
%token XOR
%token ADDRAREF
%token INTAREF
%token FLOATAREF
%token ADDRASET
%token INTASET
%token FLOATASET

%start phrase
%type <Cmm.phrase> phrase

%%

phrase:
    fundecl     { Cfunction $1 }
  | datadecl    { Cdata $1 }
  | EOF         { raise End_of_file }
;
fundecl:
    LPAREN FUNCTION fun_name LPAREN params RPAREN return_type sequence RPAREN
      { List.iter (fun (id, ty) -> unbind_ident id) $5;
        {fun_name = $3; fun_args = $5; fun_body = $8;
         fun_codegen_options =
           if Config.flambda then [
             Reduce_code_size;
             No_CSE;
           ]
           else [ Reduce_code_size ];
         fun_poll = Lambda.Default_poll;
         fun_dbg = debuginfo ();
         fun_ret_type = $7 } }
;
return_type:
    COLON machtype              { $2 }
  |                             { typ_val }
;
fun_name:
    STRING              { Cmm.global_symbol ~ty:typ_code_pointer $1 }
  | IDENT               { Cmm.global_symbol ~ty:typ_code_pointer $1 }
params:
    oneparam params     { $1 :: $2 }
  | /**/                { [] }
;
oneparam:
    IDENT COLON machtype { (bind_ident $1, $3) }
;
machtype:
    UNIT                        { [||] }
  | componentlist               { Array.of_list(List.rev $1) }
;
component:
    VAL                         { Val }
  | ADDR                        { Addr }
  | INT                         { Naked_int }
  | STATIC_BLOCK                { Static_block }
  | CODE_POINTER                { Code_pointer }
  | OUT_OF_HEAP_DATA_POINTER    { Out_of_heap_data_pointer }
  | FLOAT                       { Float }
;
componentlist:
    component                    { [$1] }
  | componentlist STAR component { $3 :: $1 }
;
traps:
    LPAREN INTCONST RPAREN       { List.init $2 (fun i -> Pop (Static_label.of_int_unsafe i)) }
  | /**/                         { [] }
expr:
    INTCONST    { Cconst_int ($1, debuginfo ()) }
  | FLOATCONST  { Cconst_float (float_of_string $1, debuginfo ()) }
  | STRING      { Cconst_symbol
                    (Cmm.global_symbol ~ty:typ_out_of_heap_data_pointer $1,
                     debuginfo ()) }
  | STRING COLON machtype
                { Cconst_symbol (Cmm.global_symbol ~ty:$3 $1, debuginfo ()) }
  | IDENT       { Cvar(find_ident $1) }
  | LBRACKET RBRACKET { Ctuple [] }
  | LPAREN LET letdef sequence RPAREN { make_letdef $3 $4 }
  | LPAREN APPLY location expr exprlist machtype RPAREN
                { Cop(Capply {
                        result_type = $6;
                        region = Lambda.Rc_normal;
                        callees = None;
                        returns = true
                      },
                      $4 :: List.rev $5, debuginfo ?loc:$3 ()) }
  | LPAREN EXTCALL STRING exprlist machtype exttypes_opt RPAREN
               {Cop(Cextcall {func=$3; ty=$5; alloc=false;
                              builtin=false;
                              returns=true;
                              effects=Arbitrary_effects;
                              coeffects=Has_coeffects;
                              ty_args=$6;},
                     List.rev $4, debuginfo ())}
  | LPAREN ALLOC exprlist RPAREN { Cop(Calloc (Cmm.Alloc_mode.Heap,
                                               Cmm.Alloc_block_kind_other),
                                       List.rev $3, debuginfo ()) }
  | LPAREN SUBF expr RPAREN { Cop(Cnegf Float64, [$3], debuginfo ()) }
  | LPAREN SUBF expr expr RPAREN { Cop(Csubf Float64, [$3; $4], debuginfo ()) }
  | LPAREN unaryop expr RPAREN { Cop($2, [$3], debuginfo ()) }
  | LPAREN binaryop expr expr RPAREN { Cop($2, [$3; $4], debuginfo ()) }
  | LPAREN SEQ sequence RPAREN { $3 }
  | LPAREN IF expr expr expr RPAREN
      { Cifthenelse(
              $3,
              debuginfo (), Branch_annotations.default, $4,
              debuginfo (), Branch_annotations.default, $5,
              debuginfo ()) }
  | LPAREN SWITCH INTCONST expr caselist RPAREN { make_switch $3 $4 $5 }
  | LPAREN WHILE expr sequence RPAREN
      {
        let lbl0 = Lambda.next_raise_count () in
        let lbl1 = Lambda.next_raise_count () in
        let body =
          match $3 with
            Cconst_int (x, _) when x <> 0 -> $4
          | _ -> Cifthenelse(
                  $3,
                  debuginfo (), Branch_annotations.default, $4,
                  debuginfo (), Branch_annotations.default,
                             (Cexit(Cmm.Lbl lbl0,[],[])),
                             debuginfo ()) in
        Ccatch(Normal, [{ label = lbl0; params = []; body = Ctuple []; dbg = debuginfo (); is_cold =  false }],
          Ccatch(Recursive,
            [{ label = lbl1; params = []; body = Csequence(body, Cexit(Cmm.Lbl lbl1, [], [])); dbg = debuginfo (); is_cold = false }],
            Cexit(Cmm.Lbl lbl1, [], []))) }
  | LPAREN EXIT traps IDENT exprlist RPAREN
    { Cexit(Cmm.Lbl (find_label $4), List.rev $5, $3) }
  | LPAREN CATCH sequence WITH catch_handlers RPAREN
    { let handlers = $5 in
      List.iter (fun { label = _; params = l; body = _; dbg = _; is_cold = _; } ->
        List.iter (fun (x, _) -> unbind_ident x) l) handlers;
      Ccatch(Recursive, handlers, $3) }
  | EXIT        { Cexit(Cmm.Lbl Static_label.fail,[],[]) }
  | LPAREN TRY machtype sequence WITH bind_ident sequence RPAREN
      { let after_push_k = Lambda.next_raise_count () in
        let after_pop_k = Lambda.next_raise_count () in
        let exn_k = Lambda.next_raise_count () in
        let result = Backend_var.create_local "result" in
        let result' = Backend_var.With_provenance.create result in
        unbind_ident $6;
        ctrywith (
          Ccatch (Normal,
            [{ label = after_push_k;
               params = [];
               body = Ccatch (Normal,
                 [{ label = after_pop_k;
                    params = [result', $3];
                    body = Cvar result;
                    dbg = debuginfo ();
                    is_cold = false }],
                 Cexit (Cmm.Lbl after_pop_k,
                   [$4], (* original try body *)
                   [Pop exn_k]));
               dbg = debuginfo ();
               is_cold = false }],
            Cexit (Cmm.Lbl after_push_k, [], [Push exn_k])),
          exn_k,
          $6, (* exception parameter *)
          [],
          $7, (* exception handler *)
          debuginfo ()) }
  | LPAREN VAL expr expr RPAREN
      { let open Asttypes in
        Cop(Cload {memory_chunk=Word_val;
                   mutability=Mutable;
                   is_atomic=false}, [access_array $3 $4 Arch.size_addr],
          debuginfo ()) }
  | LPAREN ADDRAREF expr expr RPAREN
      { let open Asttypes in
        Cop(Cload {memory_chunk=Word_val;
                   mutability=Mutable;
                   is_atomic=false}, [access_array $3 $4 Arch.size_addr],
          Debuginfo.none) }
  | LPAREN INTAREF expr expr RPAREN
      { let open Asttypes in
        Cop(Cload {memory_chunk=Word_int;
                   mutability=Mutable;
                   is_atomic=false}, [access_array $3 $4 Arch.size_int],
          Debuginfo.none) }
  | LPAREN FLOATAREF expr expr RPAREN
      { let open Asttypes in
        Cop(Cload {memory_chunk=Double;
                   mutability=Mutable;
                   is_atomic=false}, [access_array $3 $4 Arch.size_float],
          Debuginfo.none) }
  | LPAREN ADDRASET expr expr expr RPAREN
      { let open Lambda in
        Cop(Cstore (Word_val, Assignment),
            [access_array $3 $4 Arch.size_addr; $5], Debuginfo.none) }
  | LPAREN INTASET expr expr expr RPAREN
      { let open Lambda in
        Cop(Cstore (Word_int, Assignment),
            [access_array $3 $4 Arch.size_int; $5], Debuginfo.none) }
  | LPAREN FLOATASET expr expr expr RPAREN
      { let open Lambda in
        Cop(Cstore (Double, Assignment),
            [access_array $3 $4 Arch.size_float; $5], Debuginfo.none) }
;
exprlist:
    exprlist expr               { $2 :: $1 }
  | /**/                        { [] }
;
exttypes_opt:
    LBRACKET exttypes RBRACKET  { $2 }
  | /**/                        { [] }
;
exttypes:
    INT exttypes                { let word =
                                    if Arch.size_int = 8 then XInt64 else XInt32
                                  in
                                  word :: $2 }
  | INT32 exttypes              { XInt32 :: $2 }
  | /**/                        { [] }
;
letdef:
    oneletdef                   { [$1] }
  | LPAREN letdefmult RPAREN    { $2 }
;
letdefmult:
    /**/                        { [] }
  | oneletdef letdefmult        { $1 :: $2 }
;
oneletdef:
    IDENT expr                  { (bind_ident $1, $2) }
;
letmutdef:
    oneletmutdef                { [$1] }
  | LPAREN letmutdefmult RPAREN { $2 }
;
letmutdefmult:
    /**/                        { [] }
  | oneletmutdef letmutdefmult  { $1 :: $2 }
;
oneletmutdef:
    IDENT machtype expr         { (bind_ident $1, $2, $3) }
;
chunk:
    UNSIGNED BYTE               { Byte_unsigned }
  | SIGNED BYTE                 { Byte_signed }
  | UNSIGNED HALF               { Sixteen_unsigned }
  | SIGNED HALF                 { Sixteen_signed }
  | UNSIGNED INT32              { Thirtytwo_unsigned }
  | SIGNED INT32                { Thirtytwo_signed }
  | INT                         { Word_int }
  | STATIC_BLOCK                { Word_static_block }
  | CODE_POINTER                { Word_code_pointer }
  | OUT_OF_HEAP_DATA_POINTER    { Word_out_of_heap_data_pointer }
  | ADDR                        { Word_val }
  | FLOAT32                     { Single { reg = Float64 } }
  | FLOAT64                     { Double }
  | FLOAT                       { Double }
  | VAL                         { Word_val }
;
unaryop:
    LOAD chunk                  { Cload {memory_chunk=$2;
                                         mutability=Asttypes.Mutable;
                                         is_atomic=false} }
  | FLOATOFINT                  { Cstatic_cast (Float_of_int64 Float64) }
  | INTOFFLOAT                  { Cstatic_cast (Int64_of_float Float64) }
  | VALUEOFINT                  { Creinterpret_cast Value_of_int64 }
  | INTOFVALUE                  { Creinterpret_cast Int64_of_value }
  | INT64_OF_POINTER            { Creinterpret_cast Int64_of_pointer }
  | RAISE                       { Craise $1 }
  | ABSF                        { Cabsf Float64 }
;
binaryop:
    STORE chunk                 { Cstore ($2, Assignment) }
  | ADDI                        { Caddi }
  | SUBI                        { Csubi }
  | STAR                        { Cmuli }
  | DIVI                        { (Cdivi {signed = true}) }
  | DIVI UNSIGNED               { (Cdivi {signed = false}) }
  | MODI                        { (Cmodi {signed = true}) }
  | MODI UNSIGNED               { (Cmodi {signed = false}) }
  | AND                         { Cand }
  | OR                          { Cor }
  | XOR                         { Cxor }
  | LSL                         { Clsl }
  | LSR                         { Clsr }
  | ASR                         { Casr }
  | EQI                         { Ccmpi Ceq }
  | NEI                         { Ccmpi Cne }
  | LTI                         { Ccmpi Clt }
  | LEI                         { Ccmpi Cle }
  | GTI                         { Ccmpi Cgt }
  | GEI                         { Ccmpi Cge }
  | ULTI                        { Ccmpi Cult }
  | ULEI                        { Ccmpi Cule }
  | UGTI                        { Ccmpi Cugt }
  | UGEI                        { Ccmpi Cuge }
  | ADDA                        { Cadda }
  | ADDV                        { Caddv }
  | ADDF                        { Caddf Float64 }
  | MULF                        { Cmulf Float64 }
  | DIVF                        { Cdivf Float64 }
  | EQF                         { Ccmpf (Float64, CFeq) }
  | NEF                         { Ccmpf (Float64, CFneq) }
  | LTF                         { Ccmpf (Float64, CFlt) }
  | NLTF                        { Ccmpf (Float64, CFnlt) }
  | LEF                         { Ccmpf (Float64, CFle) }
  | NLEF                        { Ccmpf (Float64, CFnle) }
  | GTF                         { Ccmpf (Float64, CFgt) }
  | NGTF                        { Ccmpf (Float64, CFngt) }
  | GEF                         { Ccmpf (Float64, CFge) }
  | NGEF                        { Ccmpf (Float64, CFnge) }
  | MULH                        { (Cmulhi {signed = true}) }
  | MULH UNSIGNED               { (Cmulhi {signed = false}) }
;
sequence:
    expr sequence               { Csequence($1, $2) }
  | expr                        { $1 }
;
caselist:
    onecase sequence caselist   { ($1, $2) :: $3 }
  | /**/                        { [] }
;
onecase:
    CASE INTCONST COLON onecase { $2 :: $4 }
  | CASE INTCONST COLON         { [$2] }
;
bind_ident:
    IDENT                       { bind_ident $1 }
;
datadecl:
    LPAREN datalist RPAREN      { List.rev $2 }
  | LPAREN DATA datalist RPAREN { List.rev $3 }
;
datalist:
    datalist dataitem           { $2 :: $1 }
  | /**/                        { [] }
;
dataitem:
    STRING COLON                { Cdefine_symbol
                                    (Cmm.global_symbol
                                       ~ty:typ_out_of_heap_data_pointer $1) }
  | BYTE INTCONST               { Cint8 $2 }
  | HALF INTCONST               { Cint16 $2 }
  | INT INTCONST                { Cint(Nativeint.of_int $2) }
  | FLOAT FLOATCONST            { Cdouble (float_of_string $2) }
  | ADDR STRING                 { Csymbol_address
                                    (Cmm.global_symbol
                                       ~ty:typ_out_of_heap_data_pointer $2) }
  | VAL STRING                  { Csymbol_address
                                    (Cmm.global_symbol
                                       ~ty:typ_out_of_heap_data_pointer $2) }
  | KSTRING STRING              { Cstring $2 }
  | SKIP INTCONST               { Cskip $2 }
  | ALIGN INTCONST              { Calign $2 }
;
catch_handlers:
  | catch_handler
    { [$1] }
  | catch_handler AND catch_handlers
    { $1 :: $3 }

catch_handler:
  | sequence
    { { label = Static_label.fail; params = []; body = $1; dbg = debuginfo (); is_cold = false; } }
  | LPAREN IDENT params RPAREN sequence
    { { label = find_label $2; params = $3; body = $5; dbg = debuginfo (); is_cold = false; } }

location:
    /**/                        { None }
  | LOCATION                    { Some $1 }
