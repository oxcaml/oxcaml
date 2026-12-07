(* Generates JSIR test programs exercising the explicit Flambda closure
   constructs ([Code], [External_code], [Set_of_closures],
   [Project_function_slot], [Project_value_slot], [Apply_code]; see
   [Code.expr]), also with code that returns several values ([Let_multi],
   [Return_multi]), so wasm_of_ocaml can be tested without the OxCaml
   compiler.

   Run all generated tests with the dune alias:
     @compiler/tests-flambda-closures/check-flambda-closures
   (from the OxCaml root, the same alias under
   [@external/ast-dependent-libs/js_of_ocaml], with
   [OXCAML_BUILD_STDLIB_JSIR=true dune build --workspace=duneconf/main.ws]).

   To inspect the generated files, run [gen.exe DIR] (writes
   [DIR/<name>.cm-jsir-wasm], [DIR/<name>.jsir], and [DIR/<name>.checks]).
   Each program runs numbered checks, exiting with [n] if check [n] fails and
   0 if all pass; [failing] intentionally exits with status 2.

   Compile and run whole programs (all except [ua] and [ub]):
     wasm_of_ocaml compile --enable=portable-int DIR/<name>.cm-jsir-wasm \
       -o DIR/<name>.js && node DIR/<name>.js

   Compile and link the two-unit test ([ub] imports code/closures from [ua]):
     wasm_of_ocaml build-runtime --enable=portable-int -o DIR/runtime.wasma
     wasm_of_ocaml compile --enable=portable-int DIR/ua.cm-jsir-wasm -o DIR/ua.wasmo
     wasm_of_ocaml compile --enable=portable-int DIR/ub.cm-jsir-wasm -o DIR/ub.wasmo
     wasm_of_ocaml link --enable=portable-int -o DIR/units.js \
       DIR/runtime.wasma DIR/ua.wasmo DIR/ub.wasmo && node DIR/units.js

   With [JSIR_TARGET=js], [gen.exe DIR] writes [DIR/<name>.cm-jsir-js] files,
   which [js_of_ocaml compile] must reject. *)

open Js_of_ocaml_compiler
open Code

let target : jsir_target =
  match Sys.getenv_opt "JSIR_TARGET" with
  | Some "js" -> Js
  | Some _ | None -> Wasm

let () =
  match target with
  | Wasm ->
      Targetint.set_num_bits 63;
      Targetnativeint.set_num_bits 64
  | Js ->
      Targetint.set_num_bits 32;
      Targetnativeint.set_num_bits 32

let blocks : block Addr.Map.t ref = ref Addr.Map.empty

let free_pc = ref 0

let checks : (int * string) list ref = ref []

let new_pc () =
  let pc = !free_pc in
  incr free_pc;
  pc

type cursor =
  { mutable pc : Addr.t
  ; mutable params : Var.t list
  ; mutable rev_body : instr list
  }

let cursor ?(params = []) () = { pc = new_pc (); params; rev_body = [] }

let finish c branch =
  blocks :=
    Addr.Map.add
      c.pc
      { params = c.params; body = List.rev c.rev_body; branch }
      !blocks

let continue_at ?(params = []) c pc =
  c.pc <- pc;
  c.params <- params;
  c.rev_body <- []

let var name = Var.fresh_n name

let instr c i = c.rev_body <- i :: c.rev_body

let bind c x e = instr c (Let (x, e))

let let_ ?(name = "x") c e =
  let x = var name in
  bind c x e;
  x

let int n = Int (Targetint.of_int_exn n)

let const c n = let_ ~name:"cst" c (Constant (int n))

let prim c name args = let_ c (Prim (Extern (name, None), List.map (fun x -> Pv x) args))

let add c x y = prim c "%int_add" [ x; y ]

let sub c x y = prim c "%int_sub" [ x; y ]

let sub_int c x n = let_ c (Prim (Extern ("%int_sub", None), [ Pv x; Pc (int n) ]))

let add_int c x n = let_ c (Prim (Extern ("%int_add", None), [ Pv x; Pc (int n) ]))

let eq c x y = let_ ~name:"eq" c (Prim (Eq, [ Pv x; Pv y ]))

let eq_int c x n = let_ ~name:"eq" c (Prim (Eq, [ Pv x; Pc (int n) ]))

let apply ?(exact = false) c f args =
  let_ ~name:"res" c (Apply { f; args; exact; yielding = May_yield })

let apply_code c ?closure code args =
  let_ ~name:"res" c (Apply_code { code; closure; args })

let slot ?(results = 1) offset arity = { offset; arity; results }

let external_code ?(results = 1) name ~arity = External_code { name; arity; results }

(* Calls that return [results > 1] values (see [Multi_return]) *)
let let_multi c call ~results =
  let xs = List.init results (fun i -> var (Printf.sprintf "res%d" i)) in
  instr c (Let_multi (xs, call));
  xs

let apply_multi ?(exact = false) c f args ~results =
  let_multi c (Multi_apply { f; args; exact; yielding = May_yield }) ~results

let apply_code_multi c ?closure code args ~results =
  let_multi c (Multi_apply_code { code; closure; args }) ~results

let set_of_closures c function_slots value_slots =
  let_ ~name:"clos" c (Set_of_closures { function_slots; value_slots })

let project_value_slot c closure project_from value_slot =
  let_ ~name:"vs" c (Project_value_slot { closure; project_from; value_slot })

let project_function_slot c closure move_from move_to =
  let_ ~name:"fs" c (Project_function_slot { closure; move_from; move_to })

let ret c x = finish c (Return x)

let ret_multi c l = finish c (Return_multi l)

let new_block c =
  let pc = new_pc () in
  finish c (Branch (pc, []));
  continue_at c pc

let if_ c cond ift iff =
  let ct = cursor () in
  let cf = cursor () in
  finish c (Cond (cond, (ct.pc, []), (cf.pc, [])));
  ift ct;
  iff cf

let check c descr cond =
  let n = List.length !checks + 1 in
  checks := (n, descr) :: !checks;
  let ko = cursor () in
  ignore (let_ ko (Prim (Extern ("caml_sys_exit", None), [ Pc (int n) ])));
  finish ko Stop;
  let ok = new_pc () in
  finish c (Cond (cond, (ok, []), (ko.pc, [])));
  continue_at c ok

let check_int c descr x n = check c descr (eq_int c x n)

(* Binds [code] in [c]. [body entry params clo] builds the function body and
   must finish every block it creates. *)
let define_code c ?export ?hint ?(results = 1) code ~arity body =
  let params = List.init arity (fun i -> var (Printf.sprintf "p%d" i)) in
  let clo = var "my_closure" in
  let entry = cursor () in
  let pc = entry.pc in
  body entry params clo;
  let hint =
    Option.map
      (fun (params, return) : Optimization_hint.closure_hint ->
        { params
        ; return
        ; inline = Default_inline
        ; specialise = Default_specialise
        ; is_a_functor = false
        })
      hint
  in
  bind
    c
    code
    (Code
       { params = params @ [ clo ]
       ; cont = pc, []
       ; hint
       ; loc = None
       ; export
       ; results
       })

let define_closure c f ~arity body =
  let params = List.init arity (fun i -> var (Printf.sprintf "p%d" i)) in
  let entry = cursor () in
  let pc = entry.pc in
  body entry params;
  bind c f (Closure (params, (pc, []), (None, None, 1)))

let p1 = function
  | [ x ] -> x
  | _ -> assert false

let p2 = function
  | [ x; y ] -> x, y
  | _ -> assert false

let p3 = function
  | [ x; y; z ] -> x, y, z
  | _ -> assert false

(* Identity closure whose result is opaque to js_of_ocaml's static analyses. *)
let define_opaque c =
  let id = var "id" in
  define_code c id ~arity:1 (fun c params _ -> ret c (p1 params));
  set_of_closures c [ slot 0 1, id ] []

let dir = ref "."

let write ?(imports = []) ?(whole_program = true) name ~start =
  let program = { start; blocks = !blocks; free_pc = !free_pc } in
  blocks := Addr.Map.empty;
  free_pc := 0;
  let last_var = Var.idx (Var.last ()) in
  let var_names =
    List.filter_map
      (fun i ->
        let x = Var.of_idx i in
        Option.map (fun name -> x, name) (Variable_name.of_var x))
      (List.init (last_var + 1) (fun i -> i))
  in
  let file : jsir_file =
    { target
    ; program = Marshalable_program.of_program program
    ; last_var
    ; var_names
    ; imported_compilation_units = imports
    ; exported_compilation_unit = String.capitalize_ascii name
    ; force_link = false
    ; whole_program
    ; symbol_imports = []
    ; symbol_exports = []
    }
  in
  let base = Filename.concat !dir name in
  let ext =
    match target with
    | Wasm -> ".cm-jsir-wasm"
    | Js -> ".cm-jsir-js"
  in
  let oc = open_out_bin (base ^ ext) in
  output_string oc (Magic_number.to_string Magic_number.current_jsir);
  output_value oc file;
  close_out oc;
  let oc = open_out (base ^ ".jsir") in
  let f = Format.formatter_of_out_channel oc in
  Print.program f (fun _ _ -> "") program;
  Format.pp_print_flush f ();
  close_out oc;
  let oc = open_out (base ^ ".checks") in
  List.iter (fun (n, descr) -> Printf.fprintf oc "%d: %s\n" n descr) (List.rev !checks);
  close_out oc;
  checks := []

let define_addn c =
  let addn = var "addn" in
  define_code c addn ~arity:1 (fun c params clo ->
      let n = project_value_slot c clo (slot 0 1) 2 in
      ret c (add c (p1 params) n));
  addn

let define_mk c addn =
  let mk = var "mk" in
  define_code c mk ~arity:1 (fun c params _ ->
      ret c (set_of_closures c [ slot 0 1, addn ] [ 2, p1 params ]));
  mk

(* Direct calls, exact/generic/partial/over-application, and arities 0, 1, 2,
   3 and 5. *)
let basic () =
  let c = cursor () in
  let start = c.pc in
  let add2 = var "add2" in
  define_code c add2 ~export:"basic_add2" ~arity:2 (fun c params _ ->
      let x, y = p2 params in
      ret c (add c x y));
  let n = Array.init 11 (fun i -> const c i) in
  let f = set_of_closures c [ slot 0 2, add2 ] [] in
  check_int c "direct call" (apply_code c add2 [ n.(1); n.(2) ]) 3;
  check_int c "direct call with a closure" (apply_code c ~closure:f add2 [ n.(1); n.(3) ]) 4;
  check_int c "generic application" (apply c f [ n.(3); n.(4) ]) 7;
  check_int c "exact application" (apply ~exact:true c f [ n.(3); n.(5) ]) 8;
  check_int c "partial application" (apply c (apply c f [ n.(5) ]) [ n.(6) ]) 11;
  (* [External_code] resolving to a [Code] exported in the same program. *)
  let ext = let_ ~name:"ext" c (external_code "basic_add2" ~arity:2) in
  check_int c "external code, direct call" (apply_code c ext [ n.(2); n.(2) ]) 4;
  let f' = set_of_closures c [ slot 0 2, ext ] [] in
  check_int c "external code, closure" (apply c f' [ n.(2); n.(3) ]) 5;
  let succ = var "succ" in
  define_code c succ ~arity:1 (fun c params _ -> ret c (add_int c (p1 params) 1));
  let g = set_of_closures c [ slot 0 1, succ ] [] in
  check_int c "arity 1" (apply c g [ n.(1) ]) 2;
  check_int c "arity 1, exact" (apply ~exact:true c g [ n.(2) ]) 3;
  let add3 = var "add3" in
  define_code c add3 ~arity:3 (fun c params _ ->
      let x, y, z = p3 params in
      ret c (add c (add c x y) z));
  let h = set_of_closures c [ slot 0 3, add3 ] [] in
  check_int c "arity 3" (apply c h [ n.(1); n.(2); n.(3) ]) 6;
  check_int c "arity 3, 1 + 2" (apply c (apply c h [ n.(1) ]) [ n.(2); n.(4) ]) 7;
  check_int c "arity 3, 2 + 1" (apply c (apply c h [ n.(1); n.(2) ]) [ n.(5) ]) 8;
  check_int
    c
    "arity 3, 1 + 1 + 1"
    (apply c (apply c (apply c h [ n.(1) ]) [ n.(2) ]) [ n.(6) ])
    9;
  let add5 = var "add5" in
  define_code c add5 ~arity:5 (fun c params _ ->
      ret c (List.fold_left (fun acc x -> add c acc x) (List.hd params) (List.tl params)));
  let k = set_of_closures c [ slot 0 5, add5 ] [] in
  check_int c "arity 5" (apply c k [ n.(1); n.(2); n.(3); n.(4); n.(5) ]) 15;
  check_int
    c
    "arity 5, 2 + 3"
    (apply c (apply c k [ n.(1); n.(2) ]) [ n.(3); n.(4); n.(6) ])
    16;
  let addn = define_addn c in
  let mk = define_mk c addn in
  let mkc = set_of_closures c [ slot 0 1, mk ] [] in
  check_int c "over-application" (apply c mkc [ n.(10); n.(5) ]) 15;
  let zero_slot = slot 0 0 in
  let zero = var "zero" in
  define_code c zero ~arity:0 (fun c _ clo -> ret c (project_value_slot c clo zero_slot 2));
  let z = set_of_closures c [ zero_slot, zero ] [ 2, n.(7) ] in
  check_int c "arity 0, direct call" (apply_code c ~closure:z zero []) 7;
  check_int c "arity 0, exact application" (apply ~exact:true c z []) 7;
  let unused = var "unused" in
  define_code c unused ~arity:1 (fun c params _ -> ret c (p1 params));
  finish c Stop;
  write "basic" ~start

(* Closure environments: value slots, multi-function sets, and large arrays. *)
let env () =
  let c = cursor () in
  let start = c.pc in
  let opaque = define_opaque c in
  let n = Array.init 11 (fun i -> const c i) in
  let c100 = const c 100 in
  let c200 = const c 200 in
  let addn = define_addn c in
  let mk = define_mk c addn in
  let a = apply_code c mk [ n.(10) ] in
  let b = apply_code c mk [ c200 ] in
  check_int c "first environment" (apply c a [ n.(1) ]) 11;
  check_int c "second environment" (apply c b [ n.(1) ]) 201;
  check_int c "first environment again" (apply_code c ~closure:a addn [ n.(2) ]) 12;
  let a' = set_of_closures c [ slot 0 1, addn ] [ 2, c100 ] in
  check_int c "constant environment" (apply c a' [ n.(1) ]) 101;
  let a'' = set_of_closures c [ slot 0 1, addn ] [ 2, apply c opaque [ c100 ] ] in
  check_int c "toplevel environment" (apply c a'' [ n.(2) ]) 102;
  (* Mutually recursive [even]/[odd] sharing a bias in value slot 6:
     [even n = if n = 0 then bias + 1 else odd (n - 1)],
     [odd n = if n = 0 then bias else even (n - 1)]. *)
  let even_slot = slot 0 1 in
  let odd_slot = slot 3 1 in
  let even = var "even" in
  let odd = var "odd" in
  define_code c even ~arity:1 (fun c params clo ->
      let n = p1 params in
      if_
        c
        (eq_int c n 0)
        (fun c -> ret c (add_int c (project_value_slot c clo even_slot 6) 1))
        (fun c ->
          let odd' = project_function_slot c clo even_slot odd_slot in
          ret c (apply_code c ~closure:odd' odd [ sub_int c n 1 ])));
  define_code c odd ~arity:1 (fun c params clo ->
      let n = p1 params in
      if_
        c
        (eq_int c n 0)
        (fun c -> ret c (project_value_slot c clo odd_slot 6))
        (fun c ->
          let even' = project_function_slot c clo odd_slot even_slot in
          ret c (apply c even' [ sub_int c n 1 ])));
  let mk_even = var "mk_even" in
  define_code c mk_even ~arity:1 (fun c params _ ->
      ret c (set_of_closures c [ even_slot, even; odd_slot, odd ] [ 6, p1 params ]));
  let ev = apply_code c mk_even [ c100 ] in
  let od = project_function_slot c ev even_slot odd_slot in
  check_int c "even 10" (apply c ev [ n.(10) ]) 101;
  check_int c "odd 10" (apply c od [ n.(10) ]) 100;
  check_int c "even 7" (apply c ev [ n.(7) ]) 100;
  check_int c "odd 7" (apply_code c ~closure:od odd [ n.(7) ]) 101;
  check c "identity projection" (eq c ev (project_function_slot c ev even_slot even_slot));
  check c "projection there and back" (eq c ev (project_function_slot c od odd_slot even_slot));
  check_int c "value slot from outside" (project_value_slot c od odd_slot 6) 100;
  let od2 = set_of_closures c [ odd_slot, odd; even_slot, even ] [ 6, c200 ] in
  let ev2 = project_function_slot c od2 odd_slot even_slot in
  check_int c "toplevel set, even 10" (apply c ev2 [ n.(10) ]) 201;
  check_int c "toplevel set, odd 3" (apply c od2 [ n.(3) ]) 201;
  check_int c "the first set is unchanged" (apply c ev [ n.(4) ]) 101;
  let big_slot = slot 0 1 in
  let big = var "big" in
  define_code c big ~arity:1 (fun c params clo ->
      ret c (add c (p1 params) (project_value_slot c clo big_slot 150)));
  let big1 = set_of_closures c [ big_slot, big ] [ 150, c100; 7, n.(7) ] in
  check_int c "large constant environment" (apply c big1 [ n.(1) ]) 101;
  let big2 = set_of_closures c [ big_slot, big ] [ 150, apply c opaque [ c200 ]; 7, n.(7) ] in
  check_int c "large environment" (apply c big2 [ n.(1) ]) 201;
  let big3 = set_of_closures c [ big_slot, big; slot 3 1, odd ] [ 150, apply c opaque [ c200 ] ] in
  check_int c "large environment, two functions" (apply c big3 [ n.(2) ]) 202;
  check
    c
    "large environment, projection"
    (eq
       c
       big3
       (project_function_slot
          c
          (project_function_slot c big3 big_slot (slot 3 1))
          (slot 3 1)
          big_slot));
  (* Offset 10,001 exceeds the 10,000-operand limit for [array.new_fixed]. *)
  let far = var "far" in
  define_code c far ~arity:1 (fun c params clo ->
      ret c (add c (p1 params) (project_value_slot c clo big_slot 10_001)));
  let mk_far = var "mk_far" in
  define_code c mk_far ~export:"mk_far" ~arity:1 (fun c params _ ->
      ret c (set_of_closures c [ big_slot, far ] [ 10_001, p1 params ]));
  let far_closure = apply_code c mk_far [ c100 ] in
  check_int c "oversized dynamic environment" (apply c far_closure [ n.(2) ]) 102;
  finish c Stop;
  write "env" ~start

(* Toplevel variables of various kinds referenced from [Code] bodies. *)
let toplevel () =
  let c = cursor () in
  let start = c.pc in
  let opaque = define_opaque c in
  (* Bound below, after the [Code] definitions that reference them. *)
  let tbl = var "tbl" in
  let late = var "late" in
  let unboxed_int = var "unboxed_int" in
  let cst = var "cst" in
  let flt = var "flt" in
  let flt_cst = var "flt_cst" in
  let phi = var "phi" in
  let exn = var "exn" in
  let getter = var "getter" in
  define_code c getter ~arity:1 (fun c params _ ->
      let x = add c (p1 params) (let_ c (Field (tbl, 0, Non_float))) in
      let x = add c x late in
      let x = add c x unboxed_int in
      let x = add c x cst in
      let x = add c x phi in
      ret c (add c x exn));
  let setter = var "setter" in
  define_code c setter ~arity:1 (fun c params _ ->
      instr c (Set_field (tbl, 0, Non_float, p1 params));
      ret c (p1 params));
  let get_float = var "get_float" in
  define_code c get_float ~arity:1 (fun c params _ ->
      ret
        c
        (prim c "caml_add_float" [ prim c "caml_add_float" [ flt; flt_cst ]; p1 params ]));
  let thrower = var "thrower" in
  define_code c thrower ~arity:1 (fun c params _ ->
      finish c (Raise (p1 params, `Normal)));
  let n = Array.init 11 (fun i -> const c i) in
  new_block c;
  bind c tbl (Block (0, [| n.(1) |], NotArray, Maybe_mutable));
  bind c late (Apply { f = opaque; args = [ n.(2) ]; exact = false; yielding = May_yield });
  bind
    c
    unboxed_int
    (Prim
       ( Extern ("%int_add", None)
       , [ Pv (apply c opaque [ n.(3) ]); Pv (apply c opaque [ n.(4) ]) ] ));
  bind c cst (Constant (int 1000));
  bind c flt_cst (Constant (Float (Int64.bits_of_float 0.25)));
  let f15 = apply c opaque [ let_ c (Constant (Float (Int64.bits_of_float 1.5))) ] in
  bind c flt (Prim (Extern ("caml_add_float", None), [ Pv f15; Pv f15 ]));
  let join = new_pc () in
  if_
    c
    (eq_int c (apply c opaque [ n.(1) ]) 1)
    (fun c -> finish c (Branch (join, [ n.(5) ])))
    (fun c -> finish c (Branch (join, [ n.(6) ])));
  continue_at ~params:[ phi ] c join;
  let body = cursor () in
  let handler = new_pc () in
  finish c (Pushtrap ((body.pc, []), exn, (handler, [])));
  ignore (apply_code body thrower [ n.(9) ]);
  let not_raised = cursor () in
  finish body (Poptrap (not_raised.pc, []));
  ignore (let_ not_raised (Prim (Extern ("caml_sys_exit", None), [ Pc (int 200) ])));
  finish not_raised Stop;
  continue_at c handler;
  check_int c "exception" exn 9;
  check_int c "toplevel variables" (apply_code c getter [ n.(0) ]) 1024;
  instr c (Set_field (tbl, 0, Non_float, n.(3)));
  check_int c "reference updated by the toplevel code" (apply_code c getter [ n.(0) ]) 1026;
  ignore (apply_code c setter [ n.(10) ]);
  check_int c "reference updated by code" (let_ c (Field (tbl, 0, Non_float))) 10;
  let g = set_of_closures c [ slot 0 1, getter ] [] in
  check_int c "toplevel variables, through a closure" (apply c g [ n.(1) ]) 1034;
  let float x = let_ c (Constant (Float (Int64.bits_of_float x))) in
  check
    c
    "floats"
    (prim c "caml_eq_float" [ apply_code c get_float [ float 1. ]; float 4.25 ]);
  check
    c
    "unboxed float argument"
    (prim c "caml_eq_float" [ apply_code c get_float [ flt ]; float 6.25 ]);
  let gf = set_of_closures c [ slot 0 1, get_float ] [ 3, flt ] in
  check
    c
    "unboxed float in a value slot"
    (prim
       c
       "caml_eq_float"
       [ prim c "caml_add_float" [ project_value_slot c gf (slot 0 1) 3; apply c gf [ flt ] ]
       ; float 9.25
       ]);
  finish c Stop;
  write "toplevel" ~start

(* Direct and indirect tail calls, and exceptions raised across [Code]. *)
let control () =
  let c = cursor () in
  let start = c.pc in
  let n = Array.init 11 (fun i -> const c i) in
  let million = const c 1_000_000 in
  let loop = var "loop" in
  define_code c loop ~arity:2 (fun c params _ ->
      let n, acc = p2 params in
      if_
        c
        (eq_int c n 0)
        (fun c -> ret c acc)
        (fun c -> ret c (apply_code c loop [ sub_int c n 1; add_int c acc 1 ])));
  check_int c "direct tail calls" (apply_code c loop [ million; n.(0) ]) 1_000_000;
  let loop2 = var "loop2" in
  define_code c loop2 ~arity:2 (fun c params clo ->
      let n, acc = p2 params in
      if_
        c
        (eq_int c n 0)
        (fun c -> ret c acc)
        (fun c -> ret c (apply c clo [ sub_int c n 1; add_int c acc 2 ])));
  let l2 = set_of_closures c [ slot 0 2, loop2 ] [] in
  check_int c "indirect tail calls" (apply c l2 [ million; n.(0) ]) 2_000_000;
  let thrower = var "thrower" in
  define_code c thrower ~arity:1 (fun c params _ ->
      finish c (Raise (p1 params, `Normal)));
  let th = set_of_closures c [ slot 0 1, thrower ] [] in
  let catcher = var "catcher" in
  define_code c catcher ~arity:2 (fun c params _ ->
      let f, x = p2 params in
      let body = cursor () in
      let handler = cursor () in
      let join = cursor ~params:[ var "res" ] () in
      let exn = var "exn" in
      finish c (Pushtrap ((body.pc, []), exn, (handler.pc, [])));
      ignore (apply body f [ x ]);
      finish body (Poptrap (join.pc, [ const body 0 ]));
      finish handler (Branch (join.pc, [ add_int handler exn 1 ]));
      ret join (List.hd join.params));
  check_int c "exception through a closure" (apply_code c catcher [ th; n.(4) ]) 5;
  let succ = var "succ" in
  define_code c succ ~arity:1 (fun c params _ -> ret c (add_int c (p1 params) 1));
  let sc = set_of_closures c [ slot 0 1, succ ] [] in
  check_int c "no exception" (apply_code c catcher [ sc; n.(4) ]) 0;
  let catcher2 = var "catcher2" in
  define_code c catcher2 ~arity:1 (fun c params _ ->
      let body = cursor () in
      let handler = cursor () in
      let exn = var "exn" in
      finish c (Pushtrap ((body.pc, []), exn, (handler.pc, [])));
      let r = apply_code body thrower [ p1 params ] in
      let join = cursor ~params:[ var "res" ] () in
      finish body (Poptrap (join.pc, [ r ]));
      finish handler (Branch (join.pc, [ add_int handler exn 2 ]));
      ret join (List.hd join.params));
  check_int c "exception through a direct call" (apply_code c catcher2 [ n.(5) ]) 7;
  finish c Stop;
  write "control" ~start

(* Interoperation of JSIR [Closure]s and Flambda [Code]/[Set_of_closures]. *)
let mixed () =
  let c = cursor () in
  let start = c.pc in
  let opaque = define_opaque c in
  let n = Array.init 11 (fun i -> const c i) in
  let c100 = apply c opaque [ const c 100 ] in
  let addn = define_addn c in
  let mk = define_mk c addn in
  let g = var "g" in
  define_closure c g ~arity:2 (fun c params ->
      let a, b = p2 params in
      ret c (add c (add c a b) c100));
  (* Partial application of [g] inside a [Code] body causes js_of_ocaml to
     synthesize a [Closure] inside the [Code]. *)
  let h = var "h" in
  define_code c h ~arity:1 (fun c params _ ->
      let p = apply c g [ p1 params ] in
      ret c (apply c p [ n.(10) ]));
  check_int c "closure called from code" (apply_code c h [ n.(1) ]) 111;
  (* Single-use [Closure] containing [Apply_code] and [Set_of_closures], so
     js_of_ocaml inlines it. *)
  let k = var "k" in
  define_closure c k ~arity:1 (fun c params ->
      let a = apply_code c mk [ p1 params ] in
      let b = set_of_closures c [ slot 0 1, addn ] [ 2, c100 ] in
      ret c (add c (apply c a [ n.(1) ]) (apply_code c ~closure:b addn [ n.(2) ])));
  check_int c "closure using code, inlined" (apply c k [ n.(5) ]) 108;
  (* Non-inlined counterpart of [k]: escapes through [opaque] and called twice. *)
  let k2 = var "k2" in
  define_closure c k2 ~arity:1 (fun c params ->
      let a = apply_code c mk [ p1 params ] in
      let b = set_of_closures c [ slot 0 1, addn ] [ 2, p1 params ] in
      ret c (add c (apply c a [ n.(1) ]) (apply_code c ~closure:b addn [ n.(2) ])));
  let k2' = apply c opaque [ k2 ] in
  check_int c "closure using code" (apply c k2' [ n.(5) ]) 13;
  check_int c "closure using code, again" (apply c k2' [ n.(6) ]) 15;
  let call = var "call" in
  define_code c call ~arity:1 (fun c params clo ->
      let f = project_value_slot c clo (slot 0 1) 2 in
      ret c (apply c f [ p1 params; n.(3) ]));
  let cl = set_of_closures c [ slot 0 1, call ] [ 2, g ] in
  check_int c "closure in a value slot" (apply c cl [ n.(4) ]) 107;
  let a = apply_code c mk [ n.(7) ] in
  let j = var "j" in
  define_closure c j ~arity:1 (fun c params -> ret c (apply c a [ p1 params ]));
  let j' = apply c opaque [ j ] in
  check_int c "set of closures captured by a closure" (apply c j' [ n.(1) ]) 8;
  finish c Stop;
  write "mixed" ~start

(* Separate compilation: [ub] imports exported [Code] and closures from [ua]. *)
let units () =
  (* Exported linkage names may contain source-location punctuation and spaces. *)
  let add2_name = "camlUa__add2_0_code" in
  let add1000_name = "camlUa__fn[/tmp/some dir/ua.ml:2,22--37]_1_28_code" in
  let symbol c name x =
    ignore
      (let_
         c
         (Prim
            ( Extern ("caml_register_symbol", None)
            , [ Pc (String "Ua"); Pc (String name); Pv x ] )))
  in
  let get_symbol c name =
    let_
      ~name
      c
      (Prim (Extern ("caml_get_symbol", None), [ Pc (String "Ua"); Pc (String name) ]))
  in
  let even_slot = slot 0 1 in
  let odd_slot = slot 3 1 in
  let c = cursor () in
  let start = c.pc in
  let add2 = var "add2" in
  define_code c add2 ~export:add2_name ~arity:2 (fun c params _ ->
      let x, y = p2 params in
      ret c (add c x y));
  (* Exported [Code] calling non-exported [Code] and using unit-local values. *)
  let c1000 = const c 1000 in
  let helper = var "helper" in
  define_code c helper ~arity:1 (fun c params _ -> ret c (add c (p1 params) c1000));
  let add1000 = var "add1000" in
  define_code c add1000 ~export:add1000_name ~arity:1 (fun c params _ ->
      ret c (apply_code c helper [ p1 params ]));
  let addn = define_addn c in
  symbol c "add5" (set_of_closures c [ slot 0 1, addn ] [ 2, const c 5 ]);
  let even = var "even" in
  let odd = var "odd" in
  define_code c even ~arity:1 (fun c params clo ->
      let n = p1 params in
      if_
        c
        (eq_int c n 0)
        (fun c -> ret c (add_int c (project_value_slot c clo even_slot 6) 1))
        (fun c ->
          let odd' = project_function_slot c clo even_slot odd_slot in
          ret c (apply_code c ~closure:odd' odd [ sub_int c n 1 ])));
  define_code c odd ~arity:1 (fun c params clo ->
      let n = p1 params in
      if_
        c
        (eq_int c n 0)
        (fun c -> ret c (project_value_slot c clo odd_slot 6))
        (fun c ->
          let even' = project_function_slot c clo odd_slot even_slot in
          ret c (apply c even' [ sub_int c n 1 ])));
  symbol c "even" (set_of_closures c [ even_slot, even; odd_slot, odd ] [ 6, const c 100 ]);
  finish c Stop;
  write "ua" ~whole_program:false ~start;
  let c = cursor () in
  let start = c.pc in
  let add2 = let_ ~name:"add2" c (external_code add2_name ~arity:2) in
  let add1000 = let_ ~name:"add1000" c (external_code add1000_name ~arity:1) in
  let add5 = get_symbol c "add5" in
  let ev = get_symbol c "even" in
  let opaque = define_opaque c in
  let n = Array.init 11 (fun i -> const c i) in
  check_int c "external code, direct call" (apply_code c add2 [ n.(1); n.(2) ]) 3;
  let f = set_of_closures c [ slot 0 2, add2 ] [] in
  check_int c "external code, constant closure" (apply c f [ n.(3); n.(4) ]) 7;
  let f' = set_of_closures c [ slot 0 2, add2 ] [ 4, apply c opaque [ n.(1) ] ] in
  check_int c "external code, closure" (apply c (apply c f' [ n.(3) ]) [ n.(5) ]) 8;
  check_int c "external code using its unit" (apply_code c add1000 [ n.(1) ]) 1001;
  let user = var "user" in
  define_code c user ~arity:1 (fun c params _ ->
      let g = set_of_closures c [ slot 0 2, add2 ] [ 4, p1 params ] in
      ret c (add c (apply c g [ n.(1); n.(1) ]) (apply_code c add1000 [ p1 params ])));
  check_int c "external code in a function" (apply_code c user [ n.(5) ]) 1007;
  check_int c "closure of another unit" (apply c add5 [ n.(1) ]) 6;
  check_int c "value slot of another unit" (project_value_slot c add5 (slot 0 1) 2) 5;
  let od = project_function_slot c ev even_slot odd_slot in
  check_int c "function slot of another unit" (apply c od [ n.(3) ]) 101;
  check_int c "value slot of another unit (2)" (project_value_slot c od odd_slot 6) 100;
  check c "function slots of another unit" (eq c ev (project_function_slot c od odd_slot even_slot));
  finish c Stop;
  write "ub" ~whole_program:false ~imports:[ "Ua" ] ~start

(* [Code] bindings that do not dominate their uses or live in dead branches. *)
let binding () =
  let c = cursor () in
  let start = c.pc in
  let opaque = define_opaque c in
  let n = Array.init 11 (fun i -> const c i) in
  let cell = let_ ~name:"cell" c (Block (0, [| n.(0) |], NotArray, Maybe_mutable)) in
  let late = var "late" in
  let user = var "user" in
  define_code c user ~arity:1 (fun c params _ -> ret c (apply_code c late [ p1 params ]));
  check_int c "code used before its binding" (apply_code c user [ n.(1) ]) 3;
  new_block c;
  define_code c late ~arity:1 (fun c params _ -> ret c (add_int c (p1 params) 2));
  let join = new_pc () in
  if_
    c
    (eq_int c (apply c opaque [ n.(1) ]) 1)
    (fun c ->
      let sym = let_ ~name:"sym" c (Block (0, [| n.(7) |], NotArray, Immutable)) in
      let in_branch = var "in_branch" in
      define_code c in_branch ~arity:1 (fun c params _ ->
          ret c (add c (p1 params) (let_ c (Field (sym, 0, Non_float)))));
      instr c (Set_field (cell, 0, Non_float, set_of_closures c [ slot 0 1, in_branch ] []));
      finish c (Branch (join, [])))
    (fun c -> finish c (Branch (join, [])));
  continue_at c join;
  check_int
    c
    "code bound in a branch"
    (apply c (let_ c (Field (cell, 0, Non_float))) [ n.(2) ])
    9;
  (* Unreachable branch ([n.(0)] is false): [dead_sym] is eliminated while the
     exported [in_dead] survives and must still compile. *)
  let join = new_pc () in
  if_
    c
    n.(0)
    (fun c ->
      let dead_sym = let_ ~name:"dead_sym" c (Block (0, [| n.(8) |], NotArray, Immutable)) in
      let in_dead = var "in_dead" in
      define_code c in_dead ~export:"binding_in_dead" ~arity:1 (fun c params _ ->
          let x = add c (p1 params) (let_ c (Field (dead_sym, 0, Non_float))) in
          let g = var "g" in
          define_closure c g ~arity:1 (fun c params -> ret c (add c dead_sym (p1 params)));
          ret c (apply c (apply c opaque [ g ]) [ x ]));
      instr c (Set_field (cell, 0, Non_float, set_of_closures c [ slot 0 1, in_dead ] []));
      finish c (Branch (join, [])))
    (fun c -> finish c (Branch (join, [])));
  continue_at c join;
  check_int
    c
    "code bound in an unreachable block"
    (apply c (let_ c (Field (cell, 0, Non_float))) [ n.(3) ])
    10;
  finish c Stop;
  write "binding" ~start

(* Escape, mutability, liveness, and dead-code analyses on Flambda closures. *)
let analysis () =
  let c = cursor () in
  let start = c.pc in
  let opaque = define_opaque c in
  let n = Array.init 11 (fun i -> const c i) in
  let float c x = let_ c (Constant (Float (Int64.bits_of_float x))) in
  (* [g1] escapes through [Apply_code], so its float parameter and result must
     remain boxed. *)
  let g1 = var "g1" in
  define_closure c g1 ~arity:1 (fun c params ->
      ret c (prim c "caml_add_float" [ p1 params; p1 params ]));
  let app = var "app" in
  define_code c app ~arity:2 (fun c params _ ->
      let f, x = p2 params in
      ret c (apply c f [ x ]));
  let f15 = prim c "caml_add_float" [ float c 0.75; apply c opaque [ float c 0.75 ] ] in
  check
    c
    "closure with a float parameter, known call"
    (prim c "caml_eq_float" [ apply c g1 [ f15 ]; float c 3. ]);
  check
    c
    "closure with a float parameter, through code"
    (prim c "caml_eq_float" [ apply_code c app [ g1; f15 ]; float c 3. ]);
  let g2 = var "g2" in
  define_closure c g2 ~arity:1 (fun c params ->
      ret c (prim c "caml_add_float" [ p1 params; f15 ]));
  let call_slot = var "call_slot" in
  define_code c call_slot ~arity:1 (fun c params clo ->
      ret c (apply c (project_value_slot c clo (slot 0 1) 2) [ p1 params ]));
  let cs = set_of_closures c [ slot 0 1, call_slot ] [ 2, g2 ] in
  check
    c
    "closure with a float parameter, known call (2)"
    (prim c "caml_eq_float" [ apply c g2 [ f15 ]; float c 3. ]);
  check
    c
    "closure with a float parameter, through a value slot"
    (prim c "caml_eq_float" [ apply c cs [ f15 ]; float c 3. ]);
  let b = let_ ~name:"b" c (Block (0, [| n.(1); n.(2) |], NotArray, Maybe_mutable)) in
  let set_slot = var "set_slot" in
  define_code c set_slot ~arity:1 (fun c params clo ->
      let b = project_value_slot c clo (slot 0 1) 2 in
      instr c (Set_field (b, 0, Non_float, p1 params));
      ret c (let_ c (Field (b, 1, Non_float))));
  let ss = set_of_closures c [ slot 0 1, set_slot ] [ 2, b ] in
  check_int c "block read through a value slot" (apply c ss [ n.(5) ]) 2;
  check_int c "block updated through a value slot" (let_ c (Field (b, 0, Non_float))) 5;
  let b2 = let_ ~name:"b2" c (Block (0, [| n.(7); n.(8); n.(9) |], NotArray, Immutable)) in
  let get_slot = var "get_slot" in
  define_code c get_slot ~arity:1 (fun c params clo ->
      let b = project_value_slot c clo (slot 0 1) 2 in
      ret c (add c (p1 params) (let_ c (Field (b, 2, Non_float)))));
  let gs = set_of_closures c [ slot 0 1, get_slot ] [ 2, b2 ] in
  check_int c "field of a block in a value slot" (apply c gs [ n.(1) ]) 10;
  let b3 = let_ ~name:"b3" c (Block (0, [| n.(7); n.(8); n.(9) |], NotArray, Immutable)) in
  let get_arg = var "get_arg" in
  define_code c get_arg ~arity:1 (fun c params _ ->
      ret c (let_ c (Field (p1 params, 1, Non_float))));
  check_int c "field of a block passed to code" (apply_code c get_arg [ b3 ]) 8;
  let b4 = let_ ~name:"b4" c (Block (0, [| n.(4); n.(5); n.(6) |], NotArray, Immutable)) in
  let get_b4 = var "get_b4" in
  define_code c get_b4 ~arity:1 (fun c _ _ -> ret c b4);
  let gb = set_of_closures c [ slot 0 1, get_b4 ] [] in
  check_int
    c
    "field of a block returned by code"
    (let_ c (Field (apply c gb [ n.(0) ], 2, Non_float)))
    6;
  let r = let_ ~name:"r" c (Block (0, [| n.(0) |], NotArray, Maybe_mutable)) in
  let count = var "count" in
  define_code c count ~arity:1 (fun c params _ ->
      let exit = cursor () in
      let continue = cursor () in
      let pc = c.pc in
      finish
        c
        (Cond
           ( eq c (let_ c (Field (r, 0, Non_float))) (p1 params)
           , (exit.pc, [])
           , (continue.pc, []) ));
      instr continue (Offset_ref (r, 1));
      finish continue (Branch (pc, []));
      ret exit (let_ exit (Field (r, 0, Non_float))));
  check_int c "loop at the start of code" (apply_code c count [ n.(10) ]) 10;
  instr c (Offset_ref (r, 1));
  check_int c "reference updated by a loop" (let_ c (Field (r, 0, Non_float))) 11;
  (* Dead [Code] referenced only by an unused [Set_of_closures]. *)
  let dead = var "dead" in
  define_code c dead ~arity:1 (fun c params _ -> ret c (p1 params));
  ignore (set_of_closures c [ slot 0 1, dead ] [ 2, b3 ]);
  finish c Stop;
  write "analysis" ~start

(* 0-arity functions (all parameters void): applying them to arguments invokes
   the function and applies its result to the arguments. *)
let nullary () =
  let c = cursor () in
  let start = c.pc in
  let opaque = define_opaque c in
  let n = Array.init 11 (fun i -> const c i) in
  let addn = define_addn c in
  let s0 = slot 0 0 in
  let s1 = slot 1 1 in
  let zero = var "zero" in
  define_code c zero ~arity:0 (fun c _ clo -> ret c (project_value_slot c clo s0 2));
  let z = set_of_closures c [ s0, zero ] [ 2, n.(7) ] in
  let z' = apply c opaque [ z ] in
  check_int c "application to no argument" (apply c z []) 7;
  check_int c "application to no argument, unknown function" (apply c z' []) 7;
  check_int c "exact application, unknown function" (apply ~exact:true c z' []) 7;
  (* Applying a non-nullary function to 0 arguments must return it uncalled. *)
  let succ = var "succ" in
  define_code c succ ~arity:1 (fun c params _ -> ret c (add_int c (p1 params) 1));
  let g = apply c opaque [ set_of_closures c [ slot 0 1, succ ] [] ] in
  check_int c "function with a parameter, no argument" (apply c (apply c g []) [ n.(1) ]) 2;
  let zmk = var "zmk" in
  define_code c zmk ~arity:0 (fun c _ clo ->
      let x = project_value_slot c clo s0 2 in
      ret c (set_of_closures c [ slot 0 1, addn ] [ 2, x ]));
  let m = set_of_closures c [ s0, zmk ] [ 2, n.(5) ] in
  let m' = apply c opaque [ m ] in
  check_int c "one argument" (apply c m [ n.(1) ]) 6;
  check_int c "one argument, unknown function" (apply c m' [ n.(2) ]) 7;
  let add2 = var "add2" in
  define_code c add2 ~arity:2 (fun c params _ ->
      let x, y = p2 params in
      ret c (add c x y));
  let f2 = set_of_closures c [ slot 0 2, add2 ] [] in
  let z2 = apply c opaque [ set_of_closures c [ s0, zero ] [ 2, f2 ] ] in
  check_int c "two arguments" (apply c z2 [ n.(1); n.(2) ]) 3;
  check_int c "two arguments, 1 + 1" (apply c (apply c z2 [ n.(1) ]) [ n.(3) ]) 4;
  let add3 = var "add3" in
  define_code c add3 ~arity:3 (fun c params _ ->
      let x, y, z = p3 params in
      ret c (add c (add c x y) z));
  let f3 = set_of_closures c [ slot 0 3, add3 ] [] in
  let z3 = apply c opaque [ set_of_closures c [ s0, zero ] [ 2, f3 ] ] in
  check_int c "three arguments" (apply c z3 [ n.(1); n.(2); n.(3) ]) 6;
  check_int c "three arguments, 2 + 1" (apply c (apply c z3 [ n.(1); n.(2) ]) [ n.(4) ]) 7;
  let zz = apply c opaque [ set_of_closures c [ s0, zero ] [ 2, m ] ] in
  check_int c "nested" (apply c zz [ n.(3) ]) 8;
  let zconst = var "zconst" in
  define_code c zconst ~arity:0 (fun c _ _ -> ret c f2);
  let zc = set_of_closures c [ s0, zconst ] [] in
  let zc' = apply c opaque [ zc ] in
  check_int c "constant closure" (apply c zc [ n.(1); n.(4) ]) 5;
  check_int c "constant closure, unknown function" (apply c zc' [ n.(1); n.(5) ]) 6;
  let zsel = var "zsel" in
  define_code c zsel ~arity:0 (fun c _ clo -> ret c (project_function_slot c clo s0 s1));
  let add_s1 = var "add_s1" in
  define_code c add_s1 ~arity:1 (fun c params clo ->
      ret c (add c (p1 params) (project_value_slot c clo s1 3)));
  let set = set_of_closures c [ s0, zsel; s1, add_s1 ] [ 3, n.(9) ] in
  let set' = apply c opaque [ set ] in
  check_int c "several function slots" (apply c set' [ n.(1) ]) 10;
  let back = project_function_slot c (project_function_slot c set' s0 s1) s1 s0 in
  check_int c "several function slots, projections" (apply c back [ n.(2) ]) 11;
  let t = var "t" in
  define_closure c t ~arity:0 (fun c _ -> ret c f2);
  let t' = apply c opaque [ t ] in
  check_int c "JSIR closure" (apply c t' [ n.(2); n.(4) ]) 6;
  check_int
    c
    "JSIR closure, exact"
    (apply ~exact:true c (apply ~exact:true c t' []) [ n.(2); n.(5) ])
    7;
  let mkt = var "mkt" in
  define_code c mkt ~arity:1 (fun c params _ ->
      let x = p1 params in
      let t = var "t" in
      define_closure c t ~arity:0 (fun c _ ->
          ret c (set_of_closures c [ slot 0 1, addn ] [ 2, x ]));
      ret c t);
  let t2 = apply_code c mkt [ n.(4) ] in
  check_int c "JSIR closure with a free variable" (apply c t2 [ n.(3) ]) 7;
  check_int
    c
    "JSIR closure with a free variable, exact"
    (apply ~exact:true c (apply ~exact:true c t2 []) [ n.(4) ])
    8;
  let mkrec = var "mkrec" in
  define_code c mkrec ~arity:1 (fun c params _ ->
      let x = p1 params in
      let a = var "a" in
      let b = var "b" in
      define_closure c a ~arity:0 (fun c _ -> ret c b);
      define_closure c b ~arity:0 (fun c _ ->
          ret c (let_ c (Block (0, [| a; x |], NotArray, Immutable))));
      ret c a);
  let a = apply_code c mkrec [ n.(6) ] in
  let pair = apply ~exact:true c (apply ~exact:true c a []) [] in
  check_int c "recursive JSIR closures" (let_ c (Field (pair, 1, Non_float))) 6;
  let a' = let_ c (Field (pair, 0, Non_float)) in
  let pair' = apply c (apply c a' []) [] in
  check_int c "recursive JSIR closures, again" (let_ c (Field (pair', 1, Non_float))) 6;
  finish c Stop;
  write "nullary" ~start

type large_integer =
  { literal : int
  ; known : Var.t
  ; unknown : Var.t
  }

let check_large c big descr x k =
  check_int c descr (sub c (sub_int c x k) big.known) 0

let float c x = let_ c (Constant (Float (Int64.bits_of_float x)))

let check_float c descr x y = check c descr (prim c "caml_eq_float" [ x; float c y ])

let lt c x y = let_ ~name:"lt" c (Prim (Lt, [ Pv x; Pv y ]))

let integer_calls c n opaque big =
  let add2 = var "add2" in
  define_code
    c
    add2
    ~export:"numbers_add2"
    ~hint:([ Int; Int ], Int)
    ~arity:2
    (fun c params _ ->
      let x, y = p2 params in
      ret c (add c x y));
  let f = set_of_closures c [ slot 0 2, add2 ] [] in
  let f' = apply c opaque [ f ] in
  check_int c "integers, direct call" (apply_code c add2 [ n.(1); n.(2) ]) 3;
  check_int c "integers, unknown arguments" (apply_code c add2 [ apply c opaque [ n.(2) ]; n.(2) ]) 4;
  check_int c "integers, through the closure" (apply c f' [ n.(2); n.(3) ]) 5;
  check_int c "integers, exact" (apply ~exact:true c f' [ n.(3); n.(3) ]) 6;
  check_int c "integers, partial application" (apply c (apply c f' [ n.(3) ]) [ n.(4) ]) 7;
  check_large c big "large integers, direct call" (apply_code c add2 [ big.known; n.(2) ]) 2;
  check_large c big "large integers, unknown arguments" (apply_code c add2 [ big.unknown; n.(3) ]) 3;
  check_large c big "large integers, through the closure" (apply c f' [ n.(4); big.unknown ]) 4;
  let ext = let_ ~name:"ext" c (external_code "numbers_add2" ~arity:2) in
  check_large c big "large integers, external code" (apply_code c ext [ n.(5); big.unknown ]) 5;
  let pair = var "pair" in
  define_code c pair ~hint:([ Int; Int ], Value) ~arity:2 (fun c params _ ->
      let x, y = p2 params in
      ret c (let_ c (Block (0, [| x; y; add_int c y 1 |], NotArray, Immutable))));
  let pr = apply_code c pair [ big.known; add_int c big.unknown 1 ] in
  check_large c big "integer used as a value" (let_ c (Field (pr, 0, Non_float))) 0;
  check_large c big "integer used both ways, value" (let_ c (Field (pr, 1, Non_float))) 1;
  check_large c big "integer used both ways, integer" (let_ c (Field (pr, 2, Non_float))) 2;
  let pair' = apply c opaque [ set_of_closures c [ slot 0 2, pair ] [] ] in
  let pr = apply c pair' [ n.(1); n.(2) ] in
  check_int c "integer used both ways, through the closure" (let_ c (Field (pr, 2, Non_float))) 3

let recursive_integer_calls c n opaque big =
  let fib = var "fib" in
  define_code c fib ~hint:([ Int ], Int) ~arity:1 (fun c params _ ->
      let x = p1 params in
      if_
        c
        (lt c x n.(2))
        (fun c -> ret c x)
        (fun c ->
          let a = apply_code c fib [ sub_int c x 1 ] in
          let b = apply_code c fib [ sub_int c x 2 ] in
          ret c (add c a b)));
  check_int c "recursion" (apply_code c fib [ const c 15 ]) 610;
  let fib' = apply c opaque [ set_of_closures c [ slot 0 1, fib ] [] ] in
  check_int c "recursion, through the closure" (apply c fib' [ n.(10) ]) 55;
  let sum = var "sum" in
  let sum_clo = var "sum_clo" in
  define_code c sum ~hint:([ Int; Int ], Int) ~arity:2 (fun c params _ ->
      let k, acc = p2 params in
      if_
        c
        (lt c k n.(1))
        (fun c -> ret c acc)
        (fun c ->
          ret c (apply_code c ~closure:sum_clo sum [ sub_int c k 1; add c acc k ])));
  bind c sum_clo (Set_of_closures { function_slots = [ slot 0 2, sum ]; value_slots = [] });
  check_int c "tail call" (apply_code c ~closure:sum_clo sum [ const c 100; n.(0) ]) 5050;
  check_large c big "tail call, large integer" (apply_code c ~closure:sum_clo sum [ n.(4); big.unknown ]) 10;
  let sum' = apply c opaque [ sum_clo ] in
  check_int c "tail call, through the closure" (apply c sum' [ n.(10); n.(1) ]) 56;
  let sumc = var "sumc" in
  define_code c sumc ~hint:([ Int; Int ], Int) ~arity:2 (fun c params clo ->
      let k, acc = p2 params in
      let step = project_value_slot c clo (slot 0 2) 3 in
      if_
        c
        (lt c k n.(1))
        (fun c -> ret c acc)
        (fun c -> ret c (apply_code c ~closure:clo sumc [ sub c k step; add c acc k ])));
  let sumc2 = apply c opaque [ set_of_closures c [ slot 0 2, sumc ] [ 3, n.(2) ] ] in
  check_int c "tail call, with a closure" (apply c sumc2 [ n.(10); n.(0) ]) 30;
  check_int c "tail call, with a closure, direct" (apply_code c ~closure:sumc2 sumc [ n.(9); n.(0) ]) 25

let float_calls c n opaque =
  let fadd = var "fadd" in
  define_code c fadd ~hint:([ Float; Float ], Float) ~arity:2 (fun c params _ ->
      let x, y = p2 params in
      ret c (prim c "caml_add_float" [ x; y ]));
  let f1 = float c 1.5 in
  let f2 = apply c opaque [ float c 2.25 ] in
  check_float c "floats, direct call" (apply_code c fadd [ f1; f1 ]) 3.;
  check_float c "floats, unknown arguments" (apply_code c fadd [ f1; f2 ]) 3.75;
  let fadd' = apply c opaque [ set_of_closures c [ slot 0 2, fadd ] [] ] in
  check_float c "floats, through the closure" (apply c fadd' [ f2; f2 ]) 4.5;
  check_float c "floats, partial application" (apply c (apply c fadd' [ f2 ]) [ f1 ]) 3.75;
  let fid = var "fid" in
  define_code c fid ~hint:([ Float ], Float) ~arity:1 (fun c params _ -> ret c (p1 params));
  check_float c "float identity" (prim c "caml_add_float" [ apply_code c fid [ f1 ]; f2 ]) 3.75;
  check_float c "float identity, unknown argument" (apply_code c fid [ f2 ]) 2.25;
  let fbox = var "fbox" in
  define_code c fbox ~hint:([ Float ], Value) ~arity:1 (fun c params _ ->
      let x = p1 params in
      ret c (let_ c (Block (0, [| x; prim c "caml_add_float" [ x; x ] |], NotArray, Immutable))));
  let fb = apply_code c fbox [ prim c "caml_add_float" [ f1; f1 ] ] in
  check_float c "float used as a value" (let_ c (Field (fb, 0, Non_float))) 3.;
  check_float c "float used both ways" (let_ c (Field (fb, 1, Non_float))) 6.;
  let mix = var "mix" in
  define_code c mix ~hint:([ Int; Float; Value ], Float) ~arity:3 (fun c params _ ->
      let i, x, b = p3 params in
      let y = let_ c (Field (b, 0, Non_float)) in
      ret c (prim c "caml_add_float" [ prim c "caml_float_of_int" [ add_int c i 1 ]; prim c "caml_add_float" [ x; y ] ]));
  check_float c "mixed parameters" (apply_code c mix [ n.(1); f1; fb ]) 6.5;
  let mix' = apply c opaque [ set_of_closures c [ slot 0 3, mix ] [] ] in
  check_float c "mixed parameters, through the closure" (apply c mix' [ n.(2); f2; fb ]) 8.25;
  f1, f2, fb

let indirect_numeric_calls c n opaque big (f1, f2, fb) =
  let mul3 = var "mul3" in
  define_code c mul3 ~hint:([ Int ], Int) ~arity:1 (fun c params _ ->
      let x = p1 params in
      ret c (add c x (add c x x)));
  let mul3' = apply c opaque [ set_of_closures c [ slot 0 1, mul3 ] [] ] in
  check_int c "integer, only through the closure" (apply c mul3' [ n.(5) ]) 15;
  check_large
    c big
    "large integer, only through the closure"
    (sub c (apply c mul3' [ big.unknown ]) (add c big.known big.known))
    0;
  let fmix = var "fmix" in
  define_code c fmix ~hint:([ Float; Int; Value ], Float) ~arity:3 (fun c params clo ->
      let x, i, b = p3 params in
      let y = project_value_slot c clo (slot 0 3) 4 in
      let z = let_ c (Field (b, 0, Non_float)) in
      ret
        c
        (prim
           c
           "caml_add_float"
           [ prim c "caml_add_float" [ x; prim c "caml_float_of_int" [ add_int c i 1 ] ]
           ; prim c "caml_add_float" [ y; z ]
           ]));
  let fmix' = apply c opaque [ set_of_closures c [ slot 0 3, fmix ] [ 4, f2 ] ] in
  check_float c "float, only through the closure" (apply c fmix' [ f1; n.(2); fb ]) 9.75;
  check_float
    c
    "float, only through the closure, partial application"
    (apply c (apply c fmix' [ f2; n.(1) ]) [ fb ])
    9.5

let single_call_inlining c n opaque big =
  (* Single-use [Code] with a locally allocated closure: inlined by js_of_ocaml. *)
  let addslot = var "addslot" in
  define_code c addslot ~hint:([ Int ], Int) ~arity:1 (fun c params clo ->
      ret c (add c (p1 params) (project_value_slot c clo (slot 0 1) 2)));
  let caller = var "caller" in
  define_code c caller ~hint:([ Int; Int ], Int) ~arity:2 (fun c params _ ->
      let x, y = p2 params in
      let k = set_of_closures c [ slot 0 1, addslot ] [ 2, y ] in
      ret c (add_int c (apply_code c ~closure:k addslot [ x ]) 1));
  check_int c "function called once" (apply_code c caller [ n.(1); n.(2) ]) 4;
  check_large c big "function called once, large integer" (apply_code c caller [ big.unknown; n.(2) ]) 3;
  let loop = var "loop" in
  define_code c loop ~hint:([ Int; Int ], Int) ~arity:2 (fun c params clo ->
      let k, acc = p2 params in
      let step = project_value_slot c clo (slot 0 2) 3 in
      if_
        c
        (lt c k n.(1))
        (fun c -> ret c acc)
        (fun c -> ret c (apply_code c ~closure:clo loop [ sub_int c k 1; add c acc step ])));
  let caller2 = var "caller2" in
  define_code c caller2 ~hint:([ Int; Int ], Int) ~arity:2 (fun c params _ ->
      let x, y = p2 params in
      let k = set_of_closures c [ slot 0 2, loop ] [ 3, y ] in
      ret c (apply_code c ~closure:k loop [ x; n.(0) ]));
  check_int c "loop called once" (apply_code c caller2 [ n.(5); n.(3) ]) 15;
  check_int c "loop called once, again" (apply_code c caller2 [ n.(4); apply c opaque [ n.(4) ] ]) 16

let block_result_inlining c n opaque f1 f2 =
  (* Small multi-use [Code] returning a block: inlined by js_of_ocaml. *)
  let mkpair = var "mkpair" in
  define_code c mkpair ~hint:([ Int; Float ], Value) ~arity:2 (fun c params _ ->
      let x, y = p2 params in
      ret c (let_ c (Block (0, [| add_int c x 1; y |], NotArray, Immutable))));
  let use_pair = var "use_pair" in
  define_code c use_pair ~hint:([ Int; Float ], Float) ~arity:2 (fun c params _ ->
      let x, y = p2 params in
      let a = apply_code c mkpair [ x; y ] in
      let b = apply_code c mkpair [ add_int c x 1; prim c "caml_add_float" [ y; y ] ] in
      let i = add c (let_ c (Field (a, 0, Non_float))) (let_ c (Field (b, 0, Non_float))) in
      ret
        c
        (prim
           c
           "caml_add_float"
           [ prim c "caml_float_of_int" [ i ]
           ; prim
               c
               "caml_add_float"
               [ let_ c (Field (a, 1, Non_float)); let_ c (Field (b, 1, Non_float)) ]
           ]));
  check_float c "small function returning a block" (apply_code c use_pair [ n.(1); f1 ]) 9.5;
  check_float
    c
    "small function returning a block, unknown arguments"
    (apply_code c use_pair [ apply c opaque [ n.(2) ]; f2 ])
    13.75

let higher_order_inlining c n opaque big =
  (* Direct-call conversion for known closures, and inlining of a small
     higher-order [Code] called with a known closure. *)
  let incr = var "incr" in
  define_code c incr ~hint:([ Int ], Int) ~arity:1 (fun c params _ ->
      ret c (add_int c (p1 params) 1));
  let incr_clo = set_of_closures c [ slot 0 1, incr ] [] in
  let add2 = var "add2'" in
  define_code c add2 ~hint:([ Int; Int ], Int) ~arity:2 (fun c params _ ->
      let x, y = p2 params in
      ret c (add c x y));
  let add2_clo = set_of_closures c [ slot 0 2, add2 ] [] in
  let known = var "known" in
  define_code c known ~hint:([ Int ], Int) ~arity:1 (fun c params _ ->
      let x = p1 params in
      let a = apply c incr_clo [ x ] in
      let b = apply ~exact:true c add2_clo [ a; x ] in
      (* Partial application must not be turned into a direct call. *)
      let p = apply c add2_clo [ b ] in
      ret c (apply c p [ a ]));
  check_int c "known closures" (apply_code c known [ n.(3) ]) 11;
  (* [known x = 3 * x + 2], so [known big.unknown - big.known = 2 * big.literal + 2]. *)
  check_large
    c big
    "known closures, large integer"
    (apply_code c known [ big.unknown ])
    ((2 * big.literal) + 2);
  let app1 = var "app1" in
  define_code c app1 ~hint:([ Value; Int ], Int) ~arity:2 (fun c params _ ->
      let f, x = p2 params in
      ret c (add_int c (apply ~exact:true c f [ x ]) 1));
  let hof = var "hof" in
  define_code c hof ~hint:([ Int ], Int) ~arity:1 (fun c params _ ->
      let x = p1 params in
      let a = apply_code c app1 [ incr_clo; x ] in
      let b = apply_code c app1 [ incr_clo; a ] in
      ret c (add c a b));
  check_int c "function parameter" (apply_code c hof [ n.(1) ]) 8;
  check_int
    c
    "function parameter, unknown function"
    (apply_code c app1 [ apply c opaque [ incr_clo ]; n.(5) ])
    7

let numeric_function_slots c n opaque big =
  (* Direct-call conversion for a toplevel multi-function set (both the first
     slot, not at offset 0, and a projected slot), at toplevel and in a [Code]. *)
  let sa = slot 0 1 in
  let sb = slot 2 1 in
  let fa = var "fa" in
  let fb = var "fb" in
  define_code c fa ~hint:([ Int ], Int) ~arity:1 (fun c params clo ->
      ret c (add c (p1 params) (project_value_slot c clo sa 3)));
  define_code c fb ~hint:([ Int ], Int) ~arity:1 (fun c params clo ->
      let x = p1 params in
      if_
        c
        (lt c x n.(1))
        (fun c -> ret c (project_value_slot c clo sb 4))
        (fun c ->
          let a = project_function_slot c clo sb sa in
          ret c (add_int c (apply c a [ sub_int c x 1 ]) 1)));
  let b_clo = set_of_closures c [ sb, fb; sa, fa ] [ 3, n.(5); 4, big.known ] in
  let a_clo = project_function_slot c b_clo sb sa in
  check_int c "several function slots, first" (apply c b_clo [ n.(3) ]) 8;
  check_int c "several function slots, projection" (apply ~exact:true c a_clo [ n.(3) ]) 8;
  check_large c big "several function slots, value slot" (apply c b_clo [ n.(0) ]) 0;
  let several = var "several" in
  define_code c several ~hint:([ Int ], Int) ~arity:1 (fun c params _ ->
      let x = p1 params in
      let a = apply ~exact:true c a_clo [ x ] in
      let b = apply c b_clo [ x ] in
      let b' = project_function_slot c a_clo sa sb in
      ret c (add c (add c a b) (apply c b' [ n.(1) ])));
  check_int c "several function slots, in a function" (apply_code c several [ n.(2) ]) 20;
  let a_clo' = apply c opaque [ a_clo ] in
  let b_clo' = project_function_slot c a_clo' sa sb in
  check_int c "several function slots, unknown closure" (apply c b_clo' [ n.(4) ]) 9;
  check_large c big "several function slots, unknown closure, value slot" (apply c b_clo' [ n.(0) ]) 0

let numeric_toplevel_projection c n opaque =
  let cell = let_ c (Block (0, [| n.(7) |], NotArray, Maybe_mutable)) in
  let top = var "top" in
  let top_clo = var "top_clo" in
  define_code c top ~hint:([ Int ], Int) ~arity:1 (fun c params _ ->
      let r = project_value_slot c top_clo (slot 0 1) 2 in
      ret c (add c (p1 params) (let_ c (Field (r, 0, Non_float)))));
  bind c top_clo (Set_of_closures { function_slots = [ slot 0 1, top ]; value_slots = [ 2, cell ] });
  let top' = apply c opaque [ top_clo ] in
  check_int c "toplevel set of closures" (apply_code c ~closure:top_clo top [ n.(1) ]) 8;
  instr c (Set_field (cell, 0, Non_float, n.(9)));
  check_int c "toplevel set of closures, through the closure" (apply c top' [ n.(1) ]) 10

(* Numeric unboxing via closure hints, direct-call conversion, and inlining. *)
let numbers () =
  let c = cursor () in
  let start = c.pc in
  let opaque = define_opaque c in
  let n = Array.init 11 (fun i -> const c i) in
  (* 32-bit [Targetint] on the Js target cannot represent [1 lsl 40]. *)
  let literal = match target with Wasm -> 1 lsl 40 | Js -> 1 lsl 26 in
  let known = const c literal in
  let big = { literal; known; unknown = apply c opaque [ known ] } in
  integer_calls c n opaque big;
  recursive_integer_calls c n opaque big;
  let f1, f2, fb = float_calls c n opaque in
  indirect_numeric_calls c n opaque big (f1, f2, fb);
  single_call_inlining c n opaque big;
  block_result_inlining c n opaque f1 f2;
  higher_order_inlining c n opaque big;
  numeric_function_slots c n opaque big;
  numeric_toplevel_projection c n opaque;
  finish c Stop;
  write "numbers" ~start

(* Code that returns several values ([Return_multi]), called directly
   ([Multi_apply_code]) and through its closures ([Multi_apply]). *)
let multi_return () =
  let c = cursor () in
  let start = c.pc in
  let opaque = define_opaque c in
  let n = Array.init 11 (fun i -> const c i) in
  (* Two parameters, two results *)
  let s22 = slot ~results:2 0 2 in
  let pair = var "pair" in
  define_code c pair ~export:"multi_pair" ~results:2 ~arity:2 (fun c params _ ->
      let x, y = p2 params in
      ret_multi c [ add_int c y 10; x ]);
  let check2 c descr l a b =
    match l with
    | [ x; y ] ->
        check_int c (descr ^ ", first result") x a;
        check_int c (descr ^ ", second result") y b
    | _ -> assert false
  in
  check2 c "direct call" (apply_code_multi c pair [ n.(1); n.(2) ] ~results:2) 12 1;
  let f = set_of_closures c [ s22, pair ] [] in
  check2
    c
    "direct call with a closure"
    (apply_code_multi c ~closure:f pair [ n.(2); n.(3) ] ~results:2)
    13
    2;
  check2 c "exact application" (apply_multi ~exact:true c f [ n.(3); n.(4) ] ~results:2) 14 3;
  check2 c "generic application" (apply_multi c f [ n.(4); n.(5) ] ~results:2) 15 4;
  check2
    c
    "partial application"
    (apply_multi c (apply c f [ n.(5) ]) [ n.(6) ] ~results:2)
    16
    5;
  let f' = apply c opaque [ f ] in
  check2
    c
    "unknown closure, exact application"
    (apply_multi ~exact:true c f' [ n.(3); n.(4) ] ~results:2)
    14
    3;
  check2
    c
    "unknown closure, generic application"
    (apply_multi c f' [ n.(4); n.(5) ] ~results:2)
    15
    4;
  check2
    c
    "unknown closure, partial application"
    (apply_multi c (apply c f' [ n.(5) ]) [ n.(6) ] ~results:2)
    16
    5;
  (* A result that is not used *)
  (match apply_code_multi c pair [ n.(7); n.(8) ] ~results:2 with
  | [ _; y ] -> check_int c "unused result" y 7
  | _ -> assert false);
  (* [External_code] resolving to a [Code] exported in the same program. *)
  let ext = let_ ~name:"ext" c (external_code ~results:2 "multi_pair" ~arity:2) in
  check2 c "external code, direct call" (apply_code_multi c ext [ n.(2); n.(2) ] ~results:2) 12 2;
  let g = set_of_closures c [ s22, ext ] [] in
  check2 c "external code, closure" (apply_multi c g [ n.(2); n.(3) ] ~results:2) 13 2;
  (* One parameter, two results, and a value slot *)
  let s12 = slot ~results:2 0 1 in
  let dup = var "dup" in
  define_code c dup ~results:2 ~arity:1 (fun c params clo ->
      let x = p1 params in
      ret_multi c [ x; add c x (project_value_slot c clo s12 2) ]);
  let d = set_of_closures c [ s12, dup ] [ 2, n.(5) ] in
  check2 c "arity 1, direct call" (apply_code_multi c ~closure:d dup [ n.(1) ] ~results:2) 1 6;
  check2 c "arity 1, exact" (apply_multi ~exact:true c d [ n.(2) ] ~results:2) 2 7;
  check2 c "arity 1" (apply_multi c d [ n.(3) ] ~results:2) 3 8;
  let d' = apply c opaque [ d ] in
  check2 c "arity 1, unknown closure" (apply_multi c d' [ n.(4) ] ~results:2) 4 9;
  check_int c "arity 1, value slot" (project_value_slot c d' s12 2) 5;
  (* No parameter, three results *)
  let s03 = slot ~results:3 0 0 in
  let three = var "three" in
  define_code c three ~results:3 ~arity:0 (fun c _ clo ->
      let x = project_value_slot c clo s03 1 in
      ret_multi c [ x; add_int c x 1; add_int c x 2 ]);
  let t = set_of_closures c [ s03, three ] [ 1, n.(7) ] in
  let check3 c descr l =
    match l with
    | [ x; y; z ] ->
        check_int c (descr ^ ", first result") x 7;
        check_int c (descr ^ ", second result") y 8;
        check_int c (descr ^ ", third result") z 9
    | _ -> assert false
  in
  check3 c "arity 0, direct call" (apply_code_multi c ~closure:t three [] ~results:3);
  check3 c "arity 0, exact" (apply_multi ~exact:true c t [] ~results:3);
  check3
    c
    "arity 0, unknown closure"
    (apply_multi ~exact:true c (apply c opaque [ t ]) [] ~results:3);
  (* Unboxed numbers as parameters and results *)
  let fpair = var "fpair" in
  define_code c fpair ~hint:([ Float; Float ], Value) ~results:2 ~arity:2 (fun c params _ ->
      let x, y = p2 params in
      ret_multi c [ prim c "caml_add_float" [ x; y ]; prim c "caml_mul_float" [ x; y ] ]);
  let checkf2 c descr l a b =
    match l with
    | [ x; y ] ->
        check_float c (descr ^ ", first result") x a;
        check_float c (descr ^ ", second result") y b
    | _ -> assert false
  in
  let f1 = float c 1.5 in
  let f2 = apply c opaque [ float c 2.5 ] in
  checkf2 c "floats, direct call" (apply_code_multi c fpair [ f1; f1 ] ~results:2) 3. 2.25;
  checkf2 c "floats, unknown argument" (apply_code_multi c fpair [ f1; f2 ] ~results:2) 4. 3.75;
  (* The results are used as values *)
  (match apply_code_multi c fpair [ f2; f2 ] ~results:2 with
  | [ x; y ] ->
      let b = apply c opaque [ let_ c (Block (0, [| x; y |], NotArray, Immutable)) ] in
      check_float c "floats, boxed first result" (let_ c (Field (b, 0, Non_float))) 5.;
      check_float c "floats, boxed second result" (let_ c (Field (b, 1, Non_float))) 6.25
  | _ -> assert false);
  let fp = apply c opaque [ set_of_closures c [ s22, fpair ] [] ] in
  checkf2 c "floats, through the closure" (apply_multi c fp [ f2; f1 ] ~results:2) 4. 3.75;
  checkf2
    c
    "floats, partial application"
    (apply_multi c (apply c fp [ f2 ]) [ f2 ] ~results:2)
    5.
    6.25;
  let mixed = var "mixed" in
  define_code c mixed ~hint:([ Int; Float ], Value) ~results:3 ~arity:2 (fun c params _ ->
      let i, x = p2 params in
      ret_multi
        c
        [ prim c "caml_add_float" [ x; prim c "caml_float_of_int" [ i ] ]
        ; add_int c i 1
        ; let_ c (Block (0, [| i; x |], NotArray, Immutable))
        ]);
  (match apply_code_multi c mixed [ n.(2); f1 ] ~results:3 with
  | [ x; i; b ] ->
      check_float c "mixed results, float" x 3.5;
      check_int c "mixed results, integer" i 3;
      check_float c "mixed results, block" (let_ c (Field (b, 1, Non_float))) 1.5
  | _ -> assert false);
  (* Tail calls, directly and through a closure, and a loop *)
  let tail = var "tail" in
  define_code c tail ~results:2 ~arity:1 (fun c params _ ->
      let x = p1 params in
      ret_multi c (apply_code_multi c pair [ x; x ] ~results:2));
  check2 c "tail call" (apply_code_multi c tail [ n.(3) ] ~results:2) 13 3;
  let ftail = var "ftail" in
  define_code c ftail ~hint:([ Float ], Value) ~results:2 ~arity:1 (fun c params _ ->
      let x = p1 params in
      ret_multi c (apply_code_multi c fpair [ x; x ] ~results:2));
  checkf2 c "tail call, floats" (apply_code_multi c ftail [ f2 ] ~results:2) 5. 6.25;
  let tail' = var "tail'" in
  define_code c tail' ~results:2 ~arity:1 (fun c params _ ->
      let x = p1 params in
      ret_multi c (apply_multi c f' [ x; n.(1) ] ~results:2));
  check2 c "tail call through a closure" (apply_code_multi c tail' [ n.(4) ] ~results:2) 11 4;
  let loop = var "loop" in
  define_code c loop ~results:2 ~arity:2 (fun c params _ ->
      let i, acc = p2 params in
      if_
        c
        (lt c i n.(1))
        (fun c -> ret_multi c [ i; acc ])
        (fun c ->
          ret_multi c (apply_code_multi c loop [ sub_int c i 1; add c acc i ] ~results:2)));
  check2 c "recursion" (apply_code_multi c loop [ n.(10); n.(0) ] ~results:2) 0 55;
  (* Two function slots whose functions return a different number of
     values *)
  let sa = slot ~results:2 0 1 in
  let sb = slot 1 1 in
  let fa = var "fa" in
  let fb = var "fb" in
  define_code c fa ~results:2 ~arity:1 (fun c params clo ->
      let x = p1 params in
      let b = project_function_slot c clo sa sb in
      ret_multi c [ apply c b [ x ]; project_value_slot c clo sa 2 ]);
  define_code c fb ~arity:1 (fun c params clo ->
      let x = p1 params in
      if_
        c
        (lt c x n.(1))
        (fun c -> ret c (project_value_slot c clo sb 3))
        (fun c ->
          let a = project_function_slot c clo sb sa in
          match apply_multi c a [ sub_int c x 1 ] ~results:2 with
          | [ y; z ] -> ret c (add c y z)
          | _ -> assert false));
  let a_clo = set_of_closures c [ sa, fa; sb, fb ] [ 2, n.(1); 3, n.(5) ] in
  let b_clo = project_function_slot c a_clo sa sb in
  check2 c "several function slots, first" (apply_multi c a_clo [ n.(2) ] ~results:2) 7 1;
  check_int c "several function slots, projection" (apply c b_clo [ n.(3) ]) 8;
  let b_clo' = apply c opaque [ b_clo ] in
  let a_clo' = project_function_slot c b_clo' sb sa in
  check2
    c
    "several function slots, unknown closure"
    (apply_multi ~exact:true c a_clo' [ n.(4) ] ~results:2)
    9
    1;
  check_int
    c
    "several function slots, unknown closure, value slot"
    (project_value_slot c a_clo' sa 3)
    5;
  (* Inlining of code that is called once *)
  let once = var "once" in
  define_code c once ~results:2 ~arity:1 (fun c params _ ->
      let x = p1 params in
      if_
        c
        (lt c x n.(5))
        (fun c -> ret_multi c [ x; add_int c x 1 ])
        (fun c -> ret_multi c [ add_int c x 2; x ]));
  let caller = var "caller" in
  define_code c caller ~arity:1 (fun c params _ ->
      match apply_code_multi c once [ p1 params ] ~results:2 with
      | [ x; y ] -> ret c (add c (add c x x) y)
      | _ -> assert false);
  check_int c "single call, first branch" (apply_code c caller [ n.(3) ]) 10;
  check_int c "single call, second branch" (apply_code c caller [ n.(6) ]) 22;
  (* Results bound in toplevel code and used in a [Code] *)
  (match apply_code_multi c pair [ n.(8); n.(9) ] ~results:2 with
  | [ x; y ] ->
      let top = var "top" in
      define_code c top ~arity:1 (fun c params _ -> ret c (add c (add c x y) (p1 params)));
      let top' = apply c opaque [ set_of_closures c [ slot 0 1, top ] [] ] in
      check_int c "toplevel results" (apply c top' [ n.(1) ]) 28
  | _ -> assert false);
  assert (List.length !checks < 256);
  finish c Stop;
  write "multi_return" ~start

(* All-pairs function-slot projections, with and without a slot at offset 0,
   and with the first slot not at the lowest offset. *)
let projections () =
  let c = cursor () in
  let start = c.pc in
  let opaque = define_opaque c in
  List.iter
    (fun offsets ->
      let slots = List.mapi (fun i offset -> slot offset (i + 1)) offsets in
      let codes =
        List.map
          (fun s ->
            let code = var "read_slot" in
            define_code c code ~arity:s.arity (fun c _ closure ->
                ret c (add_int c (project_value_slot c closure s 71) s.offset));
            s, code)
          slots
      in
      let first = List.hd slots in
      let root = set_of_closures c codes [ 4, const c 90; 71, const c 12 ] in
      let block = let_ c (Block (0, [| root |], NotArray, Maybe_mutable)) in
      let root = let_ c (Field (apply c opaque [ block ], 0, Non_float)) in
      let closures =
        List.map (fun s -> s, project_function_slot c root first s) slots
      in
      List.iter
        (fun (src, from) ->
          List.iter
            (fun (dst, expected) ->
              let descr = Printf.sprintf "%d -> %d" src.offset dst.offset in
              let f = project_function_slot c from src dst in
              check c (descr ^ " identity") (eq c f expected);
              let args = List.init dst.arity (const c) in
              check_int c (descr ^ " application") (apply c f args) (12 + dst.offset))
            closures)
        closures)
    [ [ 8; 0; 16; 32 ]; [ 8; 2; 16; 32 ] ];
  finish c Stop;
  write "projections" ~start

(* Under-, full, and over-application, closure tags, and JS callbacks across
   arities 1..8; each full application returns a unary closure receiving one
   extra argument. *)
let applications () =
  let c = cursor () in
  let start = c.pc in
  let opaque = define_opaque c in
  let addn = define_addn c in
  for arity = 1 to 8 do
    let code = var "fold_arguments" in
    define_code c code ~arity (fun c args _ ->
        let sum = List.fold_left (fun acc x -> add c (add c acc acc) x) (const c 0) args in
        ret c (set_of_closures c [ slot 0 1, addn ] [ 2, sum ]));
    let f = apply c opaque [ set_of_closures c [ slot 0 arity, code ] [] ] in
    let values = List.init arity (fun i -> i + 1) in
    let expected = List.fold_left (fun acc x -> (2 * acc) + x) 0 values + 17 in
    let prefix = List.init (arity - 1) (fun i -> const c (i + 1)) in
    let suffix = [ const c arity ] in
    let args = prefix @ suffix in
    let last = const c 17 in
    let check_call name result =
      check_int c (Printf.sprintf "arity %d: %s" arity name) result expected
    in
    check_call "under-application" (apply c (apply c (apply c f prefix) suffix) [ last ]);
    check_call "full application" (apply c (apply c f args) [ last ]);
    check_call "over-application" (apply c f (args @ [ last ]));
    check_int c "runtime closure tag" (prim c "caml_obj_tag" [ f ]) Obj.closure_tag;
    let callback = prim c "caml_js_wrap_callback" [ f ] in
    let args = let_ c (Block (0, Array.of_list (args @ [ last ]), Array, Immutable)) in
    check_call "JavaScript callback" (prim c "caml_js_fun_call" [ callback; args ])
  done;
  finish c Stop;
  write "applications" ~start

(* Effect perform, handle, and continue using Flambda closures as handlers. *)
let effects () =
  let c = cursor () in
  let start = c.pc in
  let closure name arity body =
    let code = var name in
    define_code c code ~arity (fun c args _ -> body c args);
    set_of_closures c [ slot 0 arity, code ] []
  in
  let value = closure "value" 1 (fun c args -> ret c (add_int c (p1 args) 100)) in
  let exn = closure "exn" 1 (fun c args -> finish c (Raise (p1 args, `Normal))) in
  (* From OCaml 5.6, the last fiber is stored in [k] rather than passed as a
     third handler argument. *)
  let arity = if Ocaml_version.compare Ocaml_version.current [ 5; 6 ] < 0 then 3 else 2 in
  let eff =
    closure "effect" arity (fun c args ->
        let x, k, last =
          match args with
          | [ x; k ] -> x, k, let_ c (Field (k, 1, Non_float))
          | _ -> p3 args
        in
        let stack = prim c "caml_continuation_use_noexc" [ k ] in
        let y = prim c "%continue" [ stack; add_int c x 1; last ] in
        ret c (add_int c y 3))
  in
  let f = closure "perform" 1 (fun c args -> ret c (add_int c (prim c "%perform" args) 2)) in
  let result = prim c "%with_stack" [ value; exn; eff; f; const c 37 ] in
  check_int c "perform, handle and continue" result 143;
  finish c Stop;
  write "effects" ~start

(* Three mutually recursive functions at function-slot offsets [(oa, ob, oc)]
   and value-slot offsets [(va, vb)]:
     [fa x = if x = 0 then va else fb (x - 1) + 1]
     [fb x = if x = 0 then vb else fc (x - 1) + 1]
     [fc x = if x = 0 then va + vb else fa (x - 1) + 1] *)
let define_ring c (oa, ob, oc) (va, vb) =
  let sa = slot oa 1 in
  let sb = slot ob 1 in
  let sc = slot oc 1 in
  let fa = var "fa" in
  let fb = var "fb" in
  let fc = var "fc" in
  let define_member code ~base ~step =
    define_code c code ~arity:1 (fun c params clo ->
        let x = p1 params in
        if_ c (eq_int c x 0)
          (fun c -> ret c (base c clo))
          (fun c -> ret c (add_int c (step c clo x) 1)))
  in
  define_member fa
    ~base:(fun c clo -> project_value_slot c clo sa va)
    ~step:(fun c clo x ->
      let b = project_function_slot c clo sa sb in
      apply_code c ~closure:b fb [ sub_int c x 1 ]);
  define_member fb
    ~base:(fun c clo -> project_value_slot c clo sb vb)
    ~step:(fun c clo x ->
      let next = project_function_slot c clo sb sc in
      apply c next [ sub_int c x 1 ]);
  define_member fc
    ~base:(fun c clo ->
      add c (project_value_slot c clo sc va) (project_value_slot c clo sc vb))
    ~step:(fun c clo x ->
      let a = project_function_slot c clo sc sa in
      apply ~exact:true c a [ sub_int c x 1 ]);
  (sa, fa), (sb, fb), (sc, fc)

(* Expects value slots [va] and [vb] to hold 100 and 200. *)
let check_ring c n ~slots:(sa, sb, sc) ~values:(va, vb) ~layout allocation a b c' =
  let descr s = Printf.sprintf "%s, %s: %s" layout allocation s in
  let sum f =
    List.fold_left
      (fun acc i -> add c acc (apply c f [ n.(i) ]))
      (apply c f [ n.(0) ])
      [ 1; 2; 3 ]
  in
  check_int c (descr "fa") (sum a) (100 + 201 + 302 + 103);
  check_int c (descr "fb") (sum b) (200 + 301 + 102 + 203);
  check_int c (descr "fc") (sum c') (300 + 101 + 202 + 303);
  check c (descr "a -> b") (eq c b (project_function_slot c a sa sb));
  check c (descr "b -> c") (eq c c' (project_function_slot c b sb sc));
  check c (descr "c -> a") (eq c a (project_function_slot c c' sc sa));
  check c (descr "a -> a") (eq c a (project_function_slot c a sa sa));
  check_int
    c
    (descr "value slots")
    (add c (project_value_slot c a sa va) (project_value_slot c c' sc vb))
    300

(* Arbitrary non-negative distinct slot layouts for multi-function sets,
   beyond the contiguous [0, 1, 2, ...] function-slot offsets Flambda emits. *)
let layouts () =
  let c = cursor () in
  let start = c.pc in
  let opaque = define_opaque c in
  let n = Array.init 11 (fun i -> const c i) in
  let c100 = const c 100 in
  let c200 = const c 200 in
  let ring descr offsets ((va, vb) as values) =
    let (sa, fa), (sb, fb), (sc, fc) = define_ring c offsets values in
    let check_ring = check_ring c n ~slots:(sa, sb, sc) ~values ~layout:descr in
    let b =
      set_of_closures
        c
        [ sb, fb; sc, fc; sa, fa ]
        [ vb, apply c opaque [ c200 ]; va, c100 ]
    in
    check_ring
      "toplevel"
      (project_function_slot c b sb sa)
      b
      (project_function_slot c b sb sc);
    let mk = var "mk" in
    define_code c mk ~arity:2 (fun c params _ ->
        let x, y = p2 params in
        ret c (set_of_closures c [ sa, fa; sb, fb; sc, fc ] [ va, x; vb, y ]));
    let a = apply_code c mk [ c100; c200 ] in
    check_ring
      "in a function"
      a
      (project_function_slot c a sa sb)
      (project_function_slot c a sa sc);
    let a = apply c opaque [ apply_code c mk [ c100; c200 ] ] in
    let b = apply c opaque [ project_function_slot c a sa sb ] in
    let c' = apply c opaque [ project_function_slot c b sb sc ] in
    check_ring "unknown closures" a b c'
  in
  ring "offsets 2, 0, 1" (2, 0, 1) (3, 4);
  ring "offsets 0, 2, 4" (0, 2, 4) (5, 6);
  ring "offsets 4, 0, 2" (4, 0, 2) (6, 5);
  ring "unused offset between the value slots" (2, 4, 0) (5, 9);
  ring "no function slot at offset 0" (2, 4, 6) (7, 8);
  ring "odd offsets" (3, 1, 7) (9, 12);
  ring "value slots between the function slots" (0, 5, 9) (2, 7);
  ring "value slots before the function slots" (8, 6, 10) (0, 3);
  ring "large environment" (0, 2, 4) (5, 150);
  ring "large environment, no function slot at offset 0" (120, 2, 4) (5, 150);
  assert (List.length !checks < 256);
  finish c Stop;
  write "layouts" ~start

let check_single_slot c opaque n descr o values v expected =
  let s = slot o 1 in
  let get = var "get" in
  define_code c get ~arity:1 (fun c params clo ->
      ret c (add c (p1 params) (project_value_slot c clo s v)));
  let k = set_of_closures c [ s, get ] (List.map (fun (v, x) -> v, const c x) values) in
  check_int c (descr ^ ": constant") (apply c k [ n.(1) ]) (expected + 1);
  check_int c (descr ^ ": value slot") (project_value_slot c k s v) expected;
  let k =
    apply
      c
      opaque
      [ set_of_closures
          c
          [ s, get ]
          (List.map (fun (v, x) -> v, apply c opaque [ const c x ]) values)
      ]
  in
  check_int c (descr ^ ": unknown") (apply c k [ n.(2) ]) (expected + 2);
  check c (descr ^ ": identity projection") (eq c k (project_function_slot c k s s))

let check_known_and_unknown_sets c opaque function_slots value_slots ~check =
  let known = set_of_closures c function_slots value_slots in
  let unknown_slots = List.map (fun (v, x) -> v, apply c opaque [ x ]) value_slots in
  let unknown = apply c opaque [ set_of_closures c function_slots unknown_slots ] in
  check "" known;
  check ", unknown" unknown

(* Same [Code] used across sets of closures that share its function-slot
   offset ([sf] at 2, [st] at 4) while differing in their other slots. *)
let check_shared_sets c opaque n ~c100 ~c200 ~succ =
  let sf = slot 2 1 in
  let s0 = slot 0 1 in
  let st = slot 4 1 in
  let f = var "f" in
  define_code c f ~arity:1 (fun c params clo ->
      ret c (add c (p1 params) (project_value_slot c clo sf 5)));
  let to0 = var "to0" in
  define_code c to0 ~arity:1 (fun c params clo ->
      ret c (apply c (project_function_slot c clo st s0) [ p1 params ]));
  let shared descr function_slots value_slots =
    let from = fst (List.hd function_slots) in
    let has_slot (slot : function_slot) =
      List.exists (fun ((s : function_slot), _) -> s.offset = slot.offset) function_slots
    in
    let expected_at_zero =
      if List.exists (fun (_, code) -> Var.equal code succ) function_slots then 2 else 101
    in
    let check suffix k =
      let descr = descr ^ suffix in
      if has_slot sf then
        check_int
          c
          (descr ^ ": shared function slot")
          (apply c (project_function_slot c k from sf) [ n.(1) ])
          101;
      if has_slot st then
        check_int
          c
          (descr ^ ": projection to offset 0")
          (apply c (project_function_slot c k from st) [ n.(1) ])
          expected_at_zero
    in
    check_known_and_unknown_sets c opaque function_slots value_slots ~check
  in
  shared "alone" [ sf, f ] [ 5, c100 ];
  shared "alone, other value slots" [ sf, f ] [ 60, c200; 5, c100; 1, n.(1) ];
  shared "with a function slot at offset 0" [ s0, succ; sf, f ] [ 5, c100 ];
  shared "with a function slot at offset 0, last" [ sf, f; s0, succ ] [ 5, c100; 9, c200 ];
  shared "with a function slot at offset 7" [ slot 7 1, succ; sf, f ] [ 5, c100 ];
  shared "projection to offset 0" [ st, to0; s0, succ; sf, f ] [ 5, c100 ];
  shared "projection to offset 0, two function slots" [ s0, succ; st, to0 ] [];
  shared
    "projection to offset 0, other value slots"
    [ s0, succ; st, to0 ]
    [ 30, c200; 6, c100 ];
  shared
    "projection to offset 0, large environment"
    [ st, to0; slot 130 1, succ; s0, succ ]
    [ 150, c200 ]

(* Non-zero function-slot offsets for single-function sets, and function
   slots shared across sets with different layouts. *)
let shared_slots () =
  let c = cursor () in
  let start = c.pc in
  let opaque = define_opaque c in
  let n = Array.init 11 (fun i -> const c i) in
  let c100 = const c 100 in
  let c200 = const c 200 in
  let single = check_single_slot c opaque n in
  single "function slot at offset 4" 4 [ 5, 50 ] 5 50;
  single "value slot before the function slot" 4 [ 1, 10; 6, 60 ] 1 10;
  single "value slots around the function slot" 4 [ 1, 10; 6, 60 ] 6 60;
  single "value slot at offset 0" 4 [ 0, 10; 6, 60 ] 0 10;
  single "unused offsets" 3 [ 7, 70; 20, 2000 ] 20 2000;
  single "large environment" 2 [ 7, 70; 200, 2000 ] 200 2000;
  let succ = var "succ" in
  define_code c succ ~arity:1 (fun c params _ -> ret c (add_int c (p1 params) 1));
  let k = set_of_closures c [ slot 3 1, succ ] [] in
  check_int c "no value slot, function slot at offset 3" (apply c k [ n.(1) ]) 2;
  check
    c
    "no value slot, identity projection"
    (eq c k (project_function_slot c (apply c opaque [ k ]) (slot 3 1) (slot 3 1)));
  check_shared_sets c opaque n ~c100 ~c200 ~succ;
  assert (List.length !checks < 256);
  finish c Stop;
  write "shared_slots" ~start

(* Deliberately fails check 2 to verify the harness catches failures (exit 2). *)
let failing () =
  let c = cursor () in
  let start = c.pc in
  let addn = define_addn c in
  let mk = define_mk c addn in
  let a = apply_code c mk [ const c 10 ] in
  check_int c "succeeds" (apply c a [ const c 1 ]) 11;
  check_int c "fails" (apply c a [ const c 1 ]) 12;
  finish c Stop;
  write "failing" ~start

let () =
  (match Sys.argv with
  | [| _; d |] -> dir := d
  | _ ->
      prerr_endline "Usage: gen.exe DIR";
      exit 2);
  basic ();
  env ();
  toplevel ();
  control ();
  mixed ();
  units ();
  analysis ();
  binding ();
  nullary ();
  numbers ();
  multi_return ();
  projections ();
  applications ();
  effects ();
  layouts ();
  shared_slots ();
  failing ()
