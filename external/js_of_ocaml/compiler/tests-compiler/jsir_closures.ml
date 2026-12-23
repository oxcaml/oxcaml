(* Js_of_ocaml compiler
 * http://www.ocsigen.org/js_of_ocaml/
 *
 * This program is free software; you can redistribute it and/or modify
 * it under the terms of the GNU Lesser General Public License as published by
 * the Free Software Foundation, with linking exception;
 * either version 2.1 of the License, or (at your option) any later version.
 *
 * This program is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU Lesser General Public License for more details.
 *
 * You should have received a copy of the GNU Lesser General Public License
 * along with this program; if not, write to the Free Software
 * Foundation, Inc., 59 Temple Place - Suite 330, Boston, MA 02111-1307, USA.
 *)

open! Js_of_ocaml_compiler
open! Stdlib
open! Util
open Code

[@@@if oxcaml]

(* Tests of how wasm_of_ocaml compiles the explicit closure constructs of JSIR
   ([Code], [External_code], [Set_of_closures], [Project_function_slot],
   [Project_value_slot] and [Apply_code]). The programs are written directly
   in JSIR, as the OxCaml compiler does not emit these constructs yet. *)

(* The variables of the programs. A program binds each of them at most once. *)

let var = Var.fresh_n

let f_code, g_code, h_code = var "f_code", var "g_code", var "h_code"

let f_closure, g_closure = var "f_closure", var "g_closure"

let x, y, z = var "x", var "y", var "z"

let f, g, h = var "f", var "g", var "h"

let a, b, c = var "a", var "b", var "c"

let r, s, t, u, v, w = var "r", var "s", var "t", var "u", var "v", var "w"

let n1, n2, n100 = var "n1", var "n2", var "n100"

let string s = Pc (String s)

let int n =
  Targetint.set_num_bits 63;
  Int (Targetint.of_int_exn n)

let extern name args = Prim (Extern (name, None), args)

let values arity = List.init ~len:arity ~f:(fun _ : Kind.t -> Value)

(* [kinds] are the Flambda kinds of the parameters (without the closure) and
   of the result, which are all values by default. *)
let code_kinds ?kinds ~arity () : Kind.t list * Kind.t =
  match kinds with
  | Some kinds -> kinds
  | None -> values arity, Value

let code ?export ?hint ?kinds params pc =
  let param_kinds, result_kind = code_kinds ?kinds ~arity:(List.length params - 1) () in
  Code { params; cont = pc, []; hint; loc = None; export; param_kinds; result_kind }

let external_code ?kinds name ~arity =
  let param_kinds, result_kind = code_kinds ?kinds ~arity () in
  External_code { name; param_kinds; result_kind }

let slot offset arity = { offset; arity }

let set_of_closures function_slots value_slots =
  Set_of_closures { function_slots; value_slots }

let project_function_slot closure move_from move_to =
  Project_function_slot { closure; move_from; move_to }

let project_value_slot closure project_from value_slot =
  Project_value_slot { closure; project_from; value_slot }

let apply_code ?closure code args = Apply_code { code; closure; args }

let apply ?(exact = false) f args = Apply { f; args; exact; yielding = May_yield }

let block ?(params = []) pc body branch = pc, { params; body; branch }

(* Symbols keep the values of a unit alive, and give it values that
   wasm_of_ocaml knows nothing about. *)

let register_symbol ?(unit = "Test") name x =
  Let (var "_", extern "caml_register_symbol" [ string unit; string name; Pv x ])

let get_symbol ?(unit = "Other") name =
  extern "caml_get_symbol" [ string unit; string name ]

let jsir_file ?(target = Wasm) ?(name = "Test") ?(imports = []) ~whole_program blocks :
    jsir_file =
  let blocks =
    List.fold_left blocks ~init:Addr.Map.empty ~f:(fun blocks (pc, block) ->
        Addr.Map.add pc block blocks)
  in
  let free_pc = fst (Addr.Map.max_binding blocks) + 1 in
  let last_var = Var.count () - 1 in
  let var_names =
    List.filter_map
      (List.init ~len:(last_var + 1) ~f:Var.of_idx)
      ~f:(fun x -> Option.map (Variable_name.of_var x) ~f:(fun name -> x, name))
  in
  let var_kinds =
    List.filter_map
      (List.init ~len:(last_var + 1) ~f:Var.of_idx)
      ~f:(fun x -> Option.map (Var.get_kind x) ~f:(fun kind -> x, kind))
  in
  { target
  ; program = Marshalable_program.of_program { start = 0; blocks; free_pc }
  ; last_var
  ; var_names
  ; var_kinds
  ; imported_compilation_units = imports
  ; exported_compilation_unit = name
  ; force_link = false
  ; whole_program
  ; symbol_imports = []
  ; symbol_exports = []
  }

let compile args =
  print_string (wasm_of_ocaml ("compile" :: "--enable=portable-int" :: args))

(* Compiles a compilation unit, and prints the WebAssembly text that
   wasm_of_ocaml generates for it. *)
let print_wat blocks =
  with_temp_dir ~f:(fun () ->
      Jsir.write_jsir_file "test.cm-jsir-wasm" (jsir_file ~whole_program:false blocks);
      compile [ "--debug=wat"; "test.cm-jsir-wasm"; "-o"; "test.wasmo" ];
      List.iter (file_lines_text "Test.wat") ~f:(fun line ->
          if not (String.starts_with ~prefix:";;@" (String.trim line))
          then print_endline line))

let%expect_test "set of closures without value slots" =
  print_wat
    [ block
        0
        [ Let (f_code, code [ x; f_closure ] 1)
        ; Let (f, set_of_closures [ slot 0 1, f_code ] [])
        ; register_symbol "f" f
        ]
        Stop
    ; block 1 [] (Return x)
    ];
  [%expect
    {|
    (module
      (type $block (array (mut (ref eq))))
      (global $a (ref $block) (array.new_fixed $block 0))
      (type $function_1 (func (param (ref eq) (ref eq)) (result (ref eq))))
      (type $closure (sub (struct (field (ref $function_1)))))
      (type $closure_last_arg (sub $closure (struct (field (ref $function_1)))))
      (type $flambda_closure_1
        (sub final $closure_last_arg
          (struct (field (ref $function_1)) (field (ref $block)))))
      (global $closure (ref eq)
        (struct.new $flambda_closure_1 (ref.func $f_code) (global.get $a)))
      (global $symbol (export "symbol:Test:f") (mut (ref eq))
        (ref.i31 (i32.const 0)))
      (func
        $f_code
        (param $x (ref eq))
        (param $f_closure (ref eq))
        (result (ref eq))
        (local.get $x))
      (func
        $toplevel
        (export "Test.init")
        (result (ref eq))
        (global.set $symbol (global.get $closure))
        (ref.i31 (i32.const 0))))
    |}]

let%expect_test "value slots" =
  print_wat
    [ block
        0
        [ Let (f_code, code [ x; f_closure ] 1)
        ; Let (a, get_symbol "a")
        ; Let (f, set_of_closures [ slot 0 1, f_code ] [ 2, a ])
        ; register_symbol "f" f
        ; (* The environment is a constant when the value slots are
             constants. *)
          Let (c, Constant (int 5))
        ; Let (g, set_of_closures [ slot 0 1, f_code ] [ 2, c ])
        ; register_symbol "g" g
        ]
        Stop
    ; block 1 [ Let (r, project_value_slot f_closure (slot 0 1) 2) ] (Return r)
    ];
  [%expect
    {|
    (module
      (import "OCaml" "symbol:Other:a" (global $symbol_Other_a (mut (ref eq))))
      (elem declare func $f_code)
      (type $block (array (mut (ref eq))))
      (type $function_1 (func (param (ref eq) (ref eq)) (result (ref eq))))
      (type $closure (sub (struct (field (ref $function_1)))))
      (type $closure_last_arg (sub $closure (struct (field (ref $function_1)))))
      (type $flambda_closure_1
        (sub final $closure_last_arg
          (struct (field (ref $function_1)) (field (ref $block)))))
      (global $symbol (export "symbol:Test:f") (mut (ref eq))
        (ref.i31 (i32.const 0)))
      (global $g (ref $flambda_closure_1)
        (struct.new $flambda_closure_1 (ref.func $f_code)
          (array.new_fixed $block 3 (ref.i31 (i32.const 0))
            (ref.i31 (i32.const 0)) (ref.i31 (i32.const 5)))))
      (global $symbol$1 (export "symbol:Test:g") (mut (ref eq))
        (ref.i31 (i32.const 0)))
      (func
        $f_code
        (param $x (ref eq))
        (param $f_closure (ref eq))
        (result (ref eq))
        (local $r (ref eq))
        (local.set $r
          (array.get $block
            (struct.get $flambda_closure_1 1
              (ref.cast (ref $flambda_closure_1) (local.get $f_closure)))
            (i32.const 2)))
        (local.get $r))
      (func
        $toplevel
        (export "Test.init")
        (result (ref eq))
        (local $f (ref $flambda_closure_1))
        (local $a (ref eq))
        (local.set $a (global.get $symbol_Other_a))
        (local.set $f
          (struct.new $flambda_closure_1 (ref.func $f_code)
            (array.new_fixed $block 3 (ref.i31 (i32.const 0))
              (ref.i31 (i32.const 0)) (local.get $a))))
        (global.set $symbol (local.get $f))
        (global.set $symbol$1 (global.get $g))
        (ref.i31 (i32.const 0))))
    |}]

let%expect_test "several function slots" =
  let f_slot = slot 0 1 in
  let g_slot = slot 1 2 in
  print_wat
    [ block
        0
        [ Let (f_code, code [ x; f_closure ] 1)
        ; Let (g_code, code [ y; z; g_closure ] 2)
        ; Let (a, get_symbol "a")
        ; Let (f, set_of_closures [ f_slot, f_code; g_slot, g_code ] [ 2, a ])
        ; Let (g, project_function_slot f f_slot g_slot)
        ; register_symbol "f" f
        ; register_symbol "g" g
        ]
        Stop
    ; block 1 [ Let (r, project_function_slot f_closure f_slot g_slot) ] (Return r)
    ; (* A projection to the same function slot does nothing. *)
      block 2 [ Let (s, project_function_slot g_closure g_slot g_slot) ] (Return s)
    ];
  [%expect
    {|
    (module
      (import "OCaml" "symbol:Other:a" (global $symbol_Other_a (mut (ref eq))))
      (elem declare func $g_code $f_code $curry_2 $curry_app_2_1)
      (type $block (array (mut (ref eq))))
      (type $function_1 (func (param (ref eq) (ref eq)) (result (ref eq))))
      (type $closure (sub (struct (field (ref $function_1)))))
      (type $closure_last_arg (sub $closure (struct (field (ref $function_1)))))
      (type $flambda_closure_1
        (sub final $closure_last_arg
          (struct (field (ref $function_1)) (field (ref $block)))))
      (type $function_2
        (func (param (ref eq) (ref eq) (ref eq)) (result (ref eq))))
      (type $closure_2
        (sub $closure
          (struct (field (ref $function_1)) (field (ref $function_2)))))
      (type $flambda_closure_2
        (sub final $closure_2
          (struct (field (ref $function_1)) (field (ref $function_2))
            (field (ref $block)))))
      (global $symbol (export "symbol:Test:f") (mut (ref eq))
        (ref.i31 (i32.const 0)))
      (global $symbol$1 (export "symbol:Test:g") (mut (ref eq))
        (ref.i31 (i32.const 0)))
      (func
        $g_code
        (param $y (ref eq))
        (param $z (ref eq))
        (param $g_closure (ref eq))
        (result (ref eq))
        (local $s (ref eq))
        (local.set $s (local.get $g_closure))
        (local.get $s))
      (func
        $f_code
        (param $x (ref eq))
        (param $f_closure (ref eq))
        (result (ref eq))
        (local $r (ref eq))
        (local.set $r
          (array.get $block
            (struct.get $flambda_closure_1 1
              (ref.cast (ref $flambda_closure_1) (local.get $f_closure)))
            (i32.const 1)))
        (local.get $r))
      (func
        $toplevel
        (export "Test.init")
        (result (ref eq))
        (local $g (ref eq))
        (local $f (ref eq))
        (local $a (ref eq))
        (local $env (ref $block))
        (local $closure (ref eq))
        (local.set $a (global.get $symbol_Other_a))
        (local.set $env
          (array.new_fixed $block 3 (ref.i31 (i32.const 0))
            (ref.i31 (i32.const 0)) (local.get $a)))
        (local.set $closure
          (struct.new $flambda_closure_1 (ref.func $f_code) (local.get $env)))
        (array.set $block (local.get $env) (i32.const 0) (local.get $closure))
        (array.set $block (local.get $env) (i32.const 1)
          (struct.new $flambda_closure_2 (ref.func $curry_2) (ref.func $g_code)
            (local.get $env)))
        (local.set $f (local.get $closure))
        (local.set $g
          (array.get $block
            (struct.get $flambda_closure_1 1
              (ref.cast (ref $flambda_closure_1) (local.get $f)))
            (i32.const 1)))
        (global.set $symbol (local.get $f))
        (global.set $symbol$1 (local.get $g))
        (ref.i31 (i32.const 0)))
      (type $curry_2_2
        (sub final $closure_last_arg
          (struct (field (ref $function_1)) (field (ref $closure_2))
            (field (ref eq)))))
      (func
        $curry_2
        (param $x (ref eq))
        (param $f (ref eq))
        (result (ref eq))
        (struct.new $curry_2_2 (ref.func $curry_app_2_1)
          (ref.cast (ref $closure_2) (local.get $f)) (local.get $x)))
      (func
        $curry_app_2_1
        (param $x_0 (ref eq))
        (param $f (ref eq))
        (result (ref eq))
        (local $f$1 (ref $closure_2))
        (local $a (ref $closure_2))
        (local.set $f$1
          (struct.get $curry_2_2 1 (ref.cast (ref $curry_2_2) (local.get $f))))
        (return_call_ref $function_2
          (struct.get $curry_2_2 2 (ref.cast (ref $curry_2_2) (local.get $f)))
          (local.get $x_0) (local.tee $a (local.get $f$1))
          (struct.get $closure_2 1 (local.get $a)))))
    |}]

(* An environment is not allocated with [array.new_fixed] when it has 100
   slots or more in toplevel code, or more than 10,000 slots in a function. *)
let%expect_test "large environments" =
  print_wat
    [ block
        0
        [ Let (f_code, code [ x; f_closure ] 1)
        ; Let (g_code, code [ y; g_closure ] 2)
        ; Let (a, get_symbol "a")
        ; Let (f, set_of_closures [ slot 0 1, f_code ] [ 100, a ])
        ; register_symbol "f" f
        ; Let (g, set_of_closures [ slot 0 1, g_code ] [])
        ; register_symbol "g" g
        ]
        Stop
    ; block 1 [ Let (r, project_value_slot f_closure (slot 0 1) 100) ] (Return r)
    ; block 2 [ Let (h, set_of_closures [ slot 0 1, f_code ] [ 10_001, y ]) ] (Return h)
    ];
  [%expect
    {|
    (module
      (import "OCaml" "symbol:Other:a" (global $symbol_Other_a (mut (ref eq))))
      (elem declare func $f_code)
      (type $block (array (mut (ref eq))))
      (type $function_1 (func (param (ref eq) (ref eq)) (result (ref eq))))
      (type $closure (sub (struct (field (ref $function_1)))))
      (type $closure_last_arg (sub $closure (struct (field (ref $function_1)))))
      (type $flambda_closure_1
        (sub final $closure_last_arg
          (struct (field (ref $function_1)) (field (ref $block)))))
      (global $symbol (export "symbol:Test:f") (mut (ref eq))
        (ref.i31 (i32.const 0)))
      (global $a (ref $block) (array.new_fixed $block 0))
      (global $closure (ref eq)
        (struct.new $flambda_closure_1 (ref.func $g_code) (global.get $a)))
      (global $symbol$1 (export "symbol:Test:g") (mut (ref eq))
        (ref.i31 (i32.const 0)))
      (func
        $g_code
        (param $y (ref eq))
        (param $g_closure (ref eq))
        (result (ref eq))
        (local $env (ref $block))
        (local $closure (ref eq))
        (local $h (ref eq))
        (local.set $env
          (array.new $block (ref.i31 (i32.const 0)) (i32.const 10002)))
        (array.set $block (local.get $env) (i32.const 10001) (local.get $y))
        (local.set $closure
          (struct.new $flambda_closure_1 (ref.func $f_code) (local.get $env)))
        (local.set $h (local.get $closure))
        (local.get $h))
      (func
        $f_code
        (param $x (ref eq))
        (param $f_closure (ref eq))
        (result (ref eq))
        (local $r (ref eq))
        (local.set $r
          (array.get $block
            (struct.get $flambda_closure_1 1
              (ref.cast (ref $flambda_closure_1) (local.get $f_closure)))
            (i32.const 100)))
        (local.get $r))
      (func
        $toplevel
        (export "Test.init")
        (result (ref eq))
        (local $f (ref eq))
        (local $a (ref eq))
        (local $env (ref $block))
        (local $closure (ref eq))
        (local.set $a (global.get $symbol_Other_a))
        (local.set $env
          (array.new $block (ref.i31 (i32.const 0)) (i32.const 101)))
        (array.set $block (local.get $env) (i32.const 100) (local.get $a))
        (local.set $closure
          (struct.new $flambda_closure_1 (ref.func $f_code) (local.get $env)))
        (local.set $f (local.get $closure))
        (global.set $symbol (local.get $f))
        (global.set $symbol$1 (global.get $closure))
        (ref.i31 (i32.const 0))))
    |}]

let%expect_test "direct calls" =
  print_wat
    [ block
        0
        [ Let (f_code, code [ x; f_closure ] 1)
        ; Let (g_code, code [ y; g_closure ] 2)
        ; Let (a, get_symbol "a")
        ; Let (c, get_symbol "c")
        ; Let (s, apply_code ~closure:c g_code [ a ])
        ; register_symbol "s" s
        ]
        Stop
    ; block 1 [] (Return x)
    ; (* Without a closure. *)
      block 2 [ Let (r, apply_code f_code [ y ]) ] (Return r)
    ];
  [%expect
    {|
    (module
      (import "OCaml" "symbol:Other:a" (global $symbol_Other_a (mut (ref eq))))
      (import "OCaml" "symbol:Other:c" (global $symbol_Other_c (mut (ref eq))))
      (global $symbol (export "symbol:Test:s") (mut (ref eq))
        (ref.i31 (i32.const 0)))
      (func
        $g_code
        (param $y (ref eq))
        (param $g_closure (ref eq))
        (result (ref eq))
        (local $r (ref eq))
        (return_call $f_code (local.get $y) (ref.i31 (i32.const 0))))
      (func
        $f_code
        (param $x (ref eq))
        (param $f_closure (ref eq))
        (result (ref eq))
        (local.get $x))
      (func
        $toplevel
        (export "Test.init")
        (result (ref eq))
        (local $c (ref eq))
        (local $a (ref eq))
        (local $s (ref eq))
        (local.set $a (global.get $symbol_Other_a))
        (local.set $c (global.get $symbol_Other_c))
        (local.set $s (call $g_code (local.get $a) (local.get $c)))
        (global.set $symbol (local.get $s))
        (ref.i31 (i32.const 0))))
    |}]

let%expect_test "exported and external code" =
  print_wat
    [ block
        0
        [ Let (f_code, code ~export:"f_code" [ x; f_closure ] 1)
        ; (* The code that this unit exports. *)
          Let (g_code, external_code "f_code" ~arity:1)
        ; Let (h_code, external_code "h_code" ~arity:1)
        ; Let (a, get_symbol "a")
        ; Let (r, apply_code g_code [ a ])
        ; Let (s, apply_code h_code [ r ])
        ; register_symbol "s" s
        ; Let (h, set_of_closures [ slot 0 1, h_code ] [])
        ; register_symbol "h" h
        ]
        Stop
    ; block 1 [] (Return x)
    ];
  [%expect
    {|
    (module
      (import "OCaml" "code:h_code"
        (func $code_h_code (param (ref eq) (ref eq)) (result (ref eq))))
      (import "OCaml" "symbol:Other:a" (global $symbol_Other_a (mut (ref eq))))
      (global $symbol (export "symbol:Test:s") (mut (ref eq))
        (ref.i31 (i32.const 0)))
      (type $block (array (mut (ref eq))))
      (global $a (ref $block) (array.new_fixed $block 0))
      (type $function_1 (func (param (ref eq) (ref eq)) (result (ref eq))))
      (type $closure (sub (struct (field (ref $function_1)))))
      (type $closure_last_arg (sub $closure (struct (field (ref $function_1)))))
      (type $flambda_closure_1
        (sub final $closure_last_arg
          (struct (field (ref $function_1)) (field (ref $block)))))
      (global $closure (ref eq)
        (struct.new $flambda_closure_1 (ref.func $code_h_code) (global.get $a)))
      (global $symbol$1 (export "symbol:Test:h") (mut (ref eq))
        (ref.i31 (i32.const 0)))
      (func
        $f_code
        (export "code:f_code")
        (param $x (ref eq))
        (param $f_closure (ref eq))
        (result (ref eq))
        (local.get $x))
      (func
        $toplevel
        (export "Test.init")
        (result (ref eq))
        (local $a (ref eq))
        (local $s (ref eq))
        (local $r (ref eq))
        (local.set $a (global.get $symbol_Other_a))
        (local.set $r (call $f_code (local.get $a) (ref.i31 (i32.const 0))))
        (local.set $s (call $code_h_code (local.get $r) (ref.i31 (i32.const 0))))
        (global.set $symbol (local.get $s))
        (global.set $symbol$1 (global.get $closure))
        (ref.i31 (i32.const 0))))
    |}]

let%expect_test "toplevel variable that code uses" =
  print_wat
    [ block
        0
        [ Let (f_code, code [ x; f_closure ] 1)
        ; Let (f, set_of_closures [ slot 0 1, f_code ] [])
        ; register_symbol "f" f
        ; (* Bound after the code. *)
          Let (a, get_symbol "a")
        ]
        Stop
    ; block 1 [ Let (r, Block (0, [| x; a |], Plain_block, Immutable)) ] (Return r)
    ];
  [%expect
    {|
    (module
      (import "OCaml" "symbol:Other:a" (global $symbol_Other_a (mut (ref eq))))
      (type $block (array (mut (ref eq))))
      (global $b (ref $block) (array.new_fixed $block 0))
      (type $function_1 (func (param (ref eq) (ref eq)) (result (ref eq))))
      (type $closure (sub (struct (field (ref $function_1)))))
      (type $closure_last_arg (sub $closure (struct (field (ref $function_1)))))
      (type $flambda_closure_1
        (sub final $closure_last_arg
          (struct (field (ref $function_1)) (field (ref $block)))))
      (global $closure (ref eq)
        (struct.new $flambda_closure_1 (ref.func $f_code) (global.get $b)))
      (global $symbol (export "symbol:Test:f") (mut (ref eq))
        (ref.i31 (i32.const 0)))
      (global $a (mut (ref eq)) (ref.i31 (i32.const 0)))
      (func
        $f_code
        (param $x (ref eq))
        (param $f_closure (ref eq))
        (result (ref eq))
        (local $r (ref $block))
        (local.set $r
          (array.new_fixed $block 3 (ref.i31 (i32.const 0)) (local.get $x)
            (global.get $a)))
        (local.get $r))
      (func
        $toplevel
        (export "Test.init")
        (result (ref eq))
        (global.set $symbol (global.get $closure))
        (global.set $a (global.get $symbol_Other_a))
        (ref.i31 (i32.const 0))))
    |}]

let%expect_test "closure in code" =
  print_wat
    [ block
        0
        [ Let (f_code, code [ x; f_closure ] 1)
        ; Let (f, set_of_closures [ slot 0 1, f_code ] [])
        ; register_symbol "f" f
        ]
        Stop
    ; block 1 [ Let (g, Closure ([ y ], (2, []), (None, None))) ] (Return g)
    ; block 2 [ Let (r, Block (0, [| x; y |], Plain_block, Immutable)) ] (Return r)
    ];
  [%expect
    {|
    (module
      (elem declare func $g)
      (type $block (array (mut (ref eq))))
      (global $a (ref $block) (array.new_fixed $block 0))
      (type $function_1 (func (param (ref eq) (ref eq)) (result (ref eq))))
      (type $closure (sub (struct (field (ref $function_1)))))
      (type $closure_last_arg (sub $closure (struct (field (ref $function_1)))))
      (type $flambda_closure_1
        (sub final $closure_last_arg
          (struct (field (ref $function_1)) (field (ref $block)))))
      (global $closure (ref eq)
        (struct.new $flambda_closure_1 (ref.func $f_code) (global.get $a)))
      (global $symbol (export "symbol:Test:f") (mut (ref eq))
        (ref.i31 (i32.const 0)))
      (type $env_1_0
        (sub final $closure_last_arg
          (struct (field (ref $function_1)) (field (ref eq)))))
      (func
        $g
        (param $y (ref eq))
        (param $g (ref eq))
        (result (ref eq))
        (local $env (ref $env_1_0))
        (local $r (ref $block))
        (local.set $env (ref.cast (ref $env_1_0) (local.get $g)))
        (local.set $r
          (array.new_fixed $block 3 (ref.i31 (i32.const 0))
            (struct.get $env_1_0 1 (local.get $env)) (local.get $y)))
        (local.get $r))
      (func
        $f_code
        (param $x (ref eq))
        (param $f_closure (ref eq))
        (result (ref eq))
        (local $g (ref $env_1_0))
        (local.set $g (struct.new $env_1_0 (ref.func $g) (local.get $x)))
        (local.get $g))
      (func
        $toplevel
        (export "Test.init")
        (result (ref eq))
        (global.set $symbol (global.get $closure))
        (ref.i31 (i32.const 0))))
    |}]

let%expect_test "set of closures that a closure uses" =
  print_wat
    [ block
        0
        [ Let (f_code, code [ x; f_closure ] 1)
        ; Let (c, Constant (int 5))
        ; Let (f, set_of_closures [ slot 0 1, f_code ] [ 2, c ])
        ; (* [g] does not capture [f], which is a global variable. *)
          Let (g, Closure ([ y ], (2, []), (None, None)))
        ; register_symbol "g" g
        ]
        Stop
    ; block 1 [] (Return x)
    ; block 2 [ Let (r, apply f [ y ]) ] (Return r)
    ];
  [%expect
    {|
    (module
      (type $block (array (mut (ref eq))))
      (type $function_1 (func (param (ref eq) (ref eq)) (result (ref eq))))
      (type $closure (sub (struct (field (ref $function_1)))))
      (type $closure_last_arg (sub $closure (struct (field (ref $function_1)))))
      (type $flambda_closure_1
        (sub final $closure_last_arg
          (struct (field (ref $function_1)) (field (ref $block)))))
      (global $f (ref $flambda_closure_1)
        (struct.new $flambda_closure_1 (ref.func $f_code)
          (array.new_fixed $block 3 (ref.i31 (i32.const 0))
            (ref.i31 (i32.const 0)) (ref.i31 (i32.const 5)))))
      (global $g (ref eq) (struct.new $closure_last_arg (ref.func $g)))
      (global $symbol (export "symbol:Test:g") (mut (ref eq))
        (ref.i31 (i32.const 0)))
      (func
        $g
        (param $y (ref eq))
        (param $g (ref eq))
        (result (ref eq))
        (local $r (ref eq))
        (return_call $f_code (local.get $y) (global.get $f)))
      (func
        $f_code
        (param $x (ref eq))
        (param $f_closure (ref eq))
        (result (ref eq))
        (local.get $x))
      (func
        $toplevel
        (export "Test.init")
        (result (ref eq))
        (global.set $symbol (global.get $g))
        (ref.i31 (i32.const 0))))
    |}]

(* Flambda code can only refer to symbols, so a lifted closure that captures a
   toplevel variable reads it back from its closure symbol. [Flow] replaces the
   projection with the variable, which [Code] can refer to directly. *)
let%expect_test "value slot projected from a known toplevel closure" =
  print_wat
    [ block
        0
        [ Let (f_code, code [ x; f_closure ] 1)
        ; Let (a, get_symbol "a")
        ; Let (f, set_of_closures [ slot 0 1, f_code ] [ 2, a ])
        ; register_symbol "f" f
        ]
        Stop
    ; block 1 [ Let (r, project_value_slot f (slot 0 1) 2) ] (Return r)
    ];
  [%expect
    {|
    (module
      (import "OCaml" "symbol:Other:a" (global $symbol_Other_a (mut (ref eq))))
      (elem declare func $f_code)
      (global $a (mut (ref eq)) (ref.i31 (i32.const 0)))
      (type $block (array (mut (ref eq))))
      (type $function_1 (func (param (ref eq) (ref eq)) (result (ref eq))))
      (type $closure (sub (struct (field (ref $function_1)))))
      (type $closure_last_arg (sub $closure (struct (field (ref $function_1)))))
      (type $flambda_closure_1
        (sub final $closure_last_arg
          (struct (field (ref $function_1)) (field (ref $block)))))
      (global $symbol (export "symbol:Test:f") (mut (ref eq))
        (ref.i31 (i32.const 0)))
      (func
        $f_code
        (param $x (ref eq))
        (param $f_closure (ref eq))
        (result (ref eq))
        (global.get $a))
      (func
        $toplevel
        (export "Test.init")
        (result (ref eq))
        (local $f (ref $flambda_closure_1))
        (global.set $a (global.get $symbol_Other_a))
        (local.set $f
          (struct.new $flambda_closure_1 (ref.func $f_code)
            (array.new_fixed $block 3 (ref.i31 (i32.const 0))
              (ref.i31 (i32.const 0)) (global.get $a))))
        (global.set $symbol (local.get $f))
        (ref.i31 (i32.const 0))))
    |}]

let%expect_test "value slot projected through a function slot projection" =
  let f_slot = slot 0 1 in
  let g_slot = slot 1 2 in
  print_wat
    [ block
        0
        [ Let (f_code, code [ x; f_closure ] 1)
        ; Let (g_code, code [ y; z; g_closure ] 2)
        ; Let (a, get_symbol "a")
        ; Let (f, set_of_closures [ f_slot, f_code; g_slot, g_code ] [ 2, a ])
        ; Let (g, project_function_slot f f_slot g_slot)
        ; register_symbol "g" g
        ]
        Stop
    ; block 1 [] (Return x)
    ; block 2 [ Let (r, project_value_slot g g_slot 2) ] (Return r)
    ];
  [%expect
    {|
    (module
      (import "OCaml" "symbol:Other:a" (global $symbol_Other_a (mut (ref eq))))
      (elem declare func $g_code $f_code $curry_2 $curry_app_2_1)
      (global $a (mut (ref eq)) (ref.i31 (i32.const 0)))
      (type $block (array (mut (ref eq))))
      (type $function_1 (func (param (ref eq) (ref eq)) (result (ref eq))))
      (type $closure (sub (struct (field (ref $function_1)))))
      (type $closure_last_arg (sub $closure (struct (field (ref $function_1)))))
      (type $flambda_closure_1
        (sub final $closure_last_arg
          (struct (field (ref $function_1)) (field (ref $block)))))
      (type $function_2
        (func (param (ref eq) (ref eq) (ref eq)) (result (ref eq))))
      (type $closure_2
        (sub $closure
          (struct (field (ref $function_1)) (field (ref $function_2)))))
      (type $flambda_closure_2
        (sub final $closure_2
          (struct (field (ref $function_1)) (field (ref $function_2))
            (field (ref $block)))))
      (global $symbol (export "symbol:Test:g") (mut (ref eq))
        (ref.i31 (i32.const 0)))
      (func
        $g_code
        (param $y (ref eq))
        (param $z (ref eq))
        (param $g_closure (ref eq))
        (result (ref eq))
        (global.get $a))
      (func
        $f_code
        (param $x (ref eq))
        (param $f_closure (ref eq))
        (result (ref eq))
        (local.get $x))
      (func
        $toplevel
        (export "Test.init")
        (result (ref eq))
        (local $g (ref eq))
        (local $f (ref eq))
        (local $env (ref $block))
        (local $closure (ref eq))
        (global.set $a (global.get $symbol_Other_a))
        (local.set $env
          (array.new_fixed $block 3 (ref.i31 (i32.const 0))
            (ref.i31 (i32.const 0)) (global.get $a)))
        (local.set $closure
          (struct.new $flambda_closure_1 (ref.func $f_code) (local.get $env)))
        (array.set $block (local.get $env) (i32.const 0) (local.get $closure))
        (array.set $block (local.get $env) (i32.const 1)
          (struct.new $flambda_closure_2 (ref.func $curry_2) (ref.func $g_code)
            (local.get $env)))
        (local.set $f (local.get $closure))
        (local.set $g
          (array.get $block
            (struct.get $flambda_closure_1 1
              (ref.cast (ref $flambda_closure_1) (local.get $f)))
            (i32.const 1)))
        (global.set $symbol (local.get $g))
        (ref.i31 (i32.const 0)))
      (type $curry_2_2
        (sub final $closure_last_arg
          (struct (field (ref $function_1)) (field (ref $closure_2))
            (field (ref eq)))))
      (func
        $curry_2
        (param $x (ref eq))
        (param $f (ref eq))
        (result (ref eq))
        (struct.new $curry_2_2 (ref.func $curry_app_2_1)
          (ref.cast (ref $closure_2) (local.get $f)) (local.get $x)))
      (func
        $curry_app_2_1
        (param $x_0 (ref eq))
        (param $f (ref eq))
        (result (ref eq))
        (local $f$1 (ref $closure_2))
        (local $a (ref $closure_2))
        (local.set $f$1
          (struct.get $curry_2_2 1 (ref.cast (ref $curry_2_2) (local.get $f))))
        (return_call_ref $function_2
          (struct.get $curry_2_2 2 (ref.cast (ref $curry_2_2) (local.get $f)))
          (local.get $x_0) (local.tee $a (local.get $f$1))
          (struct.get $closure_2 1 (local.get $a)))))
    |}]

let%expect_test "unboxed floats" =
  let hint : Optimization_hint.closure_hint =
    { params = [ Float ]
    ; return = Float
    ; inline = Default_inline
    ; specialise = Default_specialise
    ; is_a_functor = false
    }
  in
  let add_float x y = extern "caml_add_float" [ Pv x; Pv y ] in
  print_wat
    [ block
        0
        [ Let (f_code, code ~hint [ x; f_closure ] 1)
        ; Let (a, get_symbol "a")
        ; Let (b, add_float a a)
        ; (* Arguments and value slots are boxed. *)
          Let (s, apply_code f_code [ b ])
        ; register_symbol "s" s
        ; Let (f, set_of_closures [ slot 0 1, f_code ] [ 2, b ])
        ; register_symbol "f" f
        ]
        Stop
    ; block 1 [ Let (r, add_float x x) ] (Return r)
    ];
  [%expect
    {|
    (module
      (import "OCaml" "symbol:Other:a" (global $symbol_Other_a (mut (ref eq))))
      (elem declare func $f_code)
      (type $float (struct (field f64)))
      (global $symbol (export "symbol:Test:s") (mut (ref eq))
        (ref.i31 (i32.const 0)))
      (type $block (array (mut (ref eq))))
      (type $function_1 (func (param (ref eq) (ref eq)) (result (ref eq))))
      (type $closure (sub (struct (field (ref $function_1)))))
      (type $closure_last_arg (sub $closure (struct (field (ref $function_1)))))
      (type $flambda_closure_1
        (sub final $closure_last_arg
          (struct (field (ref $function_1)) (field (ref $block)))))
      (global $symbol$1 (export "symbol:Test:f") (mut (ref eq))
        (ref.i31 (i32.const 0)))
      (func
        $f_code
        (param $x (ref eq))
        (param $f_closure (ref eq))
        (result (ref eq))
        (local $r f64)
        (local.set $r
          (f64.add (struct.get $float 0 (ref.cast (ref $float) (local.get $x)))
            (struct.get $float 0 (ref.cast (ref $float) (local.get $x)))))
        (struct.new $float (local.get $r)))
      (func
        $toplevel
        (export "Test.init")
        (result (ref eq))
        (local $f (ref $flambda_closure_1))
        (local $b f64)
        (local $a (ref eq))
        (local $s (ref eq))
        (local.set $a (global.get $symbol_Other_a))
        (local.set $b
          (f64.add (struct.get $float 0 (ref.cast (ref $float) (local.get $a)))
            (struct.get $float 0 (ref.cast (ref $float) (local.get $a)))))
        (local.set $s
          (call $f_code (struct.new $float (local.get $b))
            (ref.i31 (i32.const 0))))
        (global.set $symbol (local.get $s))
        (local.set $f
          (struct.new $flambda_closure_1 (ref.func $f_code)
            (array.new_fixed $block 3 (ref.i31 (i32.const 0))
              (ref.i31 (i32.const 0)) (struct.new $float (local.get $b)))))
        (global.set $symbol$1 (local.get $f))
        (ref.i31 (i32.const 0))))
    |}]

(* The programs below are run. They print integers with this primitive. *)

let stubs =
  {|
(module
   (import "bindings" "log" (func $log (param anyref)))
   (func (export "jsir_test_print") (param $x (ref eq)) (result (ref eq))
      (call $log (local.get $x))
      (ref.i31 (i32.const 0))))
|}

let print x = Let (var "_", extern "jsir_test_print" [ Pv x ])

let write_stubs () =
  let oc = open_out_text "stubs.wat" in
  output_string oc stubs;
  close_out oc

let run file = print_string (run_javascript (Filetype.js_file_of_path file))

(* Compiles a whole program and runs it. *)
let compile_and_run blocks =
  with_temp_dir ~f:(fun () ->
      write_stubs ();
      Jsir.write_jsir_file "test.cm-jsir-wasm" (jsir_file ~whole_program:true blocks);
      compile [ "stubs.wat"; "test.cm-jsir-wasm"; "-o"; "test.js" ];
      run "test.js")

(* Compiles the compilation units [A] and [B] separately, links them and runs
   the program. *)
let compile_link_and_run unit_a unit_b =
  with_temp_dir ~f:(fun () ->
      write_stubs ();
      Jsir.write_jsir_file "a.cm-jsir-wasm" unit_a;
      Jsir.write_jsir_file "b.cm-jsir-wasm" unit_b;
      compile [ "a.cm-jsir-wasm"; "-o"; "a.wasmo" ];
      compile [ "b.cm-jsir-wasm"; "-o"; "b.wasmo" ];
      wasm_of_ocaml
        [ "build-runtime"; "--enable=portable-int"; "stubs.wat"; "-o"; "runtime.wasma" ]
      |> print_string;
      wasm_of_ocaml
        [ "link"
        ; "--enable=portable-int"
        ; "runtime.wasma"
        ; "a.wasmo"
        ; "b.wasmo"
        ; "-o"
        ; "test.js"
        ]
      |> print_string;
      run "test.js")

let constants =
  [ Let (n1, Constant (int 1))
  ; Let (n2, Constant (int 2))
  ; Let (n100, Constant (int 100))
  ]

let add x y = extern "%int_add" [ Pv x; Pv y ]

(* The body of [f_code x y = x + y + n], where [n] is the value slot 2 of the
   function slot [f_slot]. *)

let f_slot = slot 0 2

let f_code_body pc =
  block
    pc
    [ Let (a, project_value_slot f_closure f_slot 2); Let (b, add x y); Let (r, add a b) ]
    (Return r)

let%expect_test "applications" =
  compile_and_run
    [ block
        0
        (constants
        @ [ Let (f_code, code [ x; y; f_closure ] 1)
          ; Let (f, set_of_closures [ f_slot, f_code ] [ 2, n100 ])
          ; Let (s, apply_code ~closure:f f_code [ n1; n1 ])
          ; print s
          ; Let (t, apply ~exact:true f [ n1; n2 ])
          ; print t
          ; Let (u, apply f [ n2; n2 ])
          ; print u
          ; (* Partial application. *)
            Let (c, apply f [ n2 ])
          ; Let (v, apply c [ n100 ])
          ; print v
          ; (* [g_code z] is the closure of [f_code] with the value slot [z].
               It is applied to too many arguments. *)
            Let (g_code, code [ z; g_closure ] 2)
          ; Let (g, set_of_closures [ slot 0 1, g_code ] [])
          ; Let (w, apply g [ n1; n2; n2 ])
          ; print w
          ])
        Stop
    ; f_code_body 1
    ; block 2 [ Let (h, set_of_closures [ f_slot, f_code ] [ 2, z ]) ] (Return h)
    ];
  [%expect {|
    102
    103
    104
    202
    5
    |}]

let%expect_test "functions of the same set of closures" =
  let f_slot = slot 0 1 in
  let g_slot = slot 1 1 in
  compile_and_run
    [ block
        0
        (constants
        @ [ Let (f_code, code [ x; f_closure ] 1)
          ; Let (g_code, code [ y; g_closure ] 2)
          ; Let (f, set_of_closures [ f_slot, f_code; g_slot, g_code ] [ 2, n100 ])
          ; Let (g, project_function_slot f f_slot g_slot)
          ; Let (h, project_function_slot g g_slot f_slot)
          ; Let (t, apply f [ n1 ])
          ; print t
          ; Let (u, apply g [ n2 ])
          ; print u
          ; Let (v, apply h [ n100 ])
          ; print v
          ])
        Stop
    ; (* [f_code x = g x] and [g_code y = y + n], where [n] is a value slot. *)
      block
        1
        [ Let (a, project_function_slot f_closure f_slot g_slot); Let (r, apply a [ x ]) ]
        (Return r)
    ; block
        2
        [ Let (b, project_value_slot g_closure g_slot 2); Let (s, add y b) ]
        (Return s)
    ];
  [%expect {|
    101
    102
    200
    |}]

let%expect_test "code and closures of another compilation unit" =
  let unit_a =
    jsir_file
      ~name:"A"
      ~whole_program:false
      [ block
          0
          [ Let (f_code, code ~export:"f_code" [ x; y; f_closure ] 1)
          ; Let (n100, Constant (int 100))
          ; Let (f, set_of_closures [ f_slot, f_code ] [ 2, n100 ])
          ; register_symbol ~unit:"A" "f" f
          ]
          Stop
      ; f_code_body 1
      ]
  in
  let unit_b =
    jsir_file
      ~name:"B"
      ~imports:[ "A" ]
      ~whole_program:false
      [ block
          0
          (constants
          @ [ Let (f_code, external_code "f_code" ~arity:2)
            ; Let (f, get_symbol ~unit:"A" "f")
            ; Let (s, apply f [ n1; n2 ])
            ; print s
            ; Let (t, apply_code ~closure:f f_code [ n2; n2 ])
            ; print t
            ; Let (g, set_of_closures [ f_slot, f_code ] [ 2, n1 ])
            ; Let (u, apply g [ n1; n2 ])
            ; print u
            ; Let (v, project_value_slot f f_slot 2)
            ; print v
            ])
          Stop
      ]
  in
  compile_link_and_run unit_a unit_b;
  [%expect {|
    103
    104
    4
    100
    |}]

(* The toplevel variables that code uses are stored in globals, except those
   defined in a loop, which take several values: these are stored in globals
   that are not constants, so that closures capture their values. *)

let i, j, n0 = var "i", var "j", var "n0"

(* The end of the body of a loop that [i] counts the iterations of: block [pc],
   which starts the body, is run twice. *)
let next_iteration pc ~exit =
  ( [ Let (n1, Constant (int 1))
    ; Let (j, add i n1)
    ; Let (n2, Constant (int 2))
    ; Let (b, Prim (Lt, [ Pv j; Pv n2 ]))
    ]
  , Cond (b, (pc, [ j ]), exit) )

let%expect_test "loop variables that code uses" =
  let next, branch = next_iteration 1 ~exit:(2, []) in
  print_wat
    [ block
        0
        [ Let (f_code, code [ x; f_closure ] 3)
        ; Let (f, set_of_closures [ slot 0 1, f_code ] [])
        ; register_symbol "f" f
        ; Let (n0, Constant (int 0))
        ]
        (Branch (1, [ n0 ]))
    ; block
        ~params:[ i ]
        1
        ([ (* A new reference is allocated at each iteration, although it is
              allocated with a constant expression. *)
           Let (c, Block (0, [| n0 |], Plain_block, Maybe_mutable))
         ; (* [g] captures the value of the global of [c], which [f_code]
              reads. *)
           Let (g, Closure ([ y ], (4, []), (None, None)))
         ; register_symbol "g" g
         ]
        @ next)
        branch
    ; block 2 [] Stop
    ; block 3 [ Let (r, Block (0, [| x; c; i |], Plain_block, Immutable)) ] (Return r)
    ; block 4 [ Let (s, Block (0, [| y; c |], Plain_block, Immutable)) ] (Return s)
    ];
  [%expect
    {|
    (module
      (elem declare func $g)
      (type $block (array (mut (ref eq))))
      (global $a (ref $block) (array.new_fixed $block 0))
      (type $function_1 (func (param (ref eq) (ref eq)) (result (ref eq))))
      (type $closure (sub (struct (field (ref $function_1)))))
      (type $closure_last_arg (sub $closure (struct (field (ref $function_1)))))
      (type $flambda_closure_1
        (sub final $closure_last_arg
          (struct (field (ref $function_1)) (field (ref $block)))))
      (global $closure (ref eq)
        (struct.new $flambda_closure_1 (ref.func $f_code) (global.get $a)))
      (global $symbol (export "symbol:Test:f") (mut (ref eq))
        (ref.i31 (i32.const 0)))
      (global $i (mut (ref eq)) (ref.i31 (i32.const 0)))
      (global $c (mut (ref $block)) (global.get $a))
      (type $env_1_0
        (sub final $closure_last_arg
          (struct (field (ref $function_1)) (field (ref $block)))))
      (global $symbol$1 (export "symbol:Test:g") (mut (ref eq))
        (ref.i31 (i32.const 0)))
      (type $ocaml_large_int (struct (field i64)))
      (func
        $f_code
        (param $x (ref eq))
        (param $f_closure (ref eq))
        (result (ref eq))
        (local $r (ref $block))
        (local.set $r
          (array.new_fixed $block 4 (ref.i31 (i32.const 0)) (local.get $x)
            (global.get $c) (global.get $i)))
        (local.get $r))
      (func
        $g
        (param $y (ref eq))
        (param $g (ref eq))
        (result (ref eq))
        (local $env (ref $env_1_0))
        (local $s (ref $block))
        (local.set $env (ref.cast (ref $env_1_0) (local.get $g)))
        (local.set $s
          (array.new_fixed $block 3 (ref.i31 (i32.const 0)) (local.get $y)
            (struct.get $env_1_0 1 (local.get $env))))
        (local.get $s))
      (func
        $toplevel
        (export "Test.init")
        (result (ref eq))
        (local $g (ref $env_1_0))
        (local $b i32)
        (local $j i64)
        (local $a (ref eq))
        (local $c i64)
        (global.set $symbol (global.get $closure))
        (global.set $i (ref.i31 (i32.const 0)))
        (loop (result (ref eq))
          (global.set $c
            (array.new_fixed $block 2 (ref.i31 (i32.const 0))
              (ref.i31 (i32.const 0))))
          (local.set $g (struct.new $env_1_0 (ref.func $g) (global.get $c)))
          (global.set $symbol$1 (local.get $g))
          (local.set $j
            (i64.add (local.set $a (global.get $i))
              (if (result i64) (ref.test (ref i31) (local.get $a))
                (then
                  (i64.extend_i32_s
                    (i31.get_s (ref.cast (ref i31) (local.get $a)))))
                (else
                  (struct.get $ocaml_large_int 0
                    (ref.cast (ref $ocaml_large_int) (local.get $a)))))
              (i64.extend_i32_s (i32.const 1))))
          (local.set $b
            (i64.lt_s
              (i64.shr_s (i64.shl (local.get $j) (i64.const 1)) (i64.const 1))
              (i64.extend_i32_s (i32.const 2))))
          (if (result (ref eq)) (local.get $b)
            (then
              (local.set $c
                (i64.shr_s (i64.shl (local.get $j) (i64.const 1)) (i64.const 1)))
              (global.set $i
                (if (result (ref eq))
                  (i64.lt_u (i64.add (local.get $c) (i64.const 1073741824))
                    (i64.const 2147483648))
                  (then (ref.i31 (i32.wrap_i64 (local.get $c))))
                  (else (struct.new $ocaml_large_int (local.get $c)))))
              (br 1))
            (else (ref.i31 (i32.const 0)))))))
    |}]

let%expect_test "loop variables that code uses, at run time" =
  let cells, closures, d, e = var "cells", var "closures", var "d", var "e" in
  let print_field x n =
    let field = var "field" in
    [ Let (field, Field (x, n, Non_float)); print field ]
  in
  let print_field_of_field x n =
    let field = var "field" in
    Let (field, Field (x, n, Non_float)) :: print_field field 0
  in
  let next, branch = next_iteration 1 ~exit:(2, [ d ]) in
  compile_and_run
    [ block
        0
        [ Let (f_code, code [ x; f_closure ] 3)
        ; Let (g_code, code [ y; g_closure ] 4)
        ; Let (n0, Constant (int 0))
        ; Let (n100, Constant (int 100))
        ; Let (cells, Block (0, [| n0; n0 |], Plain_block, Maybe_mutable))
        ; Let (closures, Block (0, [| n0; n0 |], Plain_block, Maybe_mutable))
        ]
        (Branch (1, [ n0 ]))
    ; block
        ~params:[ i ]
        1
        ([ Let (c, Block (0, [| n0 |], Plain_block, Maybe_mutable))
         ; Array_set (cells, i, c)
         ; Let (d, Block (0, [| i |], Plain_block, Immutable))
         ; Let (g, Closure ([ z ], (5, []), (None, None)))
         ; Array_set (closures, i, g)
         ]
        @ next)
        branch
    ; block
        ~params:[ e ]
        2
        ((* [g_code] reads the field of [t]. The optimizer replaces this field
            with [e], then with [d], which is defined in the loop. *)
         [ Let (t, Block (0, [| e |], Plain_block, Immutable))
         ; Let (u, apply_code f_code [ n100 ])
         ]
        (* [f_code] has only changed the last reference. *)
        @ print_field_of_field cells 0
        @ print_field_of_field cells 1
        @ [ Let (v, apply_code g_code [ n0 ]) ]
        @ print_field v 0
        (* Each closure has captured the value of [d] at its iteration. *)
        @ [ Let (f, Field (closures, 0, Non_float)); Let (r, apply f [ n0 ]) ]
        @ print_field r 0
        @ [ Let (h, Field (closures, 1, Non_float)); Let (s, apply h [ n0 ]) ]
        @ print_field s 0)
        Stop
    ; block 3 [ Set_field (c, 0, Non_float, x) ] (Return x)
    ; block 4 [ Let (a, Field (t, 0, Non_float)) ] (Return a)
    ; block 5 [] (Return d)
    ];
  [%expect {|
    0
    100
    1
    0
    1
    |}]

(* Flambda kinds. The variables of these programs are local to them, as the
   kinds of variables are kept in mutable state. *)

let with_kind (kind : Kind.t) x =
  Var.set_kind x kind;
  x

let kinded kind name = with_kind kind (var name)

let convert conversion x = Prim (Number_conversion.prim conversion, [ Pv x ])

let float_constant x = Constant (Float (Int64.bits_of_float x))

let print_float x =
  let n = var "n" in
  [ Let (n, extern "caml_int_of_float" [ Pv x ]); print n ]

(* [scale_code x n y = x *. float n +. Int64.to_float y], whose parameters
   and result have naked kinds. *)

let scale_kinds : Kind.t list * Kind.t =
  [ Naked_float; Tagged_immediate; Naked_int64 ], Naked_float

let scale_code_definition ?export scale_code pc =
  let x = kinded Naked_float "x" in
  let n = kinded Tagged_immediate "n" in
  let y = kinded Naked_int64 "y" in
  let n' = kinded Naked_float "n'" in
  let y' = kinded Naked_float "y'" in
  let p = kinded Naked_float "p" in
  let r = kinded Naked_float "r" in
  ( Let (scale_code, code ?export ~kinds:scale_kinds [ x; n; y; var "scale_closure" ] pc)
  , block
      pc
      [ Let (n', extern "caml_float_of_int" [ Pv n ])
      ; Let (y', extern "caml_int64_to_float" [ Pv y ])
      ; Let (p, extern "caml_mul_float" [ Pv x; Pv n' ])
      ; Let (r, extern "caml_add_float" [ Pv p; Pv y' ])
      ]
      (Return r) )

let%expect_test "Flambda kinds: signature of code and of its closures" =
  let scale_code = var "scale_code" in
  let scale_code_binding, scale_code_body = scale_code_definition scale_code 1 in
  let x = kinded Naked_float "x" in
  let y = kinded Naked_int64 "y" in
  let r = kinded Naked_float "r" in
  let b = kinded Value "b" in
  let n, f = var "n", var "f" in
  print_wat
    [ block
        0
        [ scale_code_binding
        ; Let (x, float_constant 1.5)
        ; Let (n, Constant (int 2))
        ; Let (y, Constant (Int64 4L))
        ; (* A direct call passes naked numbers unboxed. *)
          Let (r, apply_code scale_code [ x; n; y ])
        ; Let (b, convert (Box Float) r)
        ; register_symbol "b" b
        ; (* Closures are called with the uniform calling convention, so the
             closure holds a wrapper. *)
          Let (f, set_of_closures [ slot 0 3, scale_code ] [])
        ; register_symbol "f" f
        ]
        Stop
    ; scale_code_body
    ];
  [%expect
    {|
    (module
      (elem declare func $curry_3_2 $curry_app_3_1)
      (type $float (struct (field f64)))
      (global $symbol (export "symbol:Test:b") (mut (ref eq))
        (ref.i31 (i32.const 0)))
      (type $string (array (mut i8)))
      (type $compare (func (param (ref eq) (ref eq) i32) (result i32)))
      (type $hash (func (param (ref eq)) (result i32)))
      (type $fixed_length (struct (field i32) (field i32)))
      (type $serialize (func (param (ref eq) (ref eq)) (result i32 i32)))
      (type $deserialize (func (param (ref eq)) (result (ref eq) i32)))
      (type $dup (func (param (ref eq)) (result (ref eq))))
      (type $custom_operations
        (struct (field (ref $string)) (field (ref null $compare))
          (field (ref null $compare)) (field (ref null $hash))
          (field (ref null $fixed_length)) (field (ref null $serialize))
          (field (ref null $deserialize)) (field (ref null $dup))))
      (type $custom (sub (struct (field (ref $custom_operations)))))
      (type $int64
        (sub final $custom (struct (field (ref $custom_operations)) (field i64))))
      (type $block (array (mut (ref eq))))
      (global $a (ref $block) (array.new_fixed $block 0))
      (type $function_1 (func (param (ref eq) (ref eq)) (result (ref eq))))
      (type $closure (sub (struct (field (ref $function_1)))))
      (type $function_3
        (func (param (ref eq) (ref eq) (ref eq) (ref eq)) (result (ref eq))))
      (type $closure_3
        (sub $closure
          (struct (field (ref $function_1)) (field (ref $function_3)))))
      (type $flambda_closure_3
        (sub final $closure_3
          (struct (field (ref $function_1)) (field (ref $function_3))
            (field (ref $block)))))
      (global $closure (ref eq)
        (struct.new $flambda_closure_3 (ref.func $curry_3) (ref.func $scale_code)
          (global.get $a)))
      (global $symbol$1 (export "symbol:Test:f") (mut (ref eq))
        (ref.i31 (i32.const 0)))
      (type $ocaml_large_int (struct (field i64)))
      (func
        $scale_code
        (param $a (ref eq))
        (param $b (ref eq))
        (param $c (ref eq))
        (param $d (ref eq))
        (result (ref eq))
        (return
          (struct.new $float
            (call $scale_code$1
              (struct.get $float 0 (ref.cast (ref $float) (local.get $a)))
              (local.get $b)
              (struct.get $int64 1 (ref.cast (ref $int64) (local.get $c)))
              (local.get $d)))))
      (func
        $scale_code$1
        (param $x f64)
        (param $n (ref eq))
        (param $y i64)
        (param $scale_closure (ref eq))
        (result f64)
        (local $a (ref eq))
        (local $n$1 f64)
        (local $y$1 f64)
        (local $p f64)
        (local $r f64)
        (local.set $n$1
          (f64.convert_i64_s (local.set $a (local.get $n))
            (if (result i64) (ref.test (ref i31) (local.get $a))
              (then
                (i64.extend_i32_s
                  (i31.get_s (ref.cast (ref i31) (local.get $a)))))
              (else
                (struct.get $ocaml_large_int 0
                  (ref.cast (ref $ocaml_large_int) (local.get $a)))))))
        (local.set $y$1 (f64.convert_i64_s (local.get $y)))
        (local.set $p (f64.mul (local.get $x) (local.get $n$1)))
        (local.set $r (f64.add (local.get $p) (local.get $y$1)))
        (local.get $r))
      (func
        $toplevel
        (export "Test.init")
        (result (ref eq))
        (local $r f64)
        (local $b (ref $float))
        (local.set $r
          (call $scale_code$1 (f64.const 0x1.8p+0) (ref.i31 (i32.const 2))
            (i64.const 4) (ref.i31 (i32.const 0))))
        (local.set $b (struct.new $float (local.get $r)))
        (global.set $symbol (local.get $b))
        (global.set $symbol$1 (global.get $closure))
        (ref.i31 (i32.const 0)))
      (type $closure_last_arg (sub $closure (struct (field (ref $function_1)))))
      (type $curry_3_3
        (sub final $closure
          (struct (field (ref $function_1)) (field (ref $closure_3))
            (field (ref eq)))))
      (type $curry_3_2
        (sub final $closure_last_arg
          (struct (field (ref $function_1)) (field (ref $curry_3_3))
            (field (ref eq)))))
      (func
        $curry_3
        (param $x (ref eq))
        (param $f (ref eq))
        (result (ref eq))
        (struct.new $curry_3_3 (ref.func $curry_3_2)
          (ref.cast (ref $closure_3) (local.get $f)) (local.get $x)))
      (func
        $curry_3_2
        (param $x (ref eq))
        (param $f (ref eq))
        (result (ref eq))
        (struct.new $curry_3_2 (ref.func $curry_app_3_1)
          (ref.cast (ref $curry_3_3) (local.get $f)) (local.get $x)))
      (func
        $curry_app_3_1
        (param $x_0 (ref eq))
        (param $f (ref eq))
        (result (ref eq))
        (local $f$1 (ref $curry_3_3))
        (local $f$2 (ref $closure_3))
        (local $a (ref $closure_3))
        (local.set $f$1
          (struct.get $curry_3_2 1 (ref.cast (ref $curry_3_2) (local.get $f))))
        (local.set $f$2 (struct.get $curry_3_3 1 (local.get $f$1)))
        (return_call_ref $function_3 (struct.get $curry_3_3 2 (local.get $f$1))
          (struct.get $curry_3_2 2 (ref.cast (ref $curry_3_2) (local.get $f)))
          (local.get $x_0) (local.tee $a (local.get $f$2))
          (struct.get $closure_3 1 (local.get $a)))))
    |}]

let%expect_test "Flambda kinds: calls" =
  let scale_code = var "scale_code" in
  let scale_code_binding, scale_code_body = scale_code_definition scale_code 1 in
  let x = kinded Naked_float "x" in
  let y = kinded Naked_int64 "y" in
  let r = kinded Naked_float "r" in
  let s = kinded Naked_float "s" in
  let u = kinded Naked_float "u" in
  let f, g, t = var "f", var "g", var "t" in
  (* [trunc_code a] is the integer part of [a], a tagged immediate. *)
  let trunc_code = var "trunc_code" in
  let a = kinded Naked_float "a" in
  let i = kinded Naked_immediate "i" in
  let h, v, w = var "h", var "v", var "w" in
  compile_and_run
    [ block
        0
        (constants
        @ [ scale_code_binding
          ; Let
              ( trunc_code
              , code ~kinds:([ Naked_float ], Tagged_immediate) [ a; var "c" ] 2 )
          ; Let (x, float_constant 1.5)
          ; Let (y, Constant (Int64 4L))
          ; Let (r, apply_code scale_code [ x; n2; y ])
          ]
        @ print_float r
        @ [ Let (f, set_of_closures [ slot 0 3, scale_code ] [])
          ; (* The result of a closure is unboxed when the variable has a naked
               kind. *)
            Let (s, apply ~exact:true f [ x; n2; y ])
          ]
        @ print_float s
        @ [ (* A variable without a kind is a value. *) Let (t, apply f [ x; n100; y ]) ]
        @ print_float t
        @ [ (* Partial application. *)
            Let (g, apply f [ x ])
          ; Let (u, apply g [ n100; y ])
          ]
        @ print_float u
        @ [ Let (v, apply_code trunc_code [ x ])
          ; print v
          ; Let (h, set_of_closures [ slot 0 1, trunc_code ] [])
          ; Let (w, apply h [ r ])
          ; print w
          ])
        Stop
    ; scale_code_body
    ; block 2 [ Let (i, extern "caml_int_of_float" [ Pv a ]) ] (Return i)
    ];
  [%expect {|
    7
    7
    154
    154
    1
    7
    |}]

let%expect_test "Flambda kinds: boxing, tagging and block parameters" =
  let x = kinded Naked_float "x" in
  let boxed = kinded Value "boxed" in
  let unboxed = kinded Naked_float "unboxed" in
  let sum = kinded Naked_float "sum" in
  let i = kinded Naked_immediate "i" in
  let tagged = kinded Value "tagged" in
  let untagged = kinded Naked_immediate "untagged" in
  let j = var "j" in
  let block' = var "block" in
  let field = kinded Naked_float "field" in
  let naked_param = kinded Naked_float "naked_param" in
  let tagged_param = kinded Tagged_immediate "tagged_param" in
  let k = var "k" in
  (* The result of the primitive is unknown to wasm_of_ocaml. *)
  let unknown = var "unknown" in
  compile_and_run
    [ block
        0
        (constants
        @ [ Let (x, float_constant 1.5)
          ; Let (boxed, convert (Box Float) x)
          ; Let (unboxed, convert (Unbox Float) boxed)
          ; Let (sum, extern "caml_add_float" [ Pv unboxed; Pv x ])
          ]
        @ print_float sum
        @ [ Let (i, add n2 n100)
          ; Let (tagged, convert Tag_immediate i)
          ; Let (untagged, convert Untag_immediate tagged)
          ; Let (j, add untagged tagged)
          ; print j
          ; (* A naked number is boxed in a block, and unboxed when the field
               is read. *)
            Let (block', Block (0, [| n1; sum |], Plain_block, Immutable))
          ; Let (field, Field (block', 1, Non_float))
          ; Let (unknown, extern "jsir_test_print" [ Pv n1 ])
          ])
        (Cond (unknown, (1, []), (2, [])))
    ; block 1 [] (Branch (3, [ x; n1 ]))
    ; block 2 [] (Branch (3, [ field; tagged ]))
    ; ( 3
      , { params = [ naked_param; tagged_param ]
        ; body = print_float naked_param @ [ Let (k, add tagged_param n1); print k ]
        ; branch = Stop
        } )
    ];
  [%expect {|
    3
    204
    1
    3
    103
    |}]

(* A [Tagged_immediate] can carry a non-integer, such as the unit result of
   a JavaScript function, as long as it is not untagged. *)
let%expect_test "Flambda kinds: tagged immediates are values" =
  let untagged name = kinded Naked_immediate name in
  let succ x ~result =
    let naked, naked_succ = untagged "naked", untagged "naked_succ" in
    [ Let (naked, convert Untag_immediate x)
    ; Let (naked_succ, add naked n1)
    ; Let (result, convert Tag_immediate naked_succ)
    ]
  in
  (* [succ_code ignored n = n + 1] *)
  let succ_code = var "succ_code" in
  let ignored = kinded Tagged_immediate "ignored" in
  let n = kinded Tagged_immediate "n" in
  let s = kinded Tagged_immediate "s" in
  (* [id_code u = u] *)
  let id_code = var "id_code" in
  let u = kinded Tagged_immediate "u" in
  let not_an_integer = var "not_an_integer" in
  let f, g = var "f", var "g" in
  let v, w, y, z = var "v", var "w", var "y", var "z" in
  let y', z' = var "y'", var "z'" in
  let unit_param = kinded Tagged_immediate "unit_param" in
  let tagged_param = kinded Tagged_immediate "tagged_param" in
  let k = kinded Tagged_immediate "k" in
  let unit_param' = var "unit_param'" in
  (* An integer primitive bound to a variable which is a value. *)
  let sum = kinded Value "sum" in
  compile_and_run
    [ block
        0
        (constants
        @ [ Let
              ( succ_code
              , code
                  ~kinds:([ Tagged_immediate; Tagged_immediate ], Tagged_immediate)
                  [ ignored; n; var "c" ]
                  1 )
          ; Let
              ( id_code
              , code ~kinds:([ Tagged_immediate ], Tagged_immediate) [ u; var "c" ] 2 )
          ; Let (not_an_integer, Block (0, [| n100 |], Plain_block, Immutable))
          ; Let (v, apply_code succ_code [ not_an_integer; n100 ])
          ; print v
          ; Let (f, set_of_closures [ slot 0 2, succ_code ] [])
          ; Let (w, apply f [ not_an_integer; n2 ])
          ; print w
          ; Let (y, apply_code id_code [ not_an_integer ])
          ; Let (y', Field (y, 0, Non_float))
          ; print y'
          ; Let (g, set_of_closures [ slot 0 1, id_code ] [])
          ; Let (z, apply g [ not_an_integer ])
          ; Let (z', Field (z, 0, Non_float))
          ; print z'
          ; Let (sum, add n1 n2)
          ; print sum
          ])
        (Branch (3, [ not_an_integer; v ]))
    ; block 1 (succ n ~result:s) (Return s)
    ; block 2 [] (Return u)
    ; ( 3
      , { params = [ unit_param; tagged_param ]
        ; body =
            succ tagged_param ~result:k
            @ [ print k
              ; Let (unit_param', Field (unit_param, 0, Non_float))
              ; print unit_param'
              ]
        ; branch = Stop
        } )
    ];
  [%expect {|
    101
    3
    100
    100
    3
    102
    100
    |}]

(* The signature of code only depends on its kinds, and a tagged immediate is
   tagged where the integer is produced. *)
let%expect_test "Flambda kinds: tagged immediates in WebAssembly" =
  let n = kinded Tagged_immediate "n" in
  let naked = kinded Naked_immediate "naked" in
  let naked_double = kinded Naked_immediate "naked_double" in
  let double = kinded Tagged_immediate "double" in
  let double_code = var "double_code" in
  let sum = kinded Value "sum" in
  print_wat
    [ block
        0
        (constants
        @ [ Let
              ( double_code
              , code
                  ~export:"double"
                  ~kinds:([ Tagged_immediate ], Tagged_immediate)
                  [ n; var "c" ]
                  1 )
          ; Let (sum, add n1 n2)
          ; register_symbol "sum" sum
          ])
        Stop
    ; block
        1
        [ Let (naked, convert Untag_immediate n)
        ; Let (naked_double, add naked naked)
        ; Let (double, convert Tag_immediate naked_double)
        ]
        (Return double)
    ];
  [%expect {|
           (module
             (global $symbol (export "symbol:Test:sum") (mut (ref eq))
               (ref.i31 (i32.const 0)))
             (type $ocaml_large_int (struct (field i64)))
             (func
               $double_code
               (export "code:double")
               (param $n (ref eq))
               (param $c (ref eq))
               (result (ref eq))
               (local $a (ref eq))
               (local $naked i64)
               (local $naked_double i64)
               (local $b i64)
               (local $double (ref eq))
               (local.set $a (local.get $n))
               (local.set $naked
                 (if (result i64) (ref.test (ref i31) (local.get $a))
                   (then
                     (i64.extend_i32_s (i31.get_s (ref.cast (ref i31) (local.get $a)))))
                   (else
                     (struct.get $ocaml_large_int 0
                       (ref.cast (ref $ocaml_large_int) (local.get $a))))))
               (local.set $naked_double (i64.add (local.get $naked) (local.get $naked)))
               (local.set $b
                 (i64.shr_s (i64.shl (local.get $naked_double) (i64.const 1))
                   (i64.const 1)))
               (local.set $double
                 (if (result (ref eq))
                   (i64.lt_u (i64.add (local.get $b) (i64.const 1073741824))
                     (i64.const 2147483648))
                   (then (ref.i31 (i32.wrap_i64 (local.get $b))))
                   (else (struct.new $ocaml_large_int (local.get $b)))))
               (local.get $double))
             (func
               $toplevel
               (export "Test.init")
               (result (ref eq))
               (global.set $symbol (ref.i31 (i32.const 3)))
               (ref.i31 (i32.const 0))))
           |}]

(* Mixed blocks. A mixed block is a struct whose flat fields are unboxed. The
   shape that the instructions carry gives the type of each field, whatever
   the kinds of the variables. *)

let mixed_shape : mixed_block_shape = [| Value; Naked_float; Naked_int64 |]

let%expect_test "mixed blocks" =
  let shape : mixed_block_shape = [| Value; Naked_float |] in
  let x = kinded Naked_float "x" in
  let m, p = var "m", var "p" in
  let field = kinded Naked_float "field" in
  let double = kinded Naked_float "double" in
  let double_code = var "double_code" in
  print_wat
    [ block
        0
        (constants
        @ [ Let (double_code, code ~export:"double" [ p; var "c" ] 1)
          ; Let (x, float_constant 1.5)
          ; Let (m, Block (0, [| n1; x |], Mixed_block shape, Maybe_mutable))
          ; register_symbol "m" m
          ])
        Stop
    ; block
        1
        [ Let (field, Field (p, 1, Mixed shape))
        ; Let (double, extern "caml_add_float" [ Pv field; Pv field ])
        ; Set_field (p, 1, Mixed shape, double)
        ]
        (Return p)
    ];
  [%expect {|
           (module
             (import "env" "caml_mixed_forward"
               (func $caml_mixed_forward (param (ref eq)) (result (ref eq))))
             (type $mixed_get (func (param (ref eq) i32) (result (ref eq))))
             (type $mixed_set (func (param (ref eq) i32 (ref eq))))
             (type $mixed_dup (func (param (ref eq)) (result (ref eq))))
             (type $mixed_ops
               (struct (field i32) (field i32) (field (ref $mixed_get))
                 (field (ref $mixed_set)) (field (ref $mixed_dup))))
             (type $mixed (sub (struct (field (ref $mixed_ops)) (field i32))))
             (type $mixed_vf
               (sub final $mixed
                 (struct (field (ref $mixed_ops)) (field i32) (field (mut (ref eq)))
                   (field (mut f64)))))
             (type $float (struct (field f64)))
             (global $mixed_ops_vf (ref $mixed_ops)
               (struct.new $mixed_ops (i32.const 2) (i32.const 1)
                 (ref.func $mixed_get_vf) (ref.func $mixed_set_vf)
                 (ref.func $mixed_dup_vf)))
             (global $m (ref $mixed_vf)
               (struct.new $mixed_vf (global.get $mixed_ops_vf) (i32.const 0)
                 (ref.i31 (i32.const 1)) (f64.const 0x1.8p+0)))
             (global $symbol (export "symbol:Test:m") (mut (ref eq))
               (ref.i31 (i32.const 0)))
             (func
               $mixed_dup_vf
               (param $a (ref eq))
               (result (ref eq))
               (local $b (ref $mixed_vf))
               (return (local.set $b (ref.cast (ref $mixed_vf) (local.get $a)))
                 (struct.new $mixed_vf (struct.get $mixed_vf 0 (local.get $b))
                   (struct.get $mixed_vf 1 (local.get $b))
                   (struct.get $mixed_vf 2 (local.get $b))
                   (struct.get $mixed_vf 3 (local.get $b)))))
             (func
               $mixed_set_vf
               (param $a (ref eq))
               (param $b i32)
               (param $c (ref eq))
               (if (i32.eq (local.get $b) (i32.const 0))
                 (then
                   (struct.set $mixed_vf 2 (ref.cast (ref $mixed_vf) (local.get $a))
                     (local.get $c))
                   (return)))
               (if (i32.eq (local.get $b) (i32.const 1))
                 (then
                   (struct.set $mixed_vf 3 (ref.cast (ref $mixed_vf) (local.get $a))
                     (struct.get $float 0 (ref.cast (ref $float) (local.get $c))))
                   (return)))
               (unreachable))
             (func
               $mixed_get_vf
               (param $a (ref eq))
               (param $b i32)
               (result (ref eq))
               (if (i32.eq (local.get $b) (i32.const 0))
                 (then
                   (return
                     (struct.get $mixed_vf 2 (ref.cast (ref $mixed_vf) (local.get $a))))))
               (if (i32.eq (local.get $b) (i32.const 1))
                 (then
                   (return
                     (struct.new $float
                       (struct.get $mixed_vf 3
                         (ref.cast (ref $mixed_vf) (local.get $a)))))))
               (unreachable))
             (func
               $double_code
               (export "code:double")
               (param $p (ref eq))
               (param $c (ref eq))
               (result (ref eq))
               (local $mixed (ref $mixed_vf))
               (local $field f64)
               (local $double f64)
               (local.set $field
                 (struct.get $mixed_vf 3
                   (local.tee $mixed
                     (block (result (ref $mixed_vf))
                       (ref.cast (ref $mixed_vf)
                         (call $caml_mixed_forward
                           (br_on_cast 0 (ref eq) (ref $mixed_vf) (local.get $p))))))))
               (local.set $double (f64.add (local.get $field) (local.get $field)))
               (struct.set $mixed_vf 3 (local.get $mixed) (local.get $double))
               (local.get $p))
             (func
               $toplevel
               (export "Test.init")
               (result (ref eq))
               (global.set $symbol (global.get $m))
               (ref.i31 (i32.const 0))))
           |}]

let%expect_test "mixed blocks, at run time" =
  let x = kinded Naked_float "x" in
  let y = kinded Naked_int64 "y" in
  let m, copy, dummy = var "m", var "copy", var "dummy" in
  let naked name = kinded Naked_float name in
  let print_field ?(mixed = m) n =
    let field = naked "field" in
    Let (field, Field (mixed, n, Mixed mixed_shape)) :: print_float field
  in
  (* A variable without a kind is a value. *)
  let boxed, value, tag, size, index_field =
    var "boxed", var "value", var "tag", var "size", var "index_field"
  in
  let unboxed, unboxed', sum, converted =
    naked "unboxed", naked "unboxed'", naked "sum", naked "converted"
  in
  let before, after = naked "before", naked "after" in
  let int64 = kinded Naked_int64 "int64" in
  compile_and_run
    [ block
        0
        (constants
        @ [ Let (x, float_constant 7.5)
          ; Let (y, Constant (Int64 4L))
          ; Let (m, Block (3, [| n100; x; y |], Mixed_block mixed_shape, Maybe_mutable))
          ]
        @ print_field 1
        @ [ (* The field is boxed when it is read as a value, and a value is
               unboxed when it is written to the field. *)
            Let (boxed, Field (m, 1, Mixed mixed_shape))
          ; Let (unboxed, convert (Unbox Float) boxed)
          ; Let (sum, extern "caml_add_float" [ Pv unboxed; Pv x ])
          ; Set_field (m, 1, Mixed mixed_shape, sum)
          ]
        @ print_field 1
        @ [ Set_field (m, 1, Mixed mixed_shape, boxed) ]
        @ print_field 1
        @ [ Let (value, Field (m, 0, Mixed mixed_shape))
          ; print value
          ; Let (int64, Field (m, 2, Mixed mixed_shape))
          ; Let (converted, extern "caml_int64_to_float" [ Pv int64 ])
          ]
        @ print_float converted
        @ [ (* The runtime knows the tag, the size and the fields of the
               block, and copies it. *)
            Let (tag, extern "%direct_obj_tag" [ Pv m ])
          ; print tag
          ; Let
              ( size
              , Prim (Vectlength (Generic : Optimization_hint.array_kind), [ Pv m ]) )
          ; print size
          ; Let (copy, extern "caml_obj_dup" [ Pv m ])
          ; Set_field (copy, 1, Mixed mixed_shape, sum)
          ]
        @ print_field 1
        @ print_field ~mixed:copy 1
        @ [ (* The last argument is the field kind (8 for float#). *)
            Let
              ( var "_"
              , extern "caml_block_index_set" [ Pv copy; Pv n1; Pv boxed; Pc (int 8) ] )
          ; Let (index_field, extern "caml_block_index_get" [ Pv copy; Pv n1; Pc (int 8) ])
          ; Let (unboxed', convert (Unbox Float) index_field)
          ]
        @ print_float unboxed'
        @ [ (* A recursive definition: the dummy block stands for the block
               that it is updated with. *)
            Let (dummy, extern "caml_alloc_dummy_mixed_struct" [ Pv n2; Pv n1 ])
          ; Let (var "_", extern "caml_update_dummy" [ Pv dummy; Pv copy ])
          ; Set_field (dummy, 1, Mixed mixed_shape, sum)
          ; Let (before, Field (dummy, 1, Mixed mixed_shape))
          ; (* A call can change which record [dummy] forwards to. *)
            Let (var "_", extern "caml_update_dummy" [ Pv dummy; Pv m ])
          ; Let (after, Field (dummy, 1, Mixed mixed_shape))
          ]
        @ print_float before
        @ print_float after
        @ print_field ~mixed:copy 1)
        Stop
    ];
  [%expect {|
           7
           15
           7
           100
           4
           3
           3
           7
           15
           7
           15
           7
           15
           |}]

(* Arrays of unboxed numbers. The elements are stored unboxed, in a Wasm
   array whose type is given by the kind of the elements. *)

let%expect_test "arrays of unboxed numbers" =
  let x = kinded Naked_int64 "x" in
  let y = kinded Naked_int64 "y" in
  let a, p = var "a", var "p" in
  let i = kinded Naked_immediate "i" in
  let element = kinded Naked_int64 "element" in
  let length = kinded Naked_immediate "length" in
  let last = kinded Naked_immediate "last" in
  let last_code = var "last_code" in
  print_wat
    [ block
        0
        (constants
        @ [ Let
              ( last_code
              , code ~export:"last" ~kinds:([ Value ], Naked_int64) [ p; var "c" ] 1 )
          ; Let (x, Constant (Int64 4L))
          ; Let (y, Constant (Int64 5L))
          ; Let (a, Block (0, [| x; y |], Unboxed_array Naked_int64, Maybe_mutable))
          ; register_symbol "a" a
          ])
        Stop
    ; block
        1
        [ Let (length, Prim (Unboxed_array.prim Naked_int64 Length, [ Pv p ]))
        ; Let (i, Constant (int 1))
        ; Let (last, extern "%int_sub" [ Pv length; Pv i ])
        ; Let (element, Prim (Unboxed_array.prim Naked_int64 Get, [ Pv p; Pv last ]))
        ; Let
            ( var "_"
            , Prim (Unboxed_array.prim Naked_int64 Set, [ Pv p; Pc (int 0); Pv element ])
            )
        ]
        (Return element)
    ];
  [%expect {|
           (module
             (import "env" "int64_ops" (global $int64_ops (ref $custom_operations)))
             (type $unboxed_int64_array (sub (array (mut i64))))
             (global $a (ref $unboxed_int64_array)
               (array.new_fixed $unboxed_int64_array 2 (i64.const 4) (i64.const 5)))
             (global $symbol (export "symbol:Test:a") (mut (ref eq))
               (ref.i31 (i32.const 0)))
             (type $string (array (mut i8)))
             (type $compare (func (param (ref eq) (ref eq) i32) (result i32)))
             (type $hash (func (param (ref eq)) (result i32)))
             (type $fixed_length (struct (field i32) (field i32)))
             (type $serialize (func (param (ref eq) (ref eq)) (result i32 i32)))
             (type $deserialize (func (param (ref eq)) (result (ref eq) i32)))
             (type $dup (func (param (ref eq)) (result (ref eq))))
             (type $custom_operations
               (struct (field (ref $string)) (field (ref null $compare))
                 (field (ref null $compare)) (field (ref null $hash))
                 (field (ref null $fixed_length)) (field (ref null $serialize))
                 (field (ref null $deserialize)) (field (ref null $dup))))
             (type $custom (sub (struct (field (ref $custom_operations)))))
             (type $int64
               (sub final $custom (struct (field (ref $custom_operations)) (field i64))))
             (func
               $last_code
               (export "code-boxed:last")
               (param $a (ref eq))
               (param $b (ref eq))
               (result (ref eq))
               (return
                 (struct.new $int64 (global.get $int64_ops)
                   (call $last_code$1 (local.get $a) (local.get $b)))))
             (func
               $last_code$1
               (export "code:last")
               (param $p (ref eq))
               (param $c (ref eq))
               (result i64)
               (local $length i32)
               (local $last i64)
               (local $element i64)
               (local.set $length
                 (array.len (ref.cast (ref $unboxed_int64_array) (local.get $p))))
               (local.set $last
                 (i64.sub (i64.extend_i32_s (local.get $length))
                   (i64.extend_i32_s (i32.const 1))))
               (local.set $element
                 (array.get $unboxed_int64_array
                   (ref.cast (ref $unboxed_int64_array) (local.get $p))
                   (i32.wrap_i64
                     (i64.shr_s (i64.shl (local.get $last) (i64.const 1)) (i64.const 1)))))
               (array.set $unboxed_int64_array
                 (ref.cast (ref $unboxed_int64_array) (local.get $p))
                 (i32.wrap_i64 (i64.extend_i32_s (i32.const 0))) (local.get $element))
               (local.get $element))
             (func
               $toplevel
               (export "Test.init")
               (result (ref eq))
               (global.set $symbol (global.get $a))
               (ref.i31 (i32.const 0))))
           |}]

let%expect_test "arrays of unboxed numbers, at run time" =
  let print_element kind a n =
    let element = kinded kind "element" in
    let converted = kinded Naked_float "converted" in
    let conversion =
      match kind with
      | Naked_int64 -> "caml_int64_to_float"
      | Naked_int32 -> "caml_int32_to_float"
      | _ -> "caml_float_of_int"
    in
    [ Let (element, Prim (Unboxed_array.prim kind Get, [ Pv a; Pc (int n) ]))
    ; Let (converted, extern conversion [ Pv element ])
    ]
    @ print_float converted
  in
  let unboxed = kinded Naked_int64 "unboxed" in
  let unboxed_float = kinded Naked_float "unboxed_float" in
  let x = kinded Naked_int64 "x" in
  let y = kinded Naked_int64 "y" in
  let small = kinded Naked_int8 "small" in
  let a, b, bytes, copy = var "a", var "b", var "bytes", var "copy" in
  let length, length', tag, tag', size, boxed, index_element =
    ( var "length"
    , var "length'"
    , var "tag"
    , var "tag'"
    , var "size"
    , var "boxed"
    , var "index_element" )
  in
  compile_and_run
    [ block
        0
        (constants
        @ [ Let (x, Constant (Int64 4L))
          ; Let (y, Constant (Int64 5L))
          ; Let (a, Block (0, [| x; y |], Unboxed_array Naked_int64, Maybe_mutable))
          ]
        @ print_element Naked_int64 a 1
        @ [ (* A variable without a kind is a value: an element is boxed when
               it is read as a value, and a value is unboxed when it is
               written to the array. *)
            Let (boxed, Prim (Unboxed_array.prim Naked_int64 Get, [ Pv a; Pc (int 0) ]))
          ; Let
              ( var "_"
              , Prim (Unboxed_array.prim Naked_int64 Set, [ Pv a; Pc (int 1); Pv boxed ])
              )
          ]
        @ print_element Naked_int64 a 1
        @ [ Let (length, Prim (Unboxed_array.prim Naked_int64 Length, [ Pv a ]))
          ; print length
          ; (* The runtime allocates and copies arrays, and knows their tags
               and their sizes. *)
            Let (b, extern "caml_make_unboxed_int32_array" [ Pv n100 ])
          ; Let (length', Prim (Unboxed_array.prim Naked_int32 Length, [ Pv b ]))
          ; print length'
          ]
        @ print_element Naked_int32 b 99
        @ [ Let (copy, extern "caml_obj_dup" [ Pv a ])
          ; Let
              ( var "_"
              , Prim (Unboxed_array.prim Naked_int64 Set, [ Pv copy; Pc (int 0); Pv y ])
              )
          ]
        @ print_element Naked_int64 copy 0
        @ print_element Naked_int64 a 0
        @ [ Let (tag, extern "caml_obj_tag" [ Pv a ])
          ; print tag
          ; Let (size, Prim (Vectlength Generic, [ Pv b ]))
          ; print size
          ; (* The last argument is the element kind (5 for int64#). *)
            Let
              ( var "_"
              , extern "caml_block_index_set" [ Pv a; Pv n1; Pv boxed; Pc (int 5) ] )
          ; Let (index_element, extern "caml_block_index_get" [ Pv a; Pv n1; Pc (int 5) ])
          ; Let (unboxed, convert (Unbox Int64) index_element)
          ; Let (unboxed_float, extern "caml_int64_to_float" [ Pv unboxed ])
          ]
        @ print_float unboxed_float
        @ [ Let
              ( var "_"
              , extern "caml_array_blit" [ Pv a; Pv n1; Pv copy; Pc (int 0); Pv n1 ] )
          ]
        @ print_element Naked_int64 copy 0
        @ [ (* 8-bit integers are packed, and sign-extended when they are
               read. An array of them is not a string. *)
            Let (small, Constant (int 200))
          ; Let (bytes, Block (0, [| small |], Unboxed_array Naked_int8, Maybe_mutable))
          ]
        @ print_element Naked_int8 bytes 0
        @ [ Let (tag', extern "caml_obj_tag" [ Pv bytes ]); print tag' ])
        Stop
    ];
  [%expect {|
           5
           4
           2
           100
           0
           5
           4
           1
           100
           4
           4
           -56
           23
           |}]

let%expect_test "Flambda kinds: code and closures of another compilation unit" =
  let scale_code = var "scale_code" in
  let scale_code_binding, scale_code_body =
    scale_code_definition ~export:"scale_code" scale_code 1
  in
  let f = var "f" in
  let unit_a =
    jsir_file
      ~name:"A"
      ~whole_program:false
      [ block
          0
          [ scale_code_binding
          ; Let (f, set_of_closures [ slot 0 3, scale_code ] [])
          ; register_symbol ~unit:"A" "f" f
          ]
          Stop
      ; scale_code_body
      ]
  in
  let scale_code = var "scale_code" in
  let x = kinded Naked_float "x" in
  let y = kinded Naked_int64 "y" in
  let r = kinded Naked_float "r" in
  let s = kinded Naked_float "s" in
  let f, g, t = var "f", var "g", var "t" in
  let unit_b =
    jsir_file
      ~name:"B"
      ~imports:[ "A" ]
      ~whole_program:false
      [ block
          0
          (constants
          @ [ (* The signature of the code is given by its kinds. *)
              Let (scale_code, external_code "scale_code" ~kinds:scale_kinds ~arity:3)
            ; Let (x, float_constant 1.5)
            ; Let (y, Constant (Int64 4L))
            ; Let (r, apply_code scale_code [ x; n2; y ])
            ]
          @ print_float r
          @ [ Let (f, get_symbol ~unit:"A" "f"); Let (s, apply f [ x; n100; y ]) ]
          @ print_float s
          @ [ Let (g, set_of_closures [ slot 0 3, scale_code ] [])
            ; Let (t, apply g [ x; n1; y ])
            ]
          @ print_float t)
          Stop
      ]
  in
  compile_link_and_run unit_a unit_b;
  [%expect {|
    7
    154
    5
    |}]

let%expect_test "js_of_ocaml and the CPS transformation reject the closure constructs" =
  let blocks =
    [ block 0 [ Let (f_code, code [ x; f_closure ] 1) ] Stop; block 1 [] (Return x) ]
  in
  with_temp_dir ~f:(fun () ->
      Jsir.write_jsir_file
        "test.cm-jsir-js"
        (jsir_file ~target:Js ~whole_program:true blocks);
      Jsir.write_jsir_file "test.cm-jsir-wasm" (jsir_file ~whole_program:true blocks);
      Jsir.print_errors (js_of_ocaml ~fail:false [ "test.cm-jsir-js"; "-o"; "test.js" ]);
      Jsir.print_errors
        (wasm_of_ocaml
           ~fail:false
           [ "compile"
           ; "--enable=portable-int"
           ; "--effects=cps"
           ; "test.cm-jsir-wasm"
           ; "-o"
           ; "test.js"
           ]));
  [%expect
    {|
    Error: The explicit closure representation of the OxCaml JSIR backend (Code, Set_of_closures, ...) is not supported by js_of_ocaml.
    Error: The explicit closure representation of the OxCaml JSIR backend (Code, Set_of_closures, ...) is not supported by wasm_of_ocaml with CPS effects (--effects=cps).
    |}]
