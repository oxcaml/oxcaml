open Flambda2_parser

(* What the fexpr reader does with a name that is not that of a class of values,
   and with a parameter of a primitive that is not the integer or the boolean
   that is expected there. *)

let unit ~kind_of_a ~defining_expr =
  Printf.sprintf
    "let code size(1)\n\
    \      f_0 (a : %s, i : imm tagged)\n\
    \        my_closure &my_alloc_region my_depth\n\
    \        : val =\n\
    \  let x = %s in\n\
    \  goto ret (a)\n\
     in\n\
     let $f = closure f_0 @f &toplevel in\n\
     let $. = Block 0 ($f) in\n\
     goto ret ($.)\n"
    kind_of_a defining_expr

let test name ?(kind_of_a = "val array") defining_expr =
  let file = Filename.temp_file "fexpr_errors" ".fl" in
  Out_channel.with_open_text file (fun out ->
      Out_channel.output_string out (unit ~kind_of_a ~defining_expr));
  Format.eprintf "%s@.  a : %s@.  let x = %s@." name kind_of_a defining_expr;
  (match Parse_flambda.parse file with
  | Ok _ -> Format.eprintf "accepted@."
  | Error (Parsing_error (msg, loc)) ->
    let column (pos : Lexing.position) = pos.pos_cnum - pos.pos_bol in
    Format.eprintf "Parse error at line %d, characters %d-%d: %s@."
      loc.loc_start.pos_lnum (column loc.loc_start) (column loc.loc_end) msg
  | Error (Lexing_error (error, _)) ->
    Format.eprintf "Lexing error: %a@." Flambda_lex.pp_error error
  | exception Misc.Fatal_error ->
    (* [Misc.fatal_errorf] has printed the message. *)
    ());
  Format.eprintf "@.";
  Sys.remove file

let () =
  test "A name that is not that of a class, in the kind of a variable"
    ~kind_of_a:"not_a_class array" "%array_load.mut (a, i)";
  test "A name that is not that of a class, in a parameter of a primitive"
    "%read_offset.kind[value_array[not_a_class]] (a, i)";
  test "A number of fields that is not an integer"
    "%read_offset.kind[float_block[two]] (a, i)";
  test "A dimension that is not an integer" "%bigarray_length.[one] (a)";
  test "A parameter that is not a boolean"
    "%probe_is_enabled.name[p].enabled_at_init[maybe] ()"
