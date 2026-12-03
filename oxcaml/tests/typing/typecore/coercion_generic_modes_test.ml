(* With mode polymorphism, a coercion without a source type is first tried
   as a single coercion only if the type of the coerced expression is
   generalizable, which requires the generic mode variables in it to be
   constants. Here, the coerced value has a non-generic function type with
   generic, non-constant, mode variables. Its level is set to each of the
   first levels, to include the level at which the coerced expression is
   typed: there, unifying the type with the expected one leaves the generic
   mode variables in place, so that they reach the check. *)

open Types

let () = Clflags.color := Some Misc.Color.Never

let parse_str src = Parse.implementation (Lexing.from_string src)
let parse_exp src = Parse.expression (Lexing.from_string src)

let generic_mode () =
  let m = Mode.With_locality.newvar 1 in
  Mode.With_locality.generalize ~current_level:0 m;
  m

let check level =
  Printf.printf "== level %d\n%!" level;
  let _, _, _, _, _, env =
    Typemod.type_structure (Lazy.force Env.initial)
      (parse_str "let x : int -> int = fun y -> y")
  in
  let _, vd = Env.find_value_by_name (Longident.Lident "x") env in
  (match get_desc vd.val_type with
   | Tarrow ((l, _, _), ty_arg, ty_ret, c) ->
     set_type_desc vd.val_type
       (Tarrow ((l, generic_mode (), generic_mode ()), ty_arg, ty_ret, c));
     set_level vd.val_type level
   | _ -> assert false);
  match Typecore.type_expression env (parse_exp "(x :> int -> int)") with
  | e ->
    Format.printf "%a@." Printtyp.type_expr e.exp_type
  | exception exn -> Location.report_exception Format.std_formatter exn

let () =
  Language_extension.enable Mode_polymorphism Language_extension.Alpha;
  List.iter check [1; 2; 3; 4]
