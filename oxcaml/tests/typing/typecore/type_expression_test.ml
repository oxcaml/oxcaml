(* [Typecore.type_expression] types an expression in an environment. *)

let () =
  let env = Lazy.force Env.initial in
  List.iter
    (fun src ->
      let exp =
        Typecore.type_expression env (Parse.expression (Lexing.from_string src))
      in
      Format.printf "%s : %a@." src
        Printtyp.type_expr exp.exp_type)
    [ "1"; "fun x -> x"; "(1, \"a\")" ]
