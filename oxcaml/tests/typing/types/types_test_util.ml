(* Helpers shared by the unit tests of [Types], [Subst], [Datarepr] and
   [Predef]. *)

(* Link the printers that the typing modules call through references. *)
let () = ignore Printtyp.type_expr

(* Type-check [src], returning its signature and the extended environment. *)
let typecheck src =
  let lexbuf = Lexing.from_string src in
  Location.init lexbuf "test.ml";
  let str = Parse.implementation lexbuf in
  let _, sg, _, _, _, env =
    Typemod.type_structure (Lazy.force Env.initial) str
  in
  sg, env

(* The declaration of the type [name] in [env]. *)
let find_type env name =
  Env.find_type_by_name (Longident.Lident name) env |> snd

let section name = Printf.printf "== %s\n" name

let sign n = compare n 0

(* Checks that [compare] is a total order on the labelled elements of [sample]:
   reflexive, antisymmetric and transitive. Prints [name: total order] if so,
   and the counter-examples otherwise. *)
let check_total_order name compare sample =
  let ok = ref true in
  let fail fmt =
    ok := false;
    Printf.printf fmt
  in
  List.iter
    (fun (la, a) ->
      if compare a a <> 0 then fail "%s: compare %s %s <> 0\n" name la la;
      List.iter
        (fun (lb, b) ->
          if sign (compare a b) <> -sign (compare b a)
          then fail "%s: not antisymmetric on %s, %s\n" name la lb;
          List.iter
            (fun (lc, c) ->
              if compare a b <= 0 && compare b c <= 0 && compare a c > 0
              then fail "%s: not transitive on %s, %s, %s\n" name la lb lc)
            sample)
        sample)
    sample;
  if !ok then Printf.printf "%s: total order\n" name

(* The result of [f ()], or the exception it raises. *)
let outcome f =
  (* Keep the order of the messages that [f] prints on stderr. *)
  flush stdout;
  match f () with
  | _ -> "returns"
  | exception Misc.Fatal_error -> "fatal error"
  | exception Assert_failure _ -> "assertion failure"
  | exception Invalid_argument s -> "invalid argument " ^ s
  | exception Failure s -> "failure " ^ s
