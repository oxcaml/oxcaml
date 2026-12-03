(* Tests of [Parmatch] and [Patterns] through their interfaces, for the
   functions and inputs that compiling source programs doesn't exercise. *)

let () = Language_extension.enable_of_string_exn "layouts_alpha"

let () = Language_extension.enable_of_string_exn "layout_poly_alpha"

let () = ignore Printtyp.type_expr

(* The test inputs are not exhaustive and have unused cases. *)
let () = ignore (Warnings.parse_options false "-a")

(* The patterns of the cases of the last [let _ = function ...] of [src], which
   are all of the same type. *)
let patterns src =
  let lexbuf = Lexing.from_string src in
  Location.init lexbuf "test.ml";
  let str = Parse.implementation lexbuf in
  let tstr, _, _, _, _, _ =
    Typemod.type_structure (Lazy.force Env.initial) str
  in
  (* In [fun () -> let poly_ f ... in ...], returns the layout-polymorphic
     binder [f] instead. *)
  let rec cases_of_exp (e : Typedtree.expression) =
    match e.exp_desc with
    | Texp_function { body = Tfunction_cases { fc_cases; _ }; _ } ->
      Some (List.map (fun (c : _ Typedtree.case) -> c.c_lhs) fc_cases)
    | Texp_function { body = Tfunction_body body; _ } -> cases_of_exp body
    | Texp_let
        (_, [({ vb_pat = { pat_desc = Tpat_fun_layout _; _ }; _ } as vb)], _) ->
      Some [vb.vb_pat]
    | _ -> None
  in
  let cases_of_item (item : Typedtree.structure_item) =
    match item.str_desc with
    | Tstr_value (_, [vb]) -> cases_of_exp vb.vb_expr
    | _ -> None
  in
  match List.rev (List.filter_map cases_of_item tstr.str_items) with
  | cases :: _ -> cases
  | [] -> failwith ("no function in: " ^ src)

let to_string p =
  let b = Buffer.create 80 in
  let ppf = Format.formatter_of_buffer b in
  Format.pp_set_margin ppf 1000;
  Format.fprintf ppf "%a@?" (Format_doc.compat Printpat.top_pretty) p;
  Buffer.contents b

let section name = Printf.printf "== %s\n" name

let raises f =
  (* Fatal errors are also reported on stderr. *)
  flush stdout;
  match f () with
  | _ -> "no exception"
  | exception Misc.Fatal_error -> "Fatal_error"
  | exception Assert_failure _ -> "Assert_failure"
  | exception Invalid_argument _ -> "Invalid_argument"

(* [lub p q] matches the values matched by both [p] and [q], or raises [Empty]
   if there are none. *)
let lub ?(decls = "") p q =
  match
    patterns
      (Printf.sprintf "%s let _ = function %s -> () | %s -> ()" decls p q)
  with
  | [tp; tq] ->
    let r =
      match Parmatch.lub tp tq with
      | r -> to_string r
      | exception Parmatch.Empty -> "Empty"
    in
    Printf.printf "lub %s %s = %s\n" p q r
  | _ -> assert false

let () =
  section "lub";
  lub "(1 as _x)" "1";
  lub "1" "(1 as _x)";
  lub "1" "1";
  lub "1" "2";
  lub "(1 | 2)" "1";
  lub "(1 | 2)" "(2 | 3)";
  lub "(1, _)" "(_, 2)";
  lub "(~a:1, ~b:_)" "(~a:_, ~b:2)";
  lub "#(1, _)" "#(_, 2)";
  lub "lazy 1" "lazy _";
  lub "Some 1" "Some _";
  lub "Some _" "None";
  lub "`A 1" "`A _";
  lub "`A 1" "`B _";
  lub "`A" "`A";
  lub "`A" "`B";
  lub "[| 1; _ |]" "[| _; 2 |]";
  lub "[| 1; _ |]" "[| _ |]";
  let decls = "type r = { a : int; b : int; c : int }" in
  lub ~decls "{ a = 1 }" "{ b = 2 }";
  lub ~decls "{ b = 2 }" "{ a = 1 }";
  lub ~decls "{ a = 1; c = 3 }" "{ a = _; b = 2 }"

let () =
  section "lubs";
  match patterns "let _ = function 1 -> () | 2 -> () | (1 | 2) -> ()" with
  | [p1; p2; p12] ->
    let rs = Parmatch.lubs [p1; p2] [p12; p12] in
    Printf.printf "lubs [1; 2] [1|2; 1|2] = [%s]\n"
      (String.concat "; " (List.map to_string rs))
  | _ -> assert false

(* [compats ps qs] is [false] for lists of different lengths. *)
module C = Parmatch.Compat (struct
  let equal = Data_types.equal_constr
end)

let () =
  section "compats";
  match patterns "let _ = function 1 -> () | _ -> ()" with
  | [p; q] ->
    Printf.printf "compats [1] [_] = %b\n" (C.compats [p] [q]);
    Printf.printf "compats [1] [] = %b\n" (C.compats [p] []);
    Printf.printf "compats [] [_] = %b\n" (C.compats [] [q])
  | _ -> assert false

(* [set_args q r] replaces the arguments of the wildcard-headed pattern [q] with
   the first elements of [r]: it must have enough of them, and [q] must be a
   constructor, not a variable. *)
let () =
  section "set_args";
  let set_args case r =
    match patterns ("let _ = function " ^ case ^ " -> ()") with
    | [q] ->
      Printf.printf "set_args (%s) [%s] raises %s\n" case
        (String.concat "; " (List.map (fun _ -> case) r))
        (raises (fun () -> Parmatch.set_args q (List.map (fun () -> q) r)))
    | _ -> assert false
  in
  set_args "Some _" [];
  set_args "`A _" [];
  set_args "lazy _" [];
  set_args "x" [()]

(* [complete_constrs] only applies to constructors of variant types. *)
let () =
  section "complete_constrs";
  match patterns "type e = ..  type e += E  let _ = function E -> ()" with
  | [({ pat_desc = Tpat_construct (_, cstr, _, _, _); _ } as p)] ->
    Printf.printf "complete_constrs E [] raises %s\n"
      (raises (fun () ->
           Parmatch.complete_constrs { p with pat_desc = cstr } []))
  | _ -> assert false

(* [irrefutable p] holds when [p] matches all the values of its type. [inactive
   ~partial p] holds when matching [p] (in a match that is total, if [partial]
   is [Total]) has no effect: it doesn't force lazy values or read mutable
   fields. *)
let () =
  section "irrefutable and inactive";
  let decls =
    "type r = { i : int; mutable m : int }  type u = #{ ui : int; uj : int }"
  in
  let cases =
    [ "_";
      "x";
      "1";
      "\"s\"";
      "(_, _)";
      "#(_, 1)";
      "#()";
      "#true";
      "Some _";
      "None";
      "lazy _";
      "[| _ |]";
      "[: _ :]";
      "`A";
      "`B _";
      "{ i = _ }";
      "{ m = _ }";
      "#{ ui = _; uj = _ }";
      "(1 | 2)";
      "(Some _ | None)";
      "(_ as x)" ]
  in
  List.iter
    (fun case ->
      match patterns (decls ^ " let _ = function " ^ case ^ " -> ()") with
      | [p] ->
        Printf.printf "%s: irrefutable %b, inactive (total) %b, inactive %b\n"
          case (Parmatch.irrefutable p)
          (Parmatch.inactive ~partial:Total p)
          (Parmatch.inactive ~partial:Partial p)
      | _ -> assert false)
    cases

(* [check_partial] on a match without cases: it is partial, silently. *)
let () =
  section "check_partial";
  match Parmatch.check_partial (fun p -> Some p) Location.none [] with
  | Partial -> print_endline "no cases: Partial"
  | Total -> print_endline "no cases: Total"

(* [General.erase] is the inverse of [General.view], including on variables and
   aliases. *)
let () =
  section "General.view and erase";
  let same (p : Typedtree.pattern) (q : Typedtree.pattern) =
    match p.pat_desc, q.pat_desc with
    | Tpat_var { id; _ }, Tpat_var { id = id'; _ }
    | Tpat_fun_layout { id; _ }, Tpat_fun_layout { id = id'; _ } ->
      Ident.same id id'
    | Tpat_alias { pattern; id; _ }, Tpat_alias { pattern = q; id = id'; _ } ->
      Ident.same id id' && pattern == q
    | _ -> false
  in
  let roundtrip name src =
    List.iter
      (fun p ->
        let p' = Patterns.General.(erase (view p)) in
        Printf.printf "%s: %s\n" name
          (if same p p' then "same" else "different"))
      (patterns src)
  in
  roundtrip "variable" "let _ = function x -> x";
  roundtrip "alias" "let _ = function (Some _ as x) -> x";
  roundtrip "layout-polymorphic variable"
    "let _ = fun () -> let poly_ f y = y in f"

(* Rows of a matrix are not empty. *)
let () =
  section "Non_empty_row";
  Printf.printf "of_initial [] raises %s\n"
    (raises (fun () -> Patterns.Non_empty_row.of_initial []))

(* The arity of a head is its number of arguments. *)
let () =
  section "Head.arity";
  match patterns "let _ = function #() -> ()" with
  | [p] -> (
    match Patterns.General.(view p).pat_desc with
    | #Patterns.Simple.view as view ->
      let head, args = Patterns.Head.deconstruct { p with pat_desc = view } in
      Printf.printf "#(): arity %d, %d arguments\n" (Patterns.Head.arity head)
        (List.length args)
    | _ -> assert false)
  | _ -> assert false
