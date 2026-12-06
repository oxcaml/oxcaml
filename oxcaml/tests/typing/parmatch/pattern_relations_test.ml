(* Ported from Leo White (AI)'s tests that kill the mutants of typing/. *)

(* [Parmatch.Compat.compat], [Parmatch.le_pat] and [Parmatch.lub] against a
   model of matching. For each type below, we write out its values (as patterns
   without wildcards) and some patterns, and check the laws that define the
   three functions, for every pair of patterns: - [compat p q] holds iff some
   value matches both [p] and [q]; - [le_pat p q] holds iff every value that
   matches [q] matches [p]; - [lub p q] raises [Empty] iff no value matches
   both, and otherwise matches exactly the values that match both [p] and [q],
   and has their type. Only the failures of the laws are printed. *)

open Typedtree

let () = Language_extension.enable_of_string_exn "layouts_alpha"

let () = ignore Printtyp.type_expr

(* The test inputs are not exhaustive and have unused cases. *)
let () = ignore (Warnings.parse_options false "-a")

(* The patterns of the cases of the last [let _ = function ...] of [src]. *)
let patterns src =
  let lexbuf = Lexing.from_string src in
  Location.init lexbuf "test.ml";
  let str = Parse.implementation lexbuf in
  let tstr, _, _, _, _, _ =
    Typemod.type_structure (Lazy.force Env.initial) str
  in
  let cases_of_item (item : structure_item) =
    match item.str_desc with
    | Tstr_value
        (_, [{ vb_expr = { exp_desc = Texp_function { body; _ }; _ }; _ }]) -> (
      match body with
      | Tfunction_cases { fc_cases; _ } ->
        Some (List.map (fun (c : _ case) -> c.c_lhs) fc_cases)
      | Tfunction_body _ -> None)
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

let type_to_string ty = Format.asprintf "%a" Printtyp.type_expr ty

(* The model: whether the value [v] (a pattern without wildcards, variables or
   or-patterns) matches [p]. *)
let same_constant (c1 : Typedtree.constant) (c2 : Typedtree.constant) =
  match c1, c2 with
  | Const_string (s1, _, _), Const_string (s2, _, _) -> String.equal s1 s2
  | Const_float f1, Const_float f2 -> float_of_string f1 = float_of_string f2
  | _ -> c1 = c2

let rec matches (p : pattern) (v : pattern) =
  match p.pat_desc, v.pat_desc with
  | (Tpat_any | Tpat_var _), _ -> true
  | Tpat_alias { pattern; _ }, _ -> matches pattern v
  | Tpat_or (p1, p2, _), _ -> matches p1 v || matches p2 v
  | Tpat_constant c1, Tpat_constant c2 -> same_constant c1 c2
  | Tpat_unboxed_unit, Tpat_unboxed_unit -> true
  | Tpat_unboxed_bool b1, Tpat_unboxed_bool b2 -> b1 = b2
  | Tpat_tuple ps, Tpat_tuple vs | Tpat_unboxed_tuple ps, Tpat_unboxed_tuple vs
    ->
    List.for_all2
      (fun (l1, p, _) (l2, v, _) ->
        Option.equal String.equal l1 l2 && matches p v)
      ps vs
  | Tpat_construct (_, c1, _, ps, _), Tpat_construct (_, c2, _, vs, _) ->
    String.equal c1.cstr_name c2.cstr_name
    && List.for_all2 (fun (_, p) (_, v) -> matches p v) ps vs
  | Tpat_variant (l1, p, _), Tpat_variant (l2, v, _) -> (
    String.equal l1 l2
    &&
    match p, v with
    | None, None -> true
    | Some p, Some v -> matches p v
    | _ -> false)
  | Tpat_record (ps, _, _), Tpat_record (vs, _, _) ->
    List.for_all
      (fun (_, lbl, p) ->
        let _, _, v =
          List.find
            (fun (_, (lbl' : Data_types.label_description), _) ->
              lbl'.lbl_pos = lbl.Data_types.lbl_pos)
            vs
        in
        matches p v)
      ps
  | ( Tpat_record_unboxed_product (ps, _, _),
      Tpat_record_unboxed_product (vs, _, _) ) ->
    List.for_all
      (fun (_, lbl, p) ->
        let _, _, v =
          List.find
            (fun (_, (lbl' : Data_types.unboxed_label_description), _) ->
              lbl'.lbl_pos = lbl.Data_types.lbl_pos)
            vs
        in
        matches p v)
      ps
  | Tpat_array (am1, _, ps), Tpat_array (am2, _, vs) ->
    Types.is_mutable am1 = Types.is_mutable am2
    && List.length ps = List.length vs
    && List.for_all2 matches ps vs
  | Tpat_lazy p, Tpat_lazy v -> matches p v
  | _ -> false

module C = Parmatch.Compat (struct
  let equal = Data_types.equal_constr
end)

(* [values] and [pats] are the cases of [function v1 -> () | ... | p1 -> () |
   ...], after [decls]. *)
let check ?(decls = "") name values pats =
  let src =
    Printf.sprintf "%s let _ = function %s -> ()" decls
      (String.concat " -> () | " (values @ pats))
  in
  let all = patterns src in
  let nv = List.length values in
  let vs = List.filteri (fun i _ -> i < nv) all in
  let ps = List.filteri (fun i _ -> i >= nv) all in
  (* Only the first failure of each law is printed. *)
  let failures = ref 0 in
  let reported = Hashtbl.create 4 in
  let fail law fmt =
    incr failures;
    if Hashtbl.mem reported law
    then Printf.ifprintf stdout fmt
    else begin
      Hashtbl.add reported law ();
      Printf.printf fmt
    end
  in
  List.iter
    (fun p ->
      List.iter
        (fun q ->
          let both = List.filter (fun v -> matches p v && matches q v) vs in
          let sp = to_string p and sq = to_string q in
          let compat = C.compat p q in
          if compat <> (both <> [])
          then fail "compat" "%s: compat %s %s = %b\n" name sp sq compat;
          let le = Parmatch.le_pat p q in
          let model_le =
            List.for_all (fun v -> matches p v || not (matches q v)) vs
          in
          if le <> model_le
          then fail "le_pat" "%s: le_pat %s %s = %b\n" name sp sq le;
          match Parmatch.lub p q with
          | exception Parmatch.Empty ->
            if both <> []
            then fail "lub" "%s: lub %s %s raises Empty\n" name sp sq
          | r ->
            let sr = to_string r in
            if both = [] then fail "lub" "%s: lub %s %s = %s\n" name sp sq sr;
            List.iter
              (fun v ->
                if matches r v <> List.memq v both
                then
                  fail "lub" "%s: lub %s %s = %s, on %s\n" name sp sq sr
                    (to_string v))
              vs;
            let tr = type_to_string r.pat_type
            and tp = type_to_string p.pat_type in
            if not (String.equal tr tp)
            then fail "type" "%s: lub %s %s has type %s\n" name sp sq tr)
        ps)
    ps;
  Printf.printf "%s: %d patterns, %d failures\n" name (List.length ps) !failures

let () =
  check "constructors" ~decls:"type t = A | B of bool | C of bool * bool"
    [ "A";
      "B true";
      "B false";
      "C (true, true)";
      "C (true, false)";
      "C (false, true)";
      "C (false, false)" ]
    [ "_";
      "A";
      "B _";
      "B true";
      "(B true as _x)";
      "(A | B false)";
      "C (true, _)";
      "C (_, false)";
      "(C (true, _) as _y)";
      "(_ as _z)" ]

let () =
  check "variants"
    ["`A"; "`B true"; "`B false"; "`C"]
    [ "_";
      "`A";
      "`B _";
      "`B true";
      "(`B false as _x)";
      "(`A | `B false)";
      "(`A | `C)";
      "`C" ]

let () =
  check "constants" ["0"; "1"; "2"]
    ["_"; "0"; "1"; "(0 | 1)"; "(1 | 2)"; "(1 as _x)"]

let () = check "floats" ["1.0"; "2.0"] ["_"; "1.0"; "1."; "2.0"; "(1.0 as _x)"]

let () = check "strings" ["\"a\""; "\"b\""] ["_"; "\"a\""; "{|a|}"; "\"b\""]

(* CR-someday: the result of [lub] on lazy patterns has the type of their
   arguments. *)
let () =
  check "lazy"
    ["lazy true"; "lazy false"]
    ["_"; "lazy _"; "lazy true"; "lazy false"; "(lazy true | lazy false)"]

let () =
  check "tuples"
    ["(true, true)"; "(true, false)"; "(false, true)"; "(false, false)"]
    [ "_";
      "(true, _)";
      "(_, false)";
      "((true, _) as _x)";
      "(true, true)";
      "((false, _) | (_, false))" ]

let () =
  check "labeled tuples"
    [ "(~a:true, ~b:true)";
      "(~a:true, ~b:false)";
      "(~a:false, ~b:true)";
      "(~a:false, ~b:false)" ]
    ["_"; "(~a:true, ~b:_)"; "(~a:_, ~b:false)"; "(~a:true, ~b:true)"]

let () =
  check "unboxed tuples"
    ["#(true, true)"; "#(true, false)"; "#(false, true)"; "#(false, false)"]
    ["_"; "#(true, _)"; "#(_, false)"; "#(true, true)"]

let () =
  check "records" ~decls:"type r = { a : bool; b : bool; c : bool }"
    (List.concat_map
       (fun a ->
         List.concat_map
           (fun b ->
             List.map
               (fun c -> Printf.sprintf "{ a = %s; b = %s; c = %s }" a b c)
               ["true"; "false"])
           ["true"; "false"])
       ["true"; "false"])
    [ "_";
      "{ a = true; _ }";
      "{ b = false; _ }";
      "{ a = true; c = true; _ }";
      "{ b = true; c = _; _ }";
      "({ c = false; _ } as _x)";
      "{ a = false; b = false; c = false }";
      "{ c = false; _ }";
      "{ a = false; b = _; _ }";
      "{ b = true; _ }";
      "{ b = _; c = false; _ }" ]

(* CR-someday: [lub] raises [Empty] on all unboxed records and booleans. *)
let () =
  check "unboxed records" ~decls:"type r = #{ a : bool; b : bool }"
    [ "#{ a = true; b = true }";
      "#{ a = true; b = false }";
      "#{ a = false; b = true }";
      "#{ a = false; b = false }" ]
    ["_"; "#{ a = true; _ }"; "#{ b = false; _ }"; "#{ a = true; b = true }"]

let () = check "unboxed booleans" ["#true"; "#false"] ["_"; "#true"; "#false"]

let () =
  check "arrays"
    [ "[||]";
      "[| true |]";
      "[| false |]";
      "[| true; true |]";
      "[| true; false |]";
      "[| false; true |]";
      "[| false; false |]" ]
    [ "_";
      "[||]";
      "[| _ |]";
      "[| true |]";
      "[| _; false |]";
      "([| true; _ |] as _x)";
      "[| true; true |]" ]

let () =
  check "immutable arrays"
    ["[::]"; "[: true :]"; "[: false :]"; "[: true; false :]"]
    ["_"; "[: _ :]"; "[: true :]"; "[: _; false :]"]

(* A pattern with a tag that is not in the type of the matched value (here, an
   upper bound) matches nothing, so every pattern is greater: [le_pat p q] holds
   for such a [q], wherever the tag is in [q]. Each [p] is an or-pattern, which
   [le_pat] checks by looking for values. *)
let () =
  let le ?(decls = "") ty p q =
    match
      patterns
        (Printf.sprintf "%s let _ = (function %s -> () | %s -> () : %s -> unit)"
           decls p q ty)
    with
    | [p'; q'] ->
      Printf.printf "le_pat %s %s = %b\n" p q (Parmatch.le_pat p' q')
    | _ -> assert false
  in
  let v = "[< `A | `B]" in
  le
    ("bool * " ^ v ^ " option")
    "((true, Some `A) | (true, Some `A))" "(false, Some `C)";
  le
    ("bool * " ^ v ^ " array")
    "((true, [| `A |]) | (true, [| `A |]))" "(false, [| `C |])";
  le
    (Printf.sprintf "bool * (%s * %s)" v v)
    "((true, (`A, `A)) | (true, (`A, `A)))" "(false, (`A, `C))";
  le
    (Printf.sprintf "bool * (%s * %s)" v v)
    "((true, (`A, `A)) | (true, (`A, `A)))" "(false, (`C, `A))";
  le ~decls:"type 'a r = { f : 'a }"
    ("bool * " ^ v ^ " r")
    "((true, { f = `A }) | (true, { f = `A }))" "(false, { f = `C })";
  le ~decls:"type 'a u = #{ g : 'a; h : int }"
    ("bool * " ^ v ^ " u")
    "((true, #{ g = `A; h = _ }) | (true, #{ g = `A; h = _ }))"
    "(false, #{ g = `C; h = _ })";
  le
    ("bool * " ^ v ^ " lazy_t")
    "((true, lazy `A) | (true, lazy `A))" "(false, lazy `C)";
  le ("bool * " ^ v) "((true, `A) | (true, `A))" "(false, (`C as _x))";
  le ("bool * " ^ v) "((true, `A) | (true, `A))" "(false, (`C | `C))";
  le (v ^ " * bool") "((`A, true) | (`A, true))" "(`C, false)";
  le (v ^ " * bool") "((`A, _) | (`C, true))" "(_, false)"
