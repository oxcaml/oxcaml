(* TEST
 flags = "-dno-unique-ids -extension proofs -I ${ocamlsrcdir}/lambda";
 expect;
*)

(* Printing utility: *)
let print_lambda = Format.printf "%a@." Printlambda.lambda
[%%expect{|
val print_lambda : Lambda.lambda -> unit = <fun>
|}]

(* Slambda eval, no bells and whistles: *)
let slambda_eval tlambda =
  let (_, rawlambda) = Slambda.eval ~cu_static_data:(fun _ -> None) tlambda in
  rawlambda
[%%expect{|
val slambda_eval : Lambda.lambda -> Lambda.lambda = <fun>
|}]

(* Well-typed but meaningless values to be used later: *)
let type_expr : Types.type_expr =
  Types.create_expr Tnil ~level:42 ~scope:42 ~id:42
let null : Lambda.lambda =
  Lconst Const_null
let forty_two : Lambda.lambda =
  Lambda.tagged_immediate 42
[%%expect{|
val type_expr : Types.type_expr = <abstr>
val null : Lambda.lambda = Lambda.Lconst Lambda.Const_null
val forty_two : Lambda.lambda =
  Lambda.Lconst (Lambda.Const_base (Typedtree.Const_int 42))
|}]

(* Check that we print [Lsafe]: *)
let () =
  Lsafe (Assumed_safe, null)
  |> print_lambda
[%%expect{|
(assume_safe_ <null>)
|}]

(* Check that we also print provable [Lsafe]: *)
let () =
  Lsafe (Proven_safe (Env_empty, Semantic_type type_expr), null)
  |> print_lambda;
[%%expect{|
(proven_safe_ <null>)
|}]

(* Slambda needs to erase [Lsafe]: *)
let () =
  Lsafe (Assumed_safe, Lconst Const_null)
  |> slambda_eval
  |> print_lambda
[%%expect{|
<null>
|}]

(* Slambda also needs to erase proven [Lsafe]: *)
let () =
  Lsafe (Proven_safe (Env_empty, Semantic_type type_expr), null)
  |> slambda_eval
  |> print_lambda
[%%expect{|
<null>
|}]

(* Slambda eval preserves physical equality (for performance): *)
let () =
  let phys : Lambda.lambda = Lsequence (null, null) (* arbitrary *) in
  let safe : Lambda.lambda = Lsafe (Assumed_safe, phys) in
  let safe_5x : Lambda.lambda =
    Lsafe
      (Assumed_safe,
       Lsafe
         (Assumed_safe,
          Lsafe
            (Assumed_safe,
             Lsafe
               (Assumed_safe,
                Lsafe
                  (Assumed_safe,
                   phys)))))
  in
  assert (Lambda.map Fun.id phys == phys);
  assert (Lambda.map Fun.id safe == safe);
  assert (Lambda.map Fun.id safe_5x == safe_5x);
  assert (slambda_eval phys == phys);
  assert (slambda_eval safe == phys); (* *not* [== safe]! erased *)
  assert (slambda_eval safe_5x == phys);
  Format.printf "OK@."
[%%expect{|
OK
|}]

(* Substitution recurses into safe blocks: *)
let () =
  let x = Ident.create_local "x" in
  let proven_int : Lambda.why_safe =
    Proven_safe (Env_empty, Semantic_type Predef.type_int)
  in
  let safe_x : Lambda.lambda = Lsafe (proven_int, Lvar x) in
  let safe_5x : Lambda.lambda =
    Lsafe
      (proven_int,
       Lsafe
         (Assumed_safe,
          Lsafe
            (proven_int,
             Lsafe
               (Assumed_safe,
                Lsafe
                  (proven_int,
                   Lvar x)))))
  in
  let mapping = Ident.Map.singleton x forty_two in
  let subst : Lambda.lambda -> Lambda.lambda =
    Lambda.subst (fun _ _ env -> env) mapping
  in
  let (why_safe, body) =
    match subst safe_x with
    | Lsafe (why_safe, body) -> (why_safe, body)
    | _ -> failwith "not Lsafe"
  in
  assert (why_safe == proven_int); (* physical equality! *)
  assert (body == forty_two); (* also physical equality *)
  subst safe_5x
  |> print_lambda;
  Lambda.map (function Lvar _ -> forty_two | e -> e) safe_5x
  |> print_lambda;
[%%expect{|
(proven_safe_ (assume_safe_ (proven_safe_ (assume_safe_ (proven_safe_ 42)))))
(proven_safe_ (assume_safe_ (proven_safe_ (assume_safe_ (proven_safe_ 42)))))
|}]

(* Safety must preserve tail position: *)
let () =
  let safe_null : Lambda.lambda = Lsafe (Assumed_safe, null) in
  let tail l = Format.printf "tail-position "; print_lambda l in
  let non_tail _ = failwith "unexpected non-tail position" in
  Lambda.shallow_iter ~tail ~non_tail safe_null;
  Lambda.shallow_map
    ~tail:(fun _ -> Lambda.tagged_immediate 42)
    ~non_tail
    safe_null
  |> print_lambda
[%%expect{|
tail-position <null>
(assume_safe_ 42)
|}]

(* Safety must preserve free variables: *)
let () =
  let x = Ident.create_local "x" in
  Lambda.free_variables (Lsafe (Assumed_safe, Lvar x))
  |> Format.printf "%a@." Ident.Set.print
[%%expect{|
{ x }
|}]

(* Proven-safe expressions can't be shared, since [Types.type_expr] is possibly
   cyclic and [Env.t] is huge, but assumed-safe expressions can be shared: *)
let () =
  let print_sharing_key (lambda : Lambda.lambda) : unit =
    match Lambda.make_key lambda with
    | None -> Format.printf "<none>@."
    | Some lambda -> print_lambda lambda
  in
  forty_two
  |> print_sharing_key;
  Lsafe (Assumed_safe, forty_two)
  |> print_sharing_key;
  Lsafe (Assumed_safe, Lsafe (Assumed_safe, Lsafe (Assumed_safe, forty_two)))
  |> print_sharing_key;
  Lsafe (Proven_safe (Env_empty, Semantic_type type_expr), forty_two)
  |> print_sharing_key;
  Lsafe
    (Assumed_safe,
     Lsafe
       (Proven_safe (Env_empty, Semantic_type type_expr),
        forty_two))
  |> print_sharing_key
[%%expect{|
42
(assume_safe_ 42)
(assume_safe_ (assume_safe_ (assume_safe_ 42)))
<none>
<none>
|}]

(* Safety must preserve allocation regions: *)
let () =
  let print_may_allocate (lambda : Lambda.lambda) : unit =
    let may : bool = Lambda.may_allocate_in_region lambda in
    Format.printf "%a may%s allocate@."
      Printlambda.lambda lambda
      (if may then "" else " NOT")
  in
  let don't_allocate : Lambda.lambda = null in
  let allocate : Lambda.lambda =
    Lprim
      ( Pmakeblock (42, Immutable, All_value, Lambda.alloc_local)
      , [null]
      , Loc_unknown
      )
  in
  don't_allocate
  |> print_may_allocate;
  allocate
  |> print_may_allocate;
  Lsafe (Assumed_safe, don't_allocate)
  |> print_may_allocate;
  Lsafe (Assumed_safe, allocate)
  |> print_may_allocate
[%%expect{|
<null> may NOT allocate
(makelocalblock 42 <null>) may allocate
(assume_safe_ <null>) may NOT allocate
(assume_safe_ (makelocalblock 42 <null>)) may allocate
|}]
