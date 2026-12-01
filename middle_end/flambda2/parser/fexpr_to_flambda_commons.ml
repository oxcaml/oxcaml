let map_accum_left f env l =
  let next (acc, env) x =
    let y, env = f env x in
    y :: acc, env
  in
  let acc, env = List.fold_left next ([], env) l in
  List.rev acc, env

(* Continuation variables *)
module C = struct
  type t = string

  let compare = String.compare
end

module CM = Map.Make (C)

(* Variables *)
module V = struct
  type t = string

  let compare = String.compare
end

module VM = Map.Make (V)

(* Code ids (globally scoped, so updates are in-place) *)
module D = struct
  type t = string

  let equal = String.equal

  let hash = Hashtbl.hash
end

module DM = Hashtbl.Make (D)

(* Function slots (globally scoped, so updates are in-place) *)
module U = struct
  type t = string

  let equal = String.equal

  let hash = Hashtbl.hash
end

module UT = Hashtbl.Make (U)

(* Variables within closures (globally scoped, so updates are in-place) *)
module W = struct
  type t = string

  let equal = String.equal

  let hash = Hashtbl.hash
end

module WT = Hashtbl.Make (W)

type env =
  { done_continuation : Continuation.t * int;
    error_continuation : Exn_continuation.t;
    continuations : (Continuation.t * int) CM.t;
    exn_continuations : Continuation.t CM.t;
    toplevel_alloc_region : Variable.t;
    variables : Variable.t VM.t;
    code_ids : Code_id.t DM.t;
    function_slots : Function_slot.t UT.t;
    vars_within_closures : Value_slot.t WT.t
  }

let init_env () =
  let done_continuation =
    Continuation.create ~sort:Toplevel_return ~name:"done" ()
  in
  let exn_handler = Continuation.create ~name:"error" () in
  let error_continuation =
    Exn_continuation.create ~exn_handler ~extra_args:[]
  in
  let toplevel_alloc_region =
    Variable.create "toplevel_alloc_region" Flambda_kind.region
  in
  { done_continuation = done_continuation, 1;
    error_continuation;
    continuations = CM.empty;
    exn_continuations = CM.empty;
    toplevel_alloc_region;
    variables = VM.empty;
    code_ids = DM.create 10;
    function_slots = UT.create 10;
    vars_within_closures = WT.create 10
  }

let enter_code env =
  { continuations = CM.empty;
    exn_continuations = CM.empty;
    toplevel_alloc_region = env.toplevel_alloc_region;
    variables = env.variables;
    done_continuation = env.done_continuation;
    error_continuation = env.error_continuation;
    code_ids = env.code_ids;
    function_slots = env.function_slots;
    vars_within_closures = env.vars_within_closures
  }

let chop_stamp name =
  match String.split_on_char '/' name with
  | [] | _ :: _ :: _ :: _ -> Misc.fatal_errorf "invalid id '%s'" name
  | [name] | [name; _] -> name

let fresh_cont env { Fexpr.txt = name; loc = _ } ~sort ~arity =
  let c = Continuation.create ~sort ~name:(chop_stamp name) () in
  c, { env with continuations = CM.add name (c, arity) env.continuations }

let fresh_exn_cont env { Fexpr.txt = name; loc = _ } ~arity =
  let c = Continuation.create ~name:(chop_stamp name) () in
  ( c,
    { env with
      continuations = CM.add name (c, arity) env.continuations;
      exn_continuations = CM.add name c env.exn_continuations
    } )

let fresh_var env { Fexpr.txt = name; loc = _ } k =
  let v = Variable.create (chop_stamp name) ~user_visible:() k in
  let v_duid = Flambda_debug_uid.none in
  (* CR sspies: In the future, try to improve the debug UID propagation here. *)
  v, v_duid, { env with variables = VM.add name v env.variables }

let compilation_unit { Fexpr.ident; linkage_name } =
  (* CR lmaurer: This ignores the ident when the linkage name is given; is that
     what we want? Why did we have the ability to specify both? *)
  let linkage_name = linkage_name |> Option.value ~default:ident in
  Compilation_unit.of_string linkage_name

let fresh_or_existing_code_id env { Fexpr.txt = qualname; loc = _ } =
  match qualname with
  | Fexpr.Qualified (cunit, name) -> (
    let cunit =
      match cunit with
      | None -> Current_unit.get_cu_exn ()
      | Some cunit -> compilation_unit cunit
    in
    match name with
    | None -> Misc.fatal_error "Code ids must have an explicit name"
    | Some linkage_name -> (
      match Structured_mangling.Parse.parse linkage_name with
      | None -> (
        let linkage_name = Linkage_name.of_string linkage_name in
        match
          Flambda2_import.Symbol.unsafe_create cunit linkage_name
          |> Flambda2_import.Symbol.as_compilation_unit_and_name
        with
        | None ->
          Misc.fatal_errorf "Invalid flat name for code id: %a"
            Linkage_name.print linkage_name
        | Some (cunit, name) ->
          let name =
            if String.ends_with ~suffix:"_code" name
            then String.sub name 0 (String.length name - String.length "_code")
            else name
          in
          (* strip name_stamp *)
          let name =
            match String.rindex name '_' with
            | i -> String.sub name 0 i
            | exception Invalid_argument _ ->
              Misc.fatal_errorf "Invalid flat name for code id: %a"
                Linkage_name.print linkage_name
          in
          (* Extract slot stamp *)
          let name, slot_stamp =
            match String.rindex name '_' with
            | exception Invalid_argument _ ->
              Misc.fatal_errorf "Invalid flat name for code id: %a"
                Linkage_name.print linkage_name
            | i -> (
              let slot_stamp =
                String.sub name (i + 1) (String.length name - i - 1)
              in
              match int_of_string_opt slot_stamp with
              | None -> name, None
              | Some slot_stamp -> String.sub name 0 i, Some slot_stamp)
          in
          Code_id.unsafe_create ~name ~slot_stamp ~debug:Debuginfo.none cunit
            linkage_name)
      | Some path ->
        let rec extract_name_and_stamps stamps : _ Structured_mangling.path -> _
            = function
          | [] -> assert false
          | Stamp stamp :: rev_path ->
            extract_name_and_stamps (stamp :: stamps) rev_path
          | Function name :: _ -> name, stamps
          | ( Compilation_unit _ | Inline_marker | Module _ | Anonymous_module _
            | Class _ | Anonymous_function _ | Lazy _ | Partial_function _ )
            :: _ ->
            assert false
        in
        let name, stamps = extract_name_and_stamps [] (List.rev path) in
        let slot_stamp =
          match stamps with
          | [_name_stamp] -> None
          | [slot_stamp; _name_stamp] -> Some slot_stamp
          | _ ->
            Misc.fatal_errorf "Invalid structured mangling name for code id: %s"
              linkage_name
        in
        Code_id.unsafe_create ~name ~slot_stamp ~debug:Debuginfo.none cunit
          (Linkage_name.of_string linkage_name)))
  | Fexpr.Unqualified name -> (
    match DM.find_opt env.code_ids name with
    | Some code_id -> code_id
    | None ->
      let c =
        Code_id.create ~name ~slot_stamp:None ~debug:Debuginfo.none
          (Current_unit.get_cu_exn ())
      in
      DM.add env.code_ids name c;
      c)

let fresh_function_slot env { Fexpr.txt = name; loc = _ } ~size =
  let c = Function_slot.create (Current_unit.get_cu_exn ()) ~name ~size in
  UT.add env.function_slots name c;
  c

let fresh_or_existing_function_slot env ({ Fexpr.txt = name; loc = _ } as id)
    ~size =
  match UT.find_opt env.function_slots name with
  | None -> fresh_function_slot env id ~size
  | Some function_slot -> function_slot

let fresh_value_slot env { Fexpr.txt = name; loc = _ } kind =
  let c =
    Value_slot.create
      (Current_unit.get_cu_exn ())
      ~name ~is_always_immediate:false kind
  in
  WT.add env.vars_within_closures name c;
  c

let fresh_or_existing_value_slot env ({ Fexpr.txt = name; _ } as id) kind =
  match WT.find_opt env.vars_within_closures name with
  | None -> fresh_value_slot env id kind
  | Some value_slot -> value_slot

let print_scoped_location ppf loc =
  match (loc : Lambda.scoped_location) with
  | Loc_unknown -> Format.pp_print_string ppf "Unknown"
  | Loc_known { loc; _ } -> Location.print_loc ppf loc

let get_symbol (_env : env) { Fexpr.txt = qualname; loc = _ } =
  match qualname with
  | Fexpr.Unqualified name ->
    let cunit = Current_unit.get_cu_exn () in
    Symbol.create cunit (Linkage_name.of_string name)
  | Fexpr.Qualified (cu, name) -> (
    let cunit =
      match cu with
      | None -> Current_unit.get_cu_exn ()
      | Some cu -> compilation_unit cu
    in
    match name with
    | None -> Symbol.for_compilation_unit cunit
    | Some name -> Symbol.unsafe_create cunit (Linkage_name.of_string name))

let find_with ~descr ~find map { Fexpr.txt = name; loc } =
  match find name map with
  | None ->
    Misc.fatal_errorf "Unbound %s %s: %a" descr name print_scoped_location loc
  | Some a -> a

let find_function_slot env id =
  find_with ~descr:"function_slot"
    ~find:(fun map name -> UT.find_opt name map)
    env.function_slots id

let declare_symbol (env : env) sym =
  let s = get_symbol env sym in
  if not (Current_unit.is_current (Symbol.compilation_unit s))
  then
    Misc.fatal_errorf "Cannot declare non-local symbol %a: %a"
      Print_fexpr.symbol sym print_scoped_location sym.Fexpr.loc;
  s

let find_cont_id env c =
  find_with ~descr:"continuation id" ~find:CM.find_opt env.continuations c

let find_cont env (c : Fexpr.continuation) =
  match c with
  | Special Done -> env.done_continuation
  | Special Error -> Exn_continuation.exn_handler env.error_continuation, 1
  | Named cont_id -> find_cont_id env cont_id

let find_result_cont env (c : Fexpr.result_continuation) :
    Apply_expr.Result_continuation.t =
  match c with
  | Return c -> Return (fst (find_cont env c))
  | Never_returns -> Never_returns

let find_exn_cont_id env c =
  find_with ~descr:"exn_continuation" ~find:CM.find_opt env.exn_continuations c

let find_exn_cont env (c : Fexpr.continuation)
    (extra_args : (Int_ids.Simple.t * Flambda_kind.With_subkind.full_kind) list)
    =
  match c with
  | Special Done -> Misc.fatal_error "done is not an exception continuation"
  | Special Error -> env.error_continuation
  | Named cont_id ->
    let c = find_exn_cont_id env cont_id in
    Exn_continuation.create ~exn_handler:c ~extra_args

let find_var env v =
  find_with ~descr:"variable" ~find:VM.find_opt env.variables v

let find_region env (r : Fexpr.region) =
  match r with
  | Toplevel_alloc_region -> env.toplevel_alloc_region
  | Named v -> find_var env v

let find_code_id env code_id = fresh_or_existing_code_id env code_id
