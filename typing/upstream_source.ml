open Types
module Mode = Mode.With_locality
module Const = Mode.Const

type eta =
  { labels : arg_label list;
    erased_type : type_expr
  }

type arrow =
  { label : arg_label;
    arg_mode : Const.t;
    ret_mode : Const.t;
    ty_arg : type_expr;
    ty_ret : type_expr
  }

(* A mode that is still a variable imposes nothing: it is legacy for our
   purposes. *)
let const mode =
  Option.value (Mode.Guts.check_const mode) ~default:Const.legacy

let is_legacy mode = Const.equal mode Const.legacy

(* The arrows of [ty], up to the first one that takes a polymorphic argument:
   [fun x -> f x] does not typecheck for such an [f]. *)
let rec spine env visited ty =
  let ty = Ctype.expand_head env ty in
  if Btype.TypeSet.mem ty visited
  then []
  else
    match get_desc ty with
    | Tarrow ((label, arg_mode, ret_mode), ty_arg, ty_ret, _)
      when Btype.tpoly_is_mono ty_arg ->
      { label;
        arg_mode = const arg_mode;
        ret_mode = const ret_mode;
        ty_arg;
        ty_ret
      }
      :: spine env (Btype.TypeSet.add ty visited) ty_ret
    | _ -> []

(* Whether [f x y] is a single application, given the arrow that takes [x]:
   the function that the arrow returns must be no stronger than a partial
   application of [f] to [x] would be. This is the check that
   [Typecore.check_curried_application_complete] makes. *)
let returns_partial_application ~fun_mode arrow =
  let lower_bound mode = Const.partial_apply mode in
  let ret = (Const.split arrow.ret_mode).comonadic in
  Mode.Comonadic.Const.le (lower_bound fun_mode) ret
  && Mode.Comonadic.Const.le (lower_bound arrow.arg_mode) ret

(* The arrows that a single application of a value of this type can cover. *)
let rec first_application ~fun_mode = function
  | [] -> []
  | [arrow] -> [arrow]
  | arrow :: rest ->
    if returns_partial_application ~fun_mode arrow
    then arrow :: first_application ~fun_mode:arrow.ret_mode rest
    else [arrow]

let is_value env ty =
  match Jkind.get_layout env (Ctype.type_jkind_purely env ty) with
  | Some (Base (Scannable, _)) -> true
  | Some (Any _ | Base _ | Product _ | Univar _ | Genvar _ | Addressable _ | Box _)
  | None ->
    false

let arrow_is_legacy arrow =
  is_legacy arrow.arg_mode && is_legacy arrow.ret_mode

(* The shortest nonempty prefix of [arrows] whose result can be used at legacy
   modes and that leaves only legacy arrows. *)
let rec expansion = function
  | [] -> None
  | arrow :: rest ->
    if Const.le arrow.ret_mode Const.legacy
       && List.for_all arrow_is_legacy rest
    then Some [arrow]
    else Option.map (List.cons arrow) (expansion rest)

let eta env ty =
  let arrows =
    first_application ~fun_mode:Const.legacy
      (spine env Btype.TypeSet.empty ty)
  in
  let arrows =
    if List.for_all arrow_is_legacy arrows then None else expansion arrows
  in
  match arrows with
  | None -> None
  | Some arrows ->
    let accepts_legacy_arguments =
      List.for_all (fun arrow -> Const.le Const.legacy arrow.arg_mode) arrows
    in
    let result =
      List.fold_left (fun _ arrow -> arrow.ty_ret) ty arrows
    in
    let all_values =
      is_value env result
      && List.for_all
           (fun arrow -> is_value env (Btype.tpoly_get_mono arrow.ty_arg))
           arrows
    in
    if accepts_legacy_arguments && all_values
    then
      let erased_type =
        List.fold_right
          (fun arrow ty_ret ->
            Btype.newgenty
              (Tarrow
                 ( (arrow.label, Mode.legacy, Mode.legacy),
                   arrow.ty_arg,
                   ty_ret,
                   commu_ok )))
          arrows result
      in
      Some { labels = List.map (fun arrow -> arrow.label) arrows; erased_type }
    else None
