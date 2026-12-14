open Types
module Arrow_mode = Mode.With_locality
module Const = Arrow_mode.Const

type eta =
  { labels : arg_label list;
    erased_type : type_expr
  }

type use =
  | Typed_expression
  | Erased_type_only

type arrow =
  { label : arg_label;
    arg_mode : Const.t;
    ret_mode : Const.t;
    decided : bool;
        (* Whether inference has decided both modes. One that it has not is
           recorded as legacy. *)
    ty_arg : type_expr;
    ty_ret : type_expr
  }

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
      let arg_const = Arrow_mode.Guts.check_const arg_mode in
      let ret_const = Arrow_mode.Guts.check_const ret_mode in
      { label;
        arg_mode = Option.value arg_const ~default:Const.legacy;
        ret_mode = Option.value ret_const ~default:Const.legacy;
        decided = Option.is_some arg_const && Option.is_some ret_const;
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
  Arrow_mode.Comonadic.Const.le (lower_bound fun_mode) ret
  && Arrow_mode.Comonadic.Const.le (lower_bound arrow.arg_mode) ret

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
  | Some
      (Any _ | Base _ | Product _ | Univar _ | Genvar _ | Addressable _ | Box _)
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

let eta_of_type env ty ~use =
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
    let modes_are_checked =
      match use with
      | Typed_expression -> true
      | Erased_type_only -> List.for_all (fun arrow -> arrow.decided) arrows
    in
    let accepts_legacy_arguments =
      List.for_all (fun arrow -> Const.le Const.legacy arrow.arg_mode) arrows
    in
    let result = List.fold_left (fun _ arrow -> arrow.ty_ret) ty arrows in
    let all_values =
      is_value env result
      && List.for_all
           (fun arrow -> is_value env (Btype.tpoly_get_mono arrow.ty_arg))
           arrows
    in
    if modes_are_checked && accepts_legacy_arguments && all_values
    then
      let erased_type =
        List.fold_right
          (fun arrow ty_ret ->
            Btype.newgenty
              (Tarrow
                 ( (arrow.label, Arrow_mode.legacy, Arrow_mode.legacy),
                   arrow.ty_arg,
                   ty_ret,
                   commu_ok )))
          arrows result
      in
      Some { labels = List.map (fun arrow -> arrow.label) arrows; erased_type }
    else None

let eta env (vd : value_description) ~use =
  match vd.val_kind with
  | (Val_reg _ | Val_prim _) when Lpoly.is_determined_empty vd.val_lpoly ->
    eta_of_type env vd.val_type ~use
  | Val_reg _ | Val_prim _ | Val_mut _ | Val_ivar _ | Val_self _ | Val_anc _ ->
    None
