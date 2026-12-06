(* Not from an existing test: written for the comparison, equality and printing
   of mode morphisms ([C.compare_morph], [C.equal_morph] and [C.print_morph] of
   [Mode.With_locality]), which the type checker only uses on the few morphisms
   it builds. The morphisms are those of modes built through [Mode]'s interface,
   and compositions of them with [C.compose]. *)

open Mode
module M = With_locality

type co = Co : string * ('a, M.Comonadic.Const.t, 'l * 'r) M.C.morph -> co

type mo = Mo : string * ('a, M.Monadic.Const.t, 'l * 'r) M.C.morph -> mo

let co_of : type l r. string -> (l * r) M.Comonadic.t -> co list -> co list =
 fun name m acc ->
  match M.get_comonadic_desc m with
  | Amodevar (Amorphvar (_, f)) -> Co (name, f) :: acc
  | Amodejoin (_, l) ->
    List.mapi
      (fun i (M.Desc.Amorphvar (_, f)) -> Co (name ^ string_of_int i, f))
      l
    @ acc
  | Amodemeet (_, l) ->
    List.mapi
      (fun i (M.Desc.Amorphvar (_, f)) -> Co (name ^ string_of_int i, f))
      l
    @ acc
  | Amode _ -> acc

let mo_of : type l r. string -> (l * r) M.Monadic.t -> mo list -> mo list =
 fun name m acc ->
  match M.get_monadic_desc m with
  | Amodevar (Amorphvar (_, f)) -> Mo (name, f) :: acc
  | Amodejoin (_, l) ->
    List.mapi
      (fun i (M.Desc.Amorphvar (_, f)) -> Mo (name ^ string_of_int i, f))
      l
    @ acc
  | Amodemeet (_, l) ->
    List.mapi
      (fun i (M.Desc.Amorphvar (_, f)) -> Mo (name ^ string_of_int i, f))
      l
    @ acc
  | Amode _ -> acc

let cos () =
  let v () = M.newvar 0 in
  let acc = [Co ("id", M.C.id)] in
  let acc =
    List.fold_left
      (fun acc (n, c) -> Co (n, M.meet_const_morph c) :: acc)
      acc
      [ "meet max", M.Comonadic.Const.max;
        "meet min", M.Comonadic.Const.min;
        "meet legacy", M.Comonadic.Const.legacy;
        "meet portable", { M.Comonadic.Const.max with portability = Portable }
      ]
  in
  let acc =
    co_of "m2c max"
      (M.monadic_to_comonadic_max (M.Monadic.disallow_right (v ()).monadic))
      acc
  in
  let acc =
    co_of "meet_const" (M.meet_const M.Comonadic.Const.legacy (v ())).comonadic
      acc
  in
  let acc =
    co_of "min_with portability"
      (M.min_with_comonadic Portability (Portability.newvar 0)).comonadic acc
  in
  let acc =
    co_of "min_with areality"
      (M.min_with_comonadic Areality (Locality.newvar 0)).comonadic acc
  in
  let acc =
    co_of "min_with yielding"
      (M.min_with_comonadic Yielding (Yielding.newvar 0)).comonadic acc
  in
  let acc =
    co_of "min_with statefulness"
      (M.min_with_comonadic Statefulness (Statefulness.newvar 0)).comonadic acc
  in
  let acc =
    co_of "min_with forkable"
      (M.min_with_comonadic Forkable (Forkable.newvar 0)).comonadic acc
  in
  let acc =
    co_of "min_with linearity"
      (M.min_with_comonadic Linearity (Linearity.newvar 0)).comonadic acc
  in
  let wr () = With_regionality.newvar 0 in
  let acc =
    co_of "r2l" (with_regionality_to_locality_r2l (wr ())).comonadic acc
  in
  let acc =
    co_of "r2g" (with_regionality_to_locality_r2g (wr ())).comonadic acc
  in
  let acc =
    co_of "r2l meet"
      (with_regionality_to_locality_r2l
         (With_regionality.meet_const With_regionality.Comonadic.Const.legacy
            (wr ())))
        .comonadic
      acc
  in
  let acc =
    co_of "r2g of l2r"
      (with_regionality_to_locality_r2g
         (with_locality_to_regionality_l2r (v ())))
        .comonadic acc
  in
  let acc =
    co_of "r2l of las"
      (with_regionality_to_locality_r2l (with_locality_as_regionality (v ())))
        .comonadic acc
  in
  let acc =
    co_of "partial_apply" (M.partial_apply (M.disallow_right (v ()))).comonadic
      acc
  in
  let acc =
    co_of "close_over"
      (M.close_over
         { monadic = (M.disallow_left (v ())).monadic;
           comonadic = (M.disallow_right (v ())).comonadic
         })
        .comonadic
      acc
  in
  (* Per-axis modes projected from a mode, and modes with an axis set to
     them. *)
  let proj_co ax name acc =
    co_of name
      (M.min_with_comonadic ax (M.Comonadic.proj ax (v ()).comonadic)).comonadic
      acc
  in
  let acc = proj_co Portability "proj portability" acc in
  let acc = proj_co Areality "proj areality" acc in
  let acc = proj_co Linearity "proj linearity" acc in
  let acc = proj_co Forkable "proj forkable" acc in
  let acc = proj_co Yielding "proj yielding" acc in
  let acc = proj_co Statefulness "proj statefulness" acc in
  let acc =
    co_of "proj of meet"
      (M.min_with_comonadic Portability
         (M.Comonadic.proj Portability
            (M.meet_const M.Comonadic.Const.legacy (v ())).comonadic))
        .comonadic
      acc
  in
  acc

let mos () =
  let v () = M.newvar 0 in
  let acc = [Mo ("id", M.C.id)] in
  let acc =
    List.fold_left
      (fun acc (n, c) -> Mo (n, M.meet_const_morph c) :: acc)
      acc
      [ "meet max", M.Monadic.Const.max;
        "meet min", M.Monadic.Const.min;
        "meet contended", { M.Monadic.Const.min with contention = Contended } ]
  in
  let wr () = With_regionality.newvar 0 in
  let acc =
    mo_of "r2l" (with_regionality_to_locality_r2l (wr ())).monadic acc
  in
  let acc =
    mo_of "c2m of r2l"
      (M.comonadic_to_monadic_min
         (with_regionality_to_locality_r2l (wr ())).comonadic)
      acc
  in
  let acc =
    mo_of "c2m of r2g"
      (M.comonadic_to_monadic_min
         (with_regionality_to_locality_r2g (wr ())).comonadic)
      acc
  in
  let acc = mo_of "c2m min" (M.comonadic_to_monadic_min (v ()).comonadic) acc in
  let acc =
    mo_of "join_const" (M.join_const M.Monadic.Const.legacy (v ())).monadic acc
  in
  let acc =
    mo_of "max_with contention"
      (M.max_with_monadic Contention (Contention.newvar 0)).monadic acc
  in
  let acc =
    mo_of "max_with uniqueness"
      (M.max_with_monadic Uniqueness (Uniqueness.newvar 0)).monadic acc
  in
  let acc =
    mo_of "max_with visibility"
      (M.max_with_monadic Visibility (Visibility.newvar 0)).monadic acc
  in
  let acc =
    mo_of "max_with staticity"
      (M.max_with_monadic Staticity (Staticity.newvar 0)).monadic acc
  in
  let proj_mo ax name acc =
    mo_of name
      (M.max_with_monadic ax (M.Monadic.proj ax (v ()).monadic)).monadic acc
  in
  let acc = proj_mo Contention "proj contention" acc in
  let acc = proj_mo Uniqueness "proj uniqueness" acc in
  let acc = proj_mo Visibility "proj visibility" acc in
  let acc = proj_mo Staticity "proj staticity" acc in
  let acc =
    mo_of "proj of join"
      (M.max_with_monadic Contention
         (M.Monadic.proj Contention
            (M.join_const M.Monadic.Const.legacy (v ())).monadic))
        .monadic
      acc
  in
  acc

type col =
  | Col :
      string * ('a, M.Comonadic.Const.t, allowed * disallowed) M.C.morph
      -> col

let col_of : type r.
    string -> (allowed * r) M.Comonadic.t -> col list -> col list =
 fun name m acc ->
  match M.get_comonadic_desc m with
  | Amodevar (Amorphvar (_, f)) -> Col (name, M.C.disallow_right f) :: acc
  | Amodejoin (_, l) ->
    List.mapi
      (fun i (M.Desc.Amorphvar (_, f)) ->
        Col (name ^ string_of_int i, M.C.disallow_right f))
      l
    @ acc
  | Amode _ -> acc

let cols () =
  let v () = M.disallow_right (M.newvar 0) in
  let wr () = With_regionality.disallow_right (With_regionality.newvar 0) in
  let acc = [Col ("id", M.C.id)] in
  let acc =
    List.fold_left
      (fun acc (n, c) -> Col (n, M.meet_const_morph c) :: acc)
      acc
      [ "meet legacy", M.Comonadic.Const.legacy;
        "meet portable", { M.Comonadic.Const.max with portability = Portable };
        "meet min", M.Comonadic.Const.min ]
  in
  let acc =
    col_of "meet_const" (M.meet_const M.Comonadic.Const.legacy (v ())).comonadic
      acc
  in
  let acc =
    col_of "r2l" (with_regionality_to_locality_r2l (wr ())).comonadic acc
  in
  let acc =
    col_of "r2l of l2r"
      (with_regionality_to_locality_r2l
         (with_locality_to_regionality_l2r (v ())))
        .comonadic acc
  in
  let acc =
    col_of "r2l of las"
      (with_regionality_to_locality_r2l (with_locality_as_regionality (v ())))
        .comonadic acc
  in
  let acc =
    col_of "min_with portability"
      (M.min_with_comonadic Portability
         (Portability.disallow_right (Portability.newvar 0)))
        .comonadic
      acc
  in
  let acc =
    col_of "min_with areality"
      (M.min_with_comonadic Areality
         (Locality.disallow_right (Locality.newvar 0)))
        .comonadic acc
  in
  let acc =
    col_of "close_over"
      (M.close_over
         { monadic = (M.disallow_left (M.newvar 0)).monadic;
           comonadic = (M.disallow_right (M.newvar 0)).comonadic
         })
        .comonadic
      acc
  in
  acc

let compose_cols l =
  List.concat_map
    (fun (Col (n1, f)) ->
      match M.C.equal_obj (M.C.src M.obj_comonadic f) M.obj_comonadic with
      | Is_not_eq -> []
      | Is_eq ->
        List.map
          (fun (Col (n2, g)) ->
            Co (n1 ^ " . " ^ n2, M.C.compose M.obj_comonadic f g))
          l)
    l

(* Prints each morphism, then the signs of [compare_morph] between them as a
   matrix (row against column), and the pairs on which [equal_morph] and
   [compare_morph] disagree. *)
let report kind names print compare equal =
  let n = Array.length names in
  Array.iteri
    (fun i name -> Printf.printf "%s %d %s: %s\n" kind i name (print i))
    names;
  for i = 0 to n - 1 do
    Printf.printf "%s %2d " kind i;
    for j = 0 to n - 1 do
      let c = compare i j in
      print_char (if c < 0 then '<' else if c > 0 then '>' else '=');
      if c = 0 <> equal i j then Printf.printf "(disagree)"
    done;
    print_newline ()
  done

let () =
  let cos = Array.of_list (cos () @ compose_cols (cols ())) in
  let mos = Array.of_list (mos ()) in
  report "co"
    (Array.map (fun (Co (n, _)) -> n) cos)
    (fun i ->
      let (Co (_, f)) = cos.(i) in
      Format_doc.asprintf "%a" (M.C.print_morph M.obj_comonadic) f)
    (fun i j ->
      let (Co (_, f)) = cos.(i) in
      let (Co (_, g)) = cos.(j) in
      M.C.compare_morph M.obj_comonadic f g)
    (fun i j ->
      let (Co (_, f)) = cos.(i) in
      let (Co (_, g)) = cos.(j) in
      match M.C.equal_morph M.obj_comonadic f g with
      | Is_eq -> true
      | Is_not_eq -> false);
  report "mo"
    (Array.map (fun (Mo (n, _)) -> n) mos)
    (fun i ->
      let (Mo (_, f)) = mos.(i) in
      Format_doc.asprintf "%a" (M.C.print_morph M.obj_monadic) f)
    (fun i j ->
      let (Mo (_, f)) = mos.(i) in
      let (Mo (_, g)) = mos.(j) in
      M.C.compare_morph M.obj_monadic f g)
    (fun i j ->
      let (Mo (_, f)) = mos.(i) in
      let (Mo (_, g)) = mos.(j) in
      match M.C.equal_morph M.obj_monadic f g with
      | Is_eq -> true
      | Is_not_eq -> false)
