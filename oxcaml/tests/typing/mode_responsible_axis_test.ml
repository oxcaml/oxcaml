(* Ported from Leo White (AI)'s coverage tests, with the internals of [Mode]
   that they need exposed in [Mode.For_testing]. *)

(* The axis of its input that [For_hint.find_responsible_axis_all] (resp.
   [_proj], for an axis of the output) says is responsible for the output of a
   morphism determines it: changing the other axes of the input doesn't change
   the output (resp. that axis of the output). When no axis is responsible, the
   output doesn't depend on the input at all.

   The morphisms are the generated ones (as in [check_composition_jobs]) and a
   sample of their compositions. Each law prints "holds", or its first
   counterexamples. *)

open Mode.For_testing.Lattices_mono
open For_hint

let str pp x = Format_doc.asprintf "%a" pp x

let sample n l =
  let k = Int.max 1 (List.length l / n) in
  List.filteri (fun i _ -> i mod k = 0) l

let failures = Hashtbl.create 16

let law name ok describe =
  if not ok
  then
    let l = try Hashtbl.find failures name with Not_found -> [] in
    Hashtbl.replace failures name (describe () :: l)

let laws =
  [ "no axis responsible: the output is constant";
    "an axis responsible: the output only depends on it";
    "no axis responsible for an output axis: it is constant";
    "an axis responsible for an output axis: it only depends on it" ]

(* Inputs that differ from [x] on one axis other than [keep] (if any). *)
let variations (type a) (src : a obj) (keep : a responsible_axis) (x : a) =
  List.concat_map
    (fun (Axis.From ax) ->
      let same =
        match keep with
        | Axis keep -> (
          match Axis.equal keep ax with
          | Misc.Is_eq -> true
          | Misc.Is_not_eq -> false)
        | None_responsible | All_responsible -> false
      in
      if same
      then []
      else
        List.map
          (fun v -> Axis.set ax v x)
          (get_elements ~full:true (proj_obj ax src)))
    (Axis.from src)

(* [same y y'] for all inputs [y] and [y'] that agree on [keep] (or all inputs,
   if [keep] is [None_responsible]). *)
let check (type a) ~law_none ~law_axis (src : a obj) (keep : a responsible_axis)
    ~name same =
  (* The bounds, and inputs that differ from them on one axis. *)
  let elts = [min src; max src] in
  match keep with
  | All_responsible -> ()
  | None_responsible ->
    let x0 = List.hd elts in
    List.iter
      (fun x -> law law_none (same x0 x) (fun () -> name ()))
      (elts @ List.concat_map (variations src keep) elts)
  | Axis _ ->
    List.iter
      (fun x ->
        List.iter
          (fun x' -> law law_axis (same x x') (fun () -> name ()))
          (variations src keep x))
      elts

let check_obj (type b) (dst : b obj) =
  let generated = morphs_to ~full:false dst in
  let composed =
    List.concat_map
      (fun (To f) ->
        let mid = src dst f in
        List.map
          (fun (To g) -> To (compose dst f g))
          (morphs_to ~full:false mid))
      generated
  in
  List.iter
    (fun (To f) ->
      let s = src dst f in
      let name () = str (print_morph dst) f in
      check ~law_none:"no axis responsible: the output is constant"
        ~law_axis:"an axis responsible: the output only depends on it" s
        (find_responsible_axis_all f) ~name (fun x y ->
          equal dst (apply dst f x) (apply dst f y));
      List.iter
        (fun (Axis.From ax) ->
          let ax_obj = proj_obj ax dst in
          let name () = name () ^ " on " ^ str Axis.print ax in
          check
            ~law_none:"no axis responsible for an output axis: it is constant"
            ~law_axis:
              "an axis responsible for an output axis: it only depends on it"
            s (find_responsible_axis_proj f ax) ~name (fun x y ->
              equal ax_obj
                (Axis.proj ax (apply dst f x))
                (Axis.proj ax (apply dst f y))))
        (Axis.from dst))
    (generated @ sample 300 composed)

let () =
  List.iter (fun (Obj dst) -> check_obj dst) all_objs;
  List.iter
    (fun name ->
      match Hashtbl.find_opt failures name with
      | None -> Printf.printf "%s: holds\n" name
      | Some l ->
        Printf.printf "%s: FAILS (%d), e.g.\n" name (List.length l);
        List.iter (Printf.printf "  %s\n") (sample 5 (List.rev l)))
    laws
