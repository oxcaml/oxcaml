(* Ported from Leo White (AI)'s coverage tests, with the internals of [Mode]
   that they need exposed in [Mode.For_testing]. *)

(* [compare_morph] is a total order on the morphisms into an object, whose
   equivalence is [equal_morph], and morphisms it equates are equal as
   functions. Morphisms that [print_morph] prints the same are equal as
   functions (it doesn't tell apart all the morphisms [compare_morph] does).

   The morphisms are the generated ones (as in [check_composition_jobs]) and a
   sample of their compositions, which include the shapes that only composition
   builds (e.g. constants and unsimplified compositions). Each law prints
   "holds", or its first counterexamples. *)

open Mode.For_testing.Lattices_mono

let str pp x = Format_doc.asprintf "%a" pp x

let is_eq : type a b. (a, b) Misc.is_eq -> bool = function
  | Misc.Is_eq -> true
  | Misc.Is_not_eq -> false

(* Every [k]th element, keeping at most about [n]. *)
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
  [ "compare_morph is reflexive";
    "compare_morph is antisymmetric";
    "compare_morph is transitive";
    "compare_morph is 0 exactly on equal_morph";
    "equal morphisms are equal functions";
    "morphisms printed the same are equal functions";
    "compare_obj is antisymmetric, and 0 exactly on equal_obj";
    "print_obj tells apart unequal objects";
    "compare_total is antisymmetric, and 0 exactly on equal" ]

let check_obj (type b) (dst : b obj) =
  let name f = str (print_morph dst) f in
  let cmp (To f) (To g) = compare_morph dst f g in
  let generated = morphs_to ~full:false dst in
  let composed =
    sample 300
    @@ List.concat_map
         (fun (To f) ->
           let mid = src dst f in
           List.map
             (fun (To g) -> To (compose dst f g))
             (morphs_to ~full:false mid))
         generated
  in
  let all = generated @ composed in
  let sorted = List.stable_sort cmp all in
  (* Consecutive morphisms in the sorted list: the ones compare_morph equates
     are equal functions, and the others are strictly ordered both ways. *)
  let names = Hashtbl.create 1024 in
  let rec consecutive dups = function
    | (To f as a) :: (To g :: _ as rest) ->
      let c = cmp a (To g) and c' = compare_morph dst g f in
      if c = 0 && dups >= 2
      then ()
      else if c = 0
      then (
        law "compare_morph is 0 exactly on equal_morph"
          (c' = 0 && is_eq (equal_morph dst f g))
          (fun () -> name f ^ " vs " ^ name g);
        let sf = src dst f in
        match equal_obj sf (src dst g) with
        | Misc.Is_not_eq ->
          law "equal morphisms are equal functions" false (fun () ->
              name f ^ " vs " ^ name g ^ ": sources differ")
        | Misc.Is_eq ->
          List.iter
            (fun x ->
              law "equal morphisms are equal functions"
                (equal dst (apply dst f x) (apply dst g x))
                (fun () -> name f ^ " vs " ^ name g ^ " on " ^ str (print sf) x))
            (get_elements ~full:false sf))
      else (
        law "compare_morph is antisymmetric"
          (c < 0 && c' > 0)
          (fun () -> name f ^ " vs " ^ name g);
        law "compare_morph is 0 exactly on equal_morph"
          (not (is_eq (equal_morph dst f g)))
          (fun () -> name f ^ " vs " ^ name g);
        let sf = src dst f in
        let key = str print_obj sf, name f in
        match Hashtbl.find_opt names key with
        | None -> Hashtbl.replace names key (To f)
        | Some (To f') -> (
          match equal_obj sf (src dst f') with
          | Misc.Is_not_eq -> ()
          | Misc.Is_eq ->
            List.iter
              (fun x ->
                law "morphisms printed the same are equal functions"
                  (equal dst (apply dst f x) (apply dst f' x))
                  (fun () -> name f ^ " on " ^ str (print sf) x))
              (get_elements ~full:false sf)));
      consecutive (if c = 0 then dups + 1 else 0) rest
    | [_] | [] -> ()
  in
  consecutive 0 sorted;
  (* All pairs of generated morphisms. *)
  List.iter
    (fun (To f as a) ->
      List.iter
        (fun (To g as b) ->
          law "compare_morph is 0 exactly on equal_morph"
            (cmp a b = 0 = is_eq (equal_morph dst f g))
            (fun () -> name f ^ " vs " ^ name g))
        generated)
    generated;
  (* A sample of pairs and triples. *)
  let some = sample 40 sorted in
  List.iter
    (fun (To f as a) ->
      law "compare_morph is reflexive"
        (compare_morph dst f f = 0 && is_eq (equal_morph dst f f))
        (fun () -> name f);
      List.iter
        (fun (To g as b) ->
          let c = cmp a b in
          law "compare_morph is antisymmetric"
            (Int.compare c 0 = -Int.compare (cmp b a) 0)
            (fun () -> name f ^ " vs " ^ name g);
          law "compare_morph is 0 exactly on equal_morph"
            (c = 0 = is_eq (equal_morph dst f g))
            (fun () -> name f ^ " vs " ^ name g);
          List.iter
            (fun (To h as c3) ->
              law "compare_morph is transitive"
                ((not (cmp a b <= 0 && cmp b c3 <= 0)) || cmp a c3 <= 0)
                (fun () -> name f ^ ", " ^ name g ^ ", " ^ name h))
            (sample 8 some))
        some)
    some;
  let elts = get_elements ~full:false dst in
  List.iter
    (fun x ->
      List.iter
        (fun y ->
          let c = compare_total dst x y in
          law "compare_total is antisymmetric, and 0 exactly on equal"
            (Int.compare c 0 = -Int.compare (compare_total dst y x) 0
            && c = 0 = equal dst x y)
            (fun () -> str (print dst) x ^ " vs " ^ str (print dst) y))
        elts)
    elts

let () =
  List.iter (fun (Obj dst) -> check_obj dst) all_objs;
  List.iter
    (fun (Obj a) ->
      List.iter
        (fun (Obj b) ->
          let c = compare_obj a b in
          let name = str print_obj a ^ " vs " ^ str print_obj b in
          law "compare_obj is antisymmetric, and 0 exactly on equal_obj"
            (Int.compare c 0 = -Int.compare (compare_obj b a) 0
            && c = 0 = is_eq (equal_obj a b))
            (fun () -> name);
          law "print_obj tells apart unequal objects"
            (c = 0 || str print_obj a <> str print_obj b)
            (fun () -> name))
        all_objs)
    all_objs;
  List.iter
    (fun name ->
      match Hashtbl.find_opt failures name with
      | None -> Printf.printf "%s: holds\n" name
      | Some l ->
        Printf.printf "%s: FAILS (%d), e.g.\n" name (List.length l);
        List.iter (Printf.printf "  %s\n") (sample 5 (List.rev l)))
    laws
