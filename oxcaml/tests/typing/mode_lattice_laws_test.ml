(* Ported from Leo White (AI)'s coverage tests, with the internals of [Mode]
   that they need exposed in [Mode.For_testing]. *)

(* The objects underlying the modes are Heyting algebras: [le] is a partial
   order, [min] and [max] are its bounds, [join] and [meet] are least upper and
   greatest lower bounds, and [imply c] is right adjoint to [meet c]. Checked on
   all the elements of each object (on pairs and triples of a spanning subset
   for the large products). The morphisms between them are monotone: checked on
   a spanning subset, for the generated morphisms (all of them into the single
   axes, a spanning set into the products). Each law prints "holds", or its
   first counterexamples. *)

open Mode.For_testing.Lattices_mono

let str pp x = Format_doc.asprintf "%a" pp x

let failures = Hashtbl.create 16

let law name ok describe =
  if not ok
  then
    let l = try Hashtbl.find failures name with Not_found -> [] in
    Hashtbl.replace failures name (describe () :: l)

let laws =
  [ "le is reflexive";
    "le is antisymmetric";
    "le is transitive";
    "min and max are the least and greatest elements";
    "join is the least upper bound";
    "meet is the greatest lower bound";
    "imply is right adjoint to meet";
    "morphisms are monotone" ]

let check_obj (type a) (obj : a obj) =
  let all = get_elements ~full:true obj in
  let some = get_elements ~full:false obj in
  let some = if List.length all <= 8 then all else some in
  let pr x = str (print obj) x in
  let le = le obj in
  List.iter
    (fun a ->
      law "le is reflexive" (le a a) (fun () -> pr a);
      law "min and max are the least and greatest elements"
        (le (min obj) a && le a (max obj))
        (fun () -> pr a))
    all;
  List.iter
    (fun a ->
      List.iter
        (fun b ->
          let name () = pr a ^ ", " ^ pr b in
          law "le is antisymmetric"
            ((not (le a b && le b a)) || equal obj a b)
            name;
          let j = join obj a b and m = meet obj a b in
          law "join is the least upper bound" (le a j && le b j) name;
          law "meet is the greatest lower bound" (le m a && le m b) name;
          List.iter
            (fun c ->
              let name () = name () ^ ", " ^ pr c in
              law "le is transitive" ((not (le a b && le b c)) || le a c) name;
              law "join is the least upper bound"
                ((not (le a c && le b c)) || le j c)
                name;
              law "meet is the greatest lower bound"
                ((not (le c a && le c b)) || le c m)
                name;
              law "imply is right adjoint to meet"
                (le (meet obj c a) b = le a (imply obj c b))
                name)
            some)
        some)
    some

(* The products have many more morphisms into them: check a spanning set of
   them. *)
let is_product dst = List.length (get_elements ~full:true dst) > 8

let check_morphs (type b) (dst : b obj) =
  List.iter
    (fun (To f) ->
      let s = src dst f in
      let elts = get_elements ~full:false s in
      List.iter
        (fun a ->
          List.iter
            (fun b ->
              law "morphisms are monotone"
                ((not (le s a b)) || le dst (apply dst f a) (apply dst f b))
                (fun () -> Format_doc.asprintf "%a" (print_morph dst) f))
            elts)
        elts)
    (morphs_to ~full:(not (is_product dst)) dst)

let () =
  List.iter (fun (Obj obj) -> check_obj obj) all_objs;
  List.iter (fun (Obj obj) -> check_morphs obj) all_objs;
  List.iter
    (fun name ->
      match Hashtbl.find_opt failures name with
      | None -> Printf.printf "%s: holds\n" name
      | Some l ->
        Printf.printf "%s: FAILS (%d), e.g.\n" name (List.length l);
        List.iteri
          (fun i s -> if i < 5 then Printf.printf "  %s\n" s)
          (List.rev l))
    laws
