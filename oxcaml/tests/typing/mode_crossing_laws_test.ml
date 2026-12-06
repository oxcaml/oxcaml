(* Ported from Leo White (AI)'s tests that kill the mutants of mode.ml and
   jkind.ml. *)

(* Mode crossings of [Mode.Crossing] form a lattice axis by axis, and the
   crossings of all axes form the product lattice.

   On each axis: [le] is a partial order, [equal] is [le] both ways, [min] and
   [max] are its bounds, and [join] and [meet] are least upper and greatest
   lower bounds; checked on all the crossings of the axis.

   On the product: [set] changes the given axis and no other, and [le], [equal],
   [join] and [meet] (and [equal] of the monadic and comonadic fragments) are
   those of every axis; checked on all pairs of a spanning set of crossings:
   [min], [max], and each of them with a single axis set to each of its
   crossings.

   Each law prints "holds", or its first counterexamples. Then [create] is
   checked to set each axis from its own argument. *)

[@@@ocaml.warning "-18"]

open Mode
module X = Crossing

(* An axis with all its crossings. *)
type axis = A : string * 'a X.Axis.t * 'a list -> axis

let mo name ax values =
  A
    ( name,
      X.Axis.Monadic ax,
      List.map (fun c -> X.Monadic.Atom.Modality (Join_const c)) values )

let co name ax values =
  A
    ( name,
      X.Axis.Comonadic ax,
      List.map (fun c -> X.Comonadic.Atom.Modality (Meet_const c)) values )

let monadic_axes =
  [ mo "uniqueness" Uniqueness [Uniqueness.Const.Unique; Aliased];
    mo "contention" Contention
      [Contention.Const.Uncontended; Corrupted; Shared; Contended];
    mo "visibility" Visibility
      [Visibility.Const.Read_write; Read; Write; Immutable];
    mo "staticity" Staticity [Staticity.Static; Dynamic] ]

let comonadic_axes =
  [ co "regionality" Areality [Regionality.Const.Global; Regional; Local];
    co "linearity" Linearity [Linearity.Const.Many; Once];
    co "portability" Portability
      [Portability.Const.Portable; Shareable; Corruptible; Nonportable];
    co "forkable" Forkable [Forkable.Const.Forkable; Unforkable];
    co "yielding" Yielding [Yielding.Const.Unyielding; Yielding];
    co "statefulness" Statefulness
      [Statefulness.Const.Stateless; Writing; Reading; Stateful] ]

let axes = monadic_axes @ comonadic_axes

let failures = Hashtbl.create 16

let law name ok describe =
  if not ok
  then
    let l = try Hashtbl.find failures name with Not_found -> [] in
    Hashtbl.replace failures name (describe () :: l)

let axis_laws =
  [ "le is reflexive";
    "le is antisymmetric";
    "le is transitive";
    "equal is le both ways";
    "min and max are the least and greatest elements";
    "join is the least upper bound";
    "meet is the greatest lower bound" ]

let check_axis (A (name, ax, all)) =
  let le = X.Per_axis.le ax in
  let pr a = name ^ " " ^ Format_doc.asprintf "%a" (X.Per_axis.print ax) a in
  List.iter
    (fun a ->
      law "le is reflexive" (le a a) (fun () -> pr a);
      law "min and max are the least and greatest elements"
        (le (X.Per_axis.min ax) a && le a (X.Per_axis.max ax))
        (fun () -> pr a);
      List.iter
        (fun b ->
          let name () = pr a ^ ", " ^ pr b in
          law "le is antisymmetric"
            ((not (le a b && le b a)) || X.Per_axis.equal ax a b)
            name;
          law "equal is le both ways"
            (X.Per_axis.equal ax a b = (le a b && le b a))
            name;
          let j = X.Per_axis.join ax a b and m = X.Per_axis.meet ax a b in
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
                name)
            all)
        all)
    all

let spanning =
  X.min :: X.max
  :: List.concat_map
       (fun (A (_, ax, all)) ->
         List.concat_map (fun a -> [X.set ax a X.min; X.set ax a X.max]) all)
       axes

let on_every axes f = List.for_all f axes

let product_laws =
  [ "set changes the given axis to the given crossing, and no other";
    "le is le on every axis";
    "equal is equal on every axis";
    "join is join on every axis";
    "meet is meet on every axis";
    "Monadic.equal is equal on every monadic axis";
    "Comonadic.equal is equal on every comonadic axis" ]

let check_product t1 t2 =
  let name () =
    Format_doc.asprintf "@[<h>%a@] and @[<h>%a@]" X.print t1 X.print t2
  in
  law "le is le on every axis"
    (X.le t1 t2
    = on_every axes (fun (A (_, ax, _)) ->
        X.Per_axis.le ax (X.proj ax t1) (X.proj ax t2)))
    name;
  law "equal is equal on every axis"
    (X.equal t1 t2
    = on_every axes (fun (A (_, ax, _)) ->
        X.Per_axis.equal ax (X.proj ax t1) (X.proj ax t2)))
    name;
  let j = X.join t1 t2 and m = X.meet t1 t2 in
  law "join is join on every axis"
    (on_every axes (fun (A (_, ax, _)) ->
         X.Per_axis.equal ax (X.proj ax j)
           (X.Per_axis.join ax (X.proj ax t1) (X.proj ax t2))))
    name;
  law "meet is meet on every axis"
    (on_every axes (fun (A (_, ax, _)) ->
         X.Per_axis.equal ax (X.proj ax m)
           (X.Per_axis.meet ax (X.proj ax t1) (X.proj ax t2))))
    name;
  law "Monadic.equal is equal on every monadic axis"
    (X.Monadic.equal t1.monadic t2.monadic
    = on_every monadic_axes (fun (A (_, ax, _)) ->
        X.Per_axis.equal ax (X.proj ax t1) (X.proj ax t2)))
    name;
  law "Comonadic.equal is equal on every comonadic axis"
    (X.Comonadic.equal t1.comonadic t2.comonadic
    = on_every comonadic_axes (fun (A (_, ax, _)) ->
        X.Per_axis.equal ax (X.proj ax t1) (X.proj ax t2)))
    name

(* [t] is [base] with [ax] set to [a], as seen on axis [ax']. *)
let set_ok (type a b) (ax : a X.Axis.t) (a : a) ~base t (ax' : b X.Axis.t) =
  match X.Per_axis.equal_obj ax ax' with
  | Is_eq -> X.Per_axis.equal ax' (X.proj ax' t) a
  | Is_not_eq -> X.Per_axis.equal ax' (X.proj ax' t) (X.proj ax' base)

let check_set base (A (name, ax, all)) =
  List.iter
    (fun a ->
      let t = X.set ax a base in
      law "set changes the given axis to the given crossing, and no other"
        (on_every axes (fun (A (_, ax', _)) -> set_ok ax a ~base t ax'))
        (fun () ->
          Format_doc.asprintf "%s %a in @[<h>%a@]" name (X.Per_axis.print ax) a
            X.print base))
    all

let report laws =
  List.iter
    (fun name ->
      match Hashtbl.find_opt failures name with
      | None -> Printf.printf "%s: holds\n" name
      | Some l ->
        Printf.printf "%s: FAILS (%d), e.g.\n" name (List.length l);
        List.iteri
          (fun i s -> if i < 3 then Printf.printf "  %s\n" s)
          (List.rev l))
    laws

let () =
  print_endline "On each axis:";
  List.iter check_axis axes;
  report axis_laws;
  print_endline "On the product:";
  List.iter (fun base -> List.iter (check_set base) axes) [X.min; X.max];
  List.iter (fun t1 -> List.iter (check_product t1) spanning) spanning;
  report product_laws

(* [create] with a single argument [true] crosses fully on that axis and not at
   all on the others. *)
let () =
  print_endline "Axes crossed by create with a single argument true:";
  let crossed t =
    List.filter_map
      (fun (A (name, ax, _)) ->
        if X.Per_axis.equal ax (X.proj ax t) (X.Per_axis.max ax)
        then None
        else if X.Per_axis.equal ax (X.proj ax t) (X.Per_axis.min ax)
        then Some name
        else Some (name ^ " (partly)"))
      axes
    |> String.concat " "
  in
  let only arg =
    X.create ~regionality:(arg = "regionality") ~linearity:(arg = "linearity")
      ~uniqueness:(arg = "uniqueness") ~portability:(arg = "portability")
      ~contention:(arg = "contention") ~forkable:(arg = "forkable")
      ~yielding:(arg = "yielding") ~statefulness:(arg = "statefulness")
      ~visibility:(arg = "visibility") ~staticity:(arg = "staticity")
  in
  List.iter
    (fun arg -> Printf.printf "  ~%s: %s\n" arg (crossed (only arg)))
    [ "regionality";
      "linearity";
      "uniqueness";
      "portability";
      "contention";
      "forkable";
      "yielding";
      "statefulness";
      "visibility";
      "staticity" ]
