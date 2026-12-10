(* Checks [Scannable.Class] over all 16 classes: the subsets of the four sets of
   words that a value may be in. *)

module C = Scannable.Class

type flags =
  { tagged_int : bool;
    null : bool;
    ooh_block : bool;
    heap_block : bool
  }

let bools = [false; true]

let create { tagged_int; null; ooh_block; heap_block } =
  C.create ~may_be_tagged_int:tagged_int ~may_be_null:null
    ~may_be_ooh_block:ooh_block ~may_be_heap_block:heap_block

let flags t =
  { tagged_int = C.may_be_tagged_int t;
    null = C.may_be_null t;
    ooh_block = C.may_be_ooh_block t;
    heap_block = C.may_be_heap_block t
  }

let map2 f x y =
  { tagged_int = f x.tagged_int y.tagged_int;
    null = f x.null y.null;
    ooh_block = f x.ooh_block y.ooh_block;
    heap_block = f x.heap_block y.heap_block
  }

let for_all f { tagged_int; null; ooh_block; heap_block } =
  f tagged_int && f null && f ooh_block && f heap_block

let implies x y = (not x) || y

let all = C.all

let to_string t = Format.asprintf "%a" C.print t

let check property ts holds =
  if not holds
  then
    failwith
      (Printf.sprintf "%s does not hold of %s" property
         (String.concat ", " (List.map to_string ts)))

let () =
  assert (List.length all = 16);
  (* The 16 classes are distinct subsets, so they are all the subsets. *)
  assert (List.length (List.sort_uniq compare (List.map flags all)) = 16);
  check "bottom is the class with no flag" [C.bottom]
    (C.equal C.bottom
       (C.create ~may_be_tagged_int:false ~may_be_null:false
          ~may_be_ooh_block:false ~may_be_heap_block:false));
  List.iter
    (fun t ->
      let x = flags t in
      check "[create] returns the class with the given flags" [t]
        (C.equal (create x) t);
      check "is_tagged_int" [t]
        (C.is_tagged_int t
        = ((not x.null) && (not x.ooh_block) && not x.heap_block));
      check "is_gc_ignorable" [t] (C.is_gc_ignorable t = not x.heap_block))
    all

let () =
  List.iter
    (fun a ->
      check "lub is idempotent" [a] (C.equal (C.lub a a) a);
      check "glb is idempotent" [a] (C.equal (C.glb a a) a);
      check "le is reflexive" [a] (C.le a a);
      List.iter
        (fun b ->
          let lub = C.lub a b in
          let glb = C.glb a b in
          check "lub is the union" [a; b]
            (flags lub = map2 ( || ) (flags a) (flags b));
          check "glb is the intersection" [a; b]
            (flags glb = map2 ( && ) (flags a) (flags b));
          check "le is inclusion" [a; b]
            (C.le a b = for_all Fun.id (map2 implies (flags a) (flags b)));
          check "lub is commutative" [a; b] (C.equal lub (C.lub b a));
          check "glb is commutative" [a; b] (C.equal glb (C.glb b a));
          check "lub absorbs glb" [a; b] (C.equal (C.lub a glb) a);
          check "glb absorbs lub" [a; b] (C.equal (C.glb a lub) a);
          check "le agrees with lub" [a; b] (C.le a b = C.equal lub b);
          check "le agrees with glb" [a; b] (C.le a b = C.equal glb a);
          check "lub is an upper bound" [a; b] (C.le a lub && C.le b lub);
          check "glb is a lower bound" [a; b] (C.le glb a && C.le glb b);
          check "le is antisymmetric" [a; b]
            (implies (C.le a b && C.le b a) (C.equal a b));
          check "equal distinguishes the subsets" [a; b]
            (C.equal a b = (flags a = flags b));
          check "compare agrees with equal" [a; b]
            (C.equal a b = (C.compare a b = 0));
          check "hash agrees with equal" [a; b]
            (implies (C.equal a b) (C.hash a = C.hash b));
          check "compare is antisymmetric" [a; b]
            (compare (C.compare a b) 0 = compare 0 (C.compare b a));
          check "print distinguishes the subsets" [a; b]
            (C.equal a b = String.equal (to_string a) (to_string b));
          check "is_tagged_int is downward closed" [a; b]
            (implies (C.le a b && C.is_tagged_int b) (C.is_tagged_int a));
          check "is_gc_ignorable is downward closed" [a; b]
            (implies (C.le a b && C.is_gc_ignorable b) (C.is_gc_ignorable a));
          List.iter
            (fun c ->
              check "lub is associative" [a; b; c]
                (C.equal (C.lub a (C.lub b c)) (C.lub lub c));
              check "glb is associative" [a; b; c]
                (C.equal (C.glb a (C.glb b c)) (C.glb glb c));
              check "glb distributes over lub" [a; b; c]
                (C.equal (C.glb a (C.lub b c)) (C.lub glb (C.glb a c)));
              check "lub distributes over glb" [a; b; c]
                (C.equal (C.lub a (C.glb b c)) (C.glb lub (C.lub a c)));
              check "le is transitive" [a; b; c]
                (implies (C.le a b && C.le b c) (C.le a c));
              check "lub is the least upper bound" [a; b; c]
                (implies (C.le a c && C.le b c) (C.le lub c));
              check "glb is the greatest lower bound" [a; b; c]
                (implies (C.le c a && C.le c b) (C.le c glb)))
            all)
        all)
    all

(* The names that [print] gives. The check that [print] distinguishes the
   subsets still passes if two names are swapped. *)

let () =
  let no_flags =
    { tagged_int = false; null = false; ooh_block = false; heap_block = false }
  in
  let all_flags =
    { tagged_int = true; null = true; ooh_block = true; heap_block = true }
  in
  let prints x name =
    let t = create x in
    check ("print gives " ^ name) [t] (String.equal (to_string t) name)
  in
  prints no_flags "bottom";
  prints { no_flags with tagged_int = true } "tagged_int";
  prints { no_flags with null = true } "null";
  prints { no_flags with ooh_block = true } "ooh_block";
  prints { no_flags with heap_block = true } "heap_block";
  prints all_flags "tagged_int|null|ooh_block|heap_block"

(* Values of [Scannable.t]. The integers are sorted lists and the shapes are
   incomparable atoms, or [None] if the shape is not known. *)

module S = Scannable

type shaped = (int list, char option) S.t

let all_shaped : shaped list =
  let all_tagged_ints : int list S.tagged_ints list =
    [ No_tagged_ints;
      Tagged_ints [0];
      Tagged_ints [1];
      Tagged_ints [0; 1];
      Any_tagged_int ]
  in
  let all_locations : S.Block_location.t list = [Ooh; Heap; Ooh_or_heap] in
  let all_blocks : char option S.blocks list =
    S.No_blocks
    :: List.concat_map
         (fun location ->
           List.map
             (fun shape -> S.Blocks { location; shape })
             [None; Some 'a'; Some 'b'])
         all_locations
  in
  List.concat_map
    (fun null ->
      List.concat_map
        (fun tagged_ints ->
          List.map
            (fun blocks : shaped -> { null; tagged_ints; blocks })
            all_blocks)
        all_tagged_ints)
    bools

let lub_ints ints1 ints2 = List.sort_uniq Int.compare (ints1 @ ints2)

let le_ints ints1 ints2 = List.for_all (fun i -> List.mem i ints2) ints1

let lub_shape shape1 shape2 =
  match shape1, shape2 with
  | Some shape1, Some shape2 when Char.equal shape1 shape2 -> Some shape1
  | (None | Some _), (None | Some _) -> None

let le_shape shape1 shape2 =
  match shape1, shape2 with
  | (None | Some _), None -> true
  | None, Some _ -> false
  | Some shape1, Some shape2 -> Char.equal shape1 shape2

let glb_ints ints1 ints2 =
  match List.filter (fun i -> List.mem i ints2) ints1 with
  | [] -> None
  | _ :: _ as ints -> Some ints

let glb_shape shape1 shape2 =
  match shape1, shape2 with
  | None, shape | shape, None -> Some shape
  | Some atom1, Some atom2 ->
    if Char.equal atom1 atom2 then Some shape1 else None

let lub = S.lub ~lub_ints ~lub_shape

let glb = S.glb ~glb_ints ~glb_shape

let le = S.le ~le_ints ~le_shape

let equal =
  S.equal ~equal_ints:(List.equal Int.equal)
    ~equal_shape:(Option.equal Char.equal)

let shaped_to_string ({ null; tagged_ints; blocks } : shaped) =
  let ints =
    match tagged_ints with
    | No_tagged_ints -> "no ints"
    | Tagged_ints ints ->
      "ints " ^ String.concat "," (List.map Int.to_string ints)
    | Any_tagged_int -> "any int"
  in
  let blocks =
    match blocks with
    | No_blocks -> "no blocks"
    | Blocks { location; shape } ->
      Printf.sprintf "%s blocks of shape %s"
        (match location with
        | Ooh -> "ooh"
        | Heap -> "heap"
        | Ooh_or_heap -> "ooh or heap")
        (match shape with None -> "unknown" | Some atom -> String.make 1 atom)
  in
  Printf.sprintf "{%s; %s; %s}" (if null then "null" else "no null") ints blocks

let check_shaped property ts holds =
  if not holds
  then
    failwith
      (Printf.sprintf "%s does not hold of %s" property
         (String.concat ", " (List.map shaped_to_string ts)))

(* What a record means, on records written by hand. *)

let () =
  let nothing : shaped =
    { null = false; tagged_ints = No_tagged_ints; blocks = No_blocks }
  in
  let no_flags =
    { tagged_int = false; null = false; ooh_block = false; heap_block = false }
  in
  let class_is property (t : shaped) flags =
    check_shaped property [t] (C.equal (S.to_class t) (create flags))
  in
  class_is "the record with nothing has the empty class" nothing no_flags;
  class_is "[null] is null"
    { nothing with null = true }
    { no_flags with null = true };
  class_is "[Any_tagged_int] is the tagged integers"
    { nothing with tagged_ints = Any_tagged_int }
    { no_flags with tagged_int = true };
  class_is "[Tagged_ints] is tagged integers"
    { nothing with tagged_ints = Tagged_ints [0] }
    { no_flags with tagged_int = true };
  class_is "[Ooh] is the blocks that the GC does not manage"
    { nothing with blocks = Blocks { location = Ooh; shape = None } }
    { no_flags with ooh_block = true };
  let heap_only : shaped =
    { nothing with blocks = Blocks { location = Heap; shape = None } }
  in
  class_is "[Heap] is the blocks that the GC manages" heap_only
    { no_flags with heap_block = true };
  check_shaped "the GC cannot ignore a [Heap] block" [heap_only]
    (not (C.is_gc_ignorable (S.to_class heap_only)));
  class_is "[Ooh_or_heap] is both sets of blocks"
    { nothing with blocks = Blocks { location = Ooh_or_heap; shape = None } }
    { no_flags with ooh_block = true; heap_block = true }

let () =
  assert (List.length all_shaped = 100);
  List.iter
    (fun c ->
      check "of_class has the class it was given" [c]
        (C.equal (S.to_class (S.of_class ~any_block:None c : shaped)) c))
    all;
  List.iter
    (fun a ->
      let cls_a = S.to_class a in
      check_shaped "le is reflexive" [a] (le a a);
      check_shaped "lub is idempotent" [a] (equal (lub a a) a);
      check_shaped "glb is idempotent" [a] (equal (glb a a) a);
      check_shaped "a class forgets the shape" [a]
        (le a (S.of_class ~any_block:None cls_a));
      check_shaped "map with the identity changes nothing" [a]
        (equal (S.map ~ints:Fun.id ~shape:Fun.id a) a);
      (let mapped : (int, string) S.t =
         S.map ~ints:List.length
           ~shape:(function None -> "" | Some atom -> String.make 1 atom)
           a
       in
       check_shaped "map keeps the class" [a]
         (C.equal (S.to_class mapped) cls_a);
       check_shaped "map applies its functions" [a]
         ((match a.S.tagged_ints, mapped.S.tagged_ints with
            | No_tagged_ints, No_tagged_ints | Any_tagged_int, Any_tagged_int ->
              true
            | Tagged_ints ints, Tagged_ints length -> List.length ints = length
            | (No_tagged_ints | Tagged_ints _ | Any_tagged_int), _ -> false)
         &&
         match a.S.blocks, mapped.S.blocks with
         | No_blocks, No_blocks -> true
         | Blocks { shape = None; _ }, Blocks { shape = ""; _ } -> true
         | Blocks { shape = Some atom; _ }, Blocks { shape; _ } ->
           String.equal shape (String.make 1 atom)
         | (No_blocks | Blocks _), _ -> false));
      List.iter
        (fun c ->
          let restricted = S.restrict a c in
          check_shaped "restrict takes the glb of the classes" [a]
            (C.equal (S.to_class restricted) (C.glb cls_a c));
          check_shaped "restrict returns a smaller value" [a] (le restricted a))
        all;
      List.iter
        (fun b ->
          let cls_b = S.to_class b in
          let join = lub a b in
          check_shaped "to_class commutes with lub" [a; b]
            (C.equal (S.to_class join) (C.lub cls_a cls_b));
          check_shaped "to_class is monotone" [a; b]
            (implies (le a b) (C.le cls_a cls_b));
          check_shaped "lub is commutative" [a; b] (equal join (lub b a));
          check_shaped "lub is an upper bound" [a; b] (le a join && le b join);
          check_shaped "le agrees with lub" [a; b] (le a b = equal join b);
          let meet = glb a b in
          check_shaped "to_class of a glb is below the glb of the classes" [a; b]
            (C.le (S.to_class meet) (C.glb cls_a cls_b));
          check_shaped "glb is commutative" [a; b] (equal meet (glb b a));
          check_shaped "glb is a lower bound" [a; b] (le meet a && le meet b);
          check_shaped "le agrees with glb" [a; b] (le a b = equal meet a);
          check_shaped "le is antisymmetric" [a; b]
            (implies (le a b && le b a) (equal a b));
          List.iter
            (fun c ->
              check_shaped "le is transitive" [a; b; c]
                (implies (le a b && le b c) (le a c));
              check_shaped "lub is the least upper bound" [a; b; c]
                (implies (le a c && le b c) (le join c));
              check_shaped "glb is the greatest lower bound" [a; b; c]
                (implies (le c a && le c b) (le c meet)))
            all_shaped)
        all_shaped)
    all_shaped

(* A class is a [Scannable.t] whose integers and shapes say nothing. *)

let () =
  let unit2 () () = () in
  let true2 () () = true in
  List.iter
    (fun a ->
      let shaped_a : (unit, unit) S.t = S.of_class ~any_block:() a in
      List.iter
        (fun b ->
          let shaped_b = S.of_class ~any_block:() b in
          check "lub of classes with unit shapes" [a; b]
            (C.equal
               (S.to_class
                  (S.lub ~lub_ints:unit2 ~lub_shape:unit2 shaped_a shaped_b))
               (C.lub a b));
          check "le of classes with unit shapes" [a; b]
            (S.le ~le_ints:true2 ~le_shape:true2 shaped_a shaped_b = C.le a b))
        all)
    all

(* Null and the tagged integers are different values. *)

let () =
  let null_only : shaped =
    { null = true; tagged_ints = No_tagged_ints; blocks = No_blocks }
  in
  let tagged_int_only : shaped =
    { null = false; tagged_ints = Any_tagged_int; blocks = No_blocks }
  in
  let nothing : shaped =
    { null = false; tagged_ints = No_tagged_ints; blocks = No_blocks }
  in
  check_shaped "null is not a tagged integer"
    [null_only; tagged_int_only]
    (not (le null_only tagged_int_only));
  check_shaped "a tagged integer is not null"
    [tagged_int_only; null_only]
    (not (le tagged_int_only null_only));
  check_shaped "the lub of null and the tagged integers has both"
    [null_only; tagged_int_only]
    (equal
       (lub null_only tagged_int_only)
       { null = true; tagged_ints = Any_tagged_int; blocks = No_blocks });
  check_shaped "nothing is both null and a tagged integer"
    [null_only; tagged_int_only]
    (equal (glb null_only tagged_int_only) nothing);
  check_shaped "disjoint sets of tagged integers meet at the bottom" []
    (equal
       (glb
          { nothing with tagged_ints = Tagged_ints [0] }
          { nothing with tagged_ints = Tagged_ints [1] })
       nothing)
