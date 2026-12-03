(* TEST
 flags += "-extension-universe alpha";
 flags += " -principal";
 oxpect;
*)

(* From testsuite/tests/typing-unique/rbtree.ml (expect test), with -principal,
   as the expect tool also runs it: the items of it that reach code that no
   other test in stage 1 reaches, converted to oxpect. *)

(* CR uniqueness: To run this test replace 'expect' above by 'native'
   and delete the expect block. *)

type color = Red | Black

type ('k, 'v) tree =
  | Node of { color : color;
              left : ('k, 'v) tree;
              key : 'k @@ aliased many;
              value : 'v @@ aliased many;
              right : ('k, 'v) tree }
  | Leaf

let rec fold f b t =
  match t with
  | Node { left; key; value; right } ->
      fold f (f key value (fold f b left)) right
  | Leaf -> b

let work ~insert ~fold ~empty =
  let rec loop n t =
    if n <= 0 then t
    else loop (n - 1) (insert n (n mod 10 = 0) t)
  in
  let tree = loop 42000 empty in
  fold (fun _ v acc -> if v then acc + 1 else acc) 0 tree

(*************************************************************************
  Okasaki-style red-black trees
 *************************************************************************)

module Make_Okasaki(Ord : Map.OrderedType) = struct
  type 'a t = (Ord.t, 'a) tree

  let fold = fold

  (* t is black and its left child is red *)
  let balance_left t =
    match t with
    | Node t ->
        begin match t.left with
        | Node ({ left = Node ({ color = Red } as ll) } as l) ->
            Node { l with color = Red;
                          left = Node { ll with color = Black };
                          right = Node { t with color = Black; left = l.right } }
        | Node ({ right = Node ({ color = Red } as lr) } as l) ->
            Node { lr with color = Red;
                          left = Node { l with color = Black; right = lr.left };
                          right = Node { t with color = Black; left = lr.right } }
        | Node l ->
            Node { t with color = Black; left = Node { l with color = Red } }
        | Leaf -> assert false
        end
    | Leaf -> assert false

  (* t is black and its right child is red *)
  let balance_right t =
    match t with
    | Node t ->
        begin match t.right with
        | Node ({ right = Node ({ color = Red } as rr) } as r) ->
            Node { r with color = Red;
                          left = Node { t with color = Black; right = r.left };
                          right = Node { rr with color = Black } }
        | Node ({ left = Node ({ color = Red } as rl) } as r) ->
            Node { rl with color = Red;
                          left = Node { t with color = Black; right = rl.left };
                          right = Node { r with color = Black; left = rl.right } }
        | Node r ->
            Node { t with color = Black; right = Node { r with color = Red } }
        | Leaf -> assert false
        end
    | Leaf -> assert false

  let[@tail_mod_cons] rec ins k v t =
    match t with
    | Leaf -> Node { color = Red; left = Leaf; key = k; value = v; right = Leaf }
    | Node t ->
        match Ord.compare k t.key with
        | c when c < 0 -> begin
            match t.left with
            | Node { color = Red } ->
                balance_left (Node { t with left = ins k v t.left }) [@nontail]
            | _ -> Node { t with left = ins k v t.left } end
        | c when c > 0 -> begin
            match t.right with
            | Node { color = Red } ->
                balance_right (Node { t with right = ins k v t.right }) [@nontail]
            | _ -> Node { t with right = ins k v t.right } end
        | _ (* k == t.key *) -> Node { t with value = v }

  let set_black t =
    match t with
    | Node { color = Black } -> t
    | Node t -> Node { t with color = Black }
    | Leaf -> Leaf

  let insert k v t = set_black (ins k v t)
end

(*************************************************************************
   Okasaki-style red-black trees with uniqueness
 *************************************************************************)

module Make_Unique_Okasaki(Ord : Map.OrderedType) = struct
  type 'a t = (Ord.t, 'a) tree

  let fold = fold

  let set_color c t =
    match t with
    | Node _ -> overwrite_ t with Node { color = c }
                                | Leaf -> assert false

let set_black = set_color Black
let set_red = set_color Red

  (* t is black and its left child is red *)
  let balance_left t =
    match t with
    | Node { left = l } ->
        begin match l with
        | Node { left = Node { color = Red } as ll; right = lr } ->
            overwrite_ l with
              Node { color = Red;
                     left  = overwrite_ ll with Node { color = Black };
                     right = overwrite_ t  with Node { color = Black; left = lr } }
        | Node { right = Node { color = Red; left = lrl; right = lrr } as lr } ->
            overwrite_ lr with
              Node { color = Red;
                     left  = overwrite_ l with Node { color = Black; right = lrl };
                     right = overwrite_ t with Node { color = Black; left = lrr } }
        | Node _ -> overwrite_ t with Node { color = Black; left = set_red l }
        | Leaf -> assert false
        end
    | Leaf -> assert false

  (* t is black and its right child is red *)
  let balance_right t =
    match t with
    | Node { right = r } ->
        begin match r with
        | Node { right = Node { color = Red } as rr; left = rl } ->
            overwrite_ r with
              Node { color = Red;
                     left  = overwrite_ t  with Node { color = Black; right = rl };
                     right = overwrite_ rr with Node { color = Black } }
        | Node { left = Node { color = Red; left = rll; right = rlr } as rl } as r ->
            overwrite_ rl with
              Node { color = Red;
                     left  = overwrite_ t with Node { color = Black; right = rll };
                     right = overwrite_ r with Node { color = Black; left = rlr } }
        | Node _ -> overwrite_ t with Node { color = Black; right = set_red r }
        | Leaf -> assert false
        end
    | Leaf -> assert false

  let[@tail_mod_cons] rec ins k v t =
    match t with
    | Leaf -> Node { color = Red; left = Leaf; key = k; value = v; right = Leaf }
    | Node { key; left; right } ->
        match Ord.compare k key with
        | c when c < 0 -> begin
            match left with
            | Node { color = Red } ->
                balance_left (overwrite_ t with Node { left = ins k v left }) [@nontail]
            | _ -> overwrite_ t with Node { left = ins k v left } end
        | c when c > 0 -> begin
            match right with
            | Node { color = Red } ->
                balance_right (overwrite_ t with Node { right = ins k v right }) [@nontail]
            | _ -> overwrite_ t with Node { right = ins k v right } end
        | _ (* k == key *) -> overwrite_ t with Node { value = v }

  let insert k v t = set_black (ins k v t)
end
[%%expect.error {|
File "_", lines 1-71, characters 0-3:
Error: The type of this module,
       functor (Ord : Map.OrderedType) ->
         sig
           type 'a t = (Ord.t, 'a) tree
           val fold : ('a -> 'b -> 'c -> 'c) -> 'c -> ('a, 'b) tree -> 'c @@
             stateless
           val set_color : color -> ('a, 'b) tree @ unique -> ('a, 'b) tree
             @@ stateless
           val set_black :
             (Ord.t, '_weak1) tree @ unique -> (Ord.t, '_weak1) tree @@
             stateless
           val set_red :
             (Ord.t, '_weak1) tree @ unique -> (Ord.t, '_weak1) tree @@
             stateless
           val balance_left :
             (Ord.t, '_weak1) tree @ unique -> (Ord.t, '_weak1) tree @@
             stateless
           val balance_right :
             (Ord.t, '_weak1) tree @ unique -> (Ord.t, '_weak1) tree @@
             stateless
           val ins :
             Ord.t ->
             '_weak1 ->
             (Ord.t, '_weak1) tree @ unique -> (Ord.t, '_weak1) tree @ unique
           val insert :
             Ord.t ->
             '_weak1 ->
             (Ord.t, '_weak1) tree @ unique -> (Ord.t, '_weak1) tree
         end,
       contains non-generalizable type variable(s).
       (see manual section 6.1.2)
File "_", line 10, characters 4-13:
  The type of this value,
  (Ord.t, '_weak1) tree @ unique -> (Ord.t, '_weak1) tree,
  contains the non-generalizable type variable(s) '_weak1.
|}]

(*************************************************************************
   Tree with explicit tags
 *************************************************************************)

type tree_tag = private Tree
type zipper_tag = private Zipper

type ('left, 'right, 'kind) tag =
  | Red : (tree_tag, tree_tag, tree_tag) tag
  | Black : (tree_tag, tree_tag, tree_tag) tag
  | Right_red : (tree_tag, zipper_tag, zipper_tag) tag
  | Right_black : (tree_tag, zipper_tag, zipper_tag) tag
  | Left_red : (zipper_tag, tree_tag, zipper_tag) tag
  | Left_black : (zipper_tag, tree_tag, zipper_tag) tag

type ('k, 'v, 'kind) tagged_tree =
  | Node : { color : ('left, 'right, 'kind) tag;
             left : ('k, 'v, 'left) tagged_tree;
             key : 'k;
             value : 'v;
             right : ('k, 'v, 'right) tagged_tree }
      -> ('k, 'v, 'kind) tagged_tree
  | Leaf : ('k, 'v, 'kind) tagged_tree

let rec tagged_fold : 'k 'v 'kind 'a. ('k -> 'v -> 'a -> 'a) -> 'a -> ('k, 'v, 'kind) tagged_tree -> 'a = fun f a t ->
  match t with
  | Node { left; key; value; right } ->
      tagged_fold f (f key value (tagged_fold f a left)) right
  | Leaf -> a

let unique_work ~insert ~fold ~empty =
  let rec loop n (t) =
    if n <= 0 then t
    else loop (n - 1) (insert n (n mod 10 = 0) t) in
  let tree = loop 42000 empty in
  fold (fun _ v acc -> if v then acc + 1 else acc) 0 tree

(*************************************************************************
   Okasaki-style red-black trees with uniqueness and explicit tags
 *************************************************************************)
module Make_Tagged_Okasaki(Ord : Map.OrderedType) = struct
  type 'a t = (Ord.t, 'a, tree_tag) tagged_tree

  let fold = tagged_fold

  (* t is black and its left child is red *)
  let balance_left t =
    match t with
    | Node { color = Black } as t ->
        begin match t.left with
        | Node { color = Red; left = Node { color = Red } as ll } as l ->
            overwrite_ l with
              Node { color = Red;
                     left  = overwrite_ ll with Node { color = Black };
                     right = overwrite_ t  with Node { color = Black; left = l.right } }
        | Node { color = Red; right = Node { color = Red } as lr } as l ->
            overwrite_ lr with
              Node { color = Red;
                     left  = overwrite_ l with Node { color = Black; right = lr.left };
                     right = overwrite_ t with Node { color = Black; left = lr.right } }
        | Node { color = Red } as l ->
            overwrite_ t with
              Node { color = Black; left = overwrite_ l with Node { color = Red } }
        | _ -> assert false
        end
    | _ -> assert false

  (* t is black and its right child is red *)
  let balance_right t =
    match t with
    | Node { color = Black } as t ->
        begin match t.right with
        | Node { color = Red; right = Node { color = Red } as rr } as r ->
            overwrite_ r with
              Node { color = Red;
                     left  = overwrite_ t  with Node { color = Black; right = r.left };
                     right = overwrite_ rr with Node { color = Black } }
        | Node { color = Red; left = Node { color = Red } as rl } as r ->
            overwrite_ rl with
              Node { color = Red;
                     left  = overwrite_ t with Node { color = Black; right = rl.left };
                     right = overwrite_ r with Node { color = Black; left = rl.right } }
        | Node { color = Red } as r ->
            overwrite_ t with
              Node { color = Black; right = overwrite_ r with Node { color = Red } }
        | _ -> assert false
        end
    | _ -> assert false

  let rec ins : 'a. Ord.t -> 'a -> 'a t -> 'a t = fun k v t ->
    match t with
    | Node { color = Black } as t -> begin
        match Ord.compare k t.key with
        | c when c < 0 -> begin
          match t.left with
          | Node { color = Red } ->
              balance_left (overwrite_ t with Node { left = ins k v t.left })
          | _ -> overwrite_ t with Node { left = ins k v t.left } end
        | c when c > 0 -> begin
          match t.right with
          | Node { color = Red } ->
            balance_right (overwrite_ t with Node { right = ins k v t.right })
          | _ -> overwrite_ t with Node { right = ins k v t.right } end
        | _ (* k == t.key *) -> overwrite_ t with Node { value = v } end
    (* next case exactly as above; copied due to GADT inference *)
    | Node { color = Red } as t -> begin
        match Ord.compare k t.key with
        | c when c < 0 -> begin
            match t.left with
            | Node { color = Red } ->
              balance_left (overwrite_ t with Node { left = ins k v t.left })
        | _ -> overwrite_ t with Node { left = ins k v t.left } end
        | c when c > 0 -> begin
          match t.right with
          | Node { color = Red } ->
            balance_right (overwrite_ t with Node { right = ins k v t.right })
        | _ -> overwrite_ t with Node { right = ins k v t.right } end
        | _ (* k == t.key *) -> overwrite_ t with Node { value = v } end
    | Leaf -> Node { color = Red; left = Leaf; key = k; value = v; right = Leaf }

  let set_black t =
    match t with
    | Node { color = Red } as t -> overwrite_ t with Node { color = Black }
    | t -> t

  let insert k v t = set_black (ins k v t)
end
[%%expect.error {|
File "_", line 9, characters 20-21:
Error: This expression has type ('a, 'b, tree_tag) tagged_tree
       which is not a record type.
|}]
