(* Compiled with join points and with unboxing disabled. *)
type 'a box = Box of 'a

type inner = I1 of (int -> int) | I2 of int box box

type _ wit = Fn : (int -> int) wit | Blk : int box box wit

let[@inline always] pick (type a) (w : a wit) (g : int -> int) : int =
  (* In a dead code path, this reads the field 0 of [g]. *)
  let v : a = match w with Fn -> g | Blk -> Box (Box 0) in
  match w with
  | Fn -> v 3
  | Blk -> (match v with Box (Box n) -> n)

let[@inline always] c b1 b2 z (j : inner) id1 id2 =
  let w = Sys.opaque_identity Fn in
  let i =
    (* When this is simplified with join points, we know
       that if [i] is [I1 u], then [u] is [f]. When this
       is resimplified without join points and with
       [b1 = false], the closure allocation disappears,
       but only the subkind of [i] is kept, so the [I1]
       case below is not deleted. *)
    if b1 then
      let rec f x = pick w g + x [@@inline always]
      and g x = x * z
      in
      I1 f
    else
      if b2 then
        (match id1 j with I2 _ as k -> k | I1 _ -> raise Exit)
      else
        (match id2 j with I2 _ as k -> k | I1 _ -> raise Exit)
  in
  match i with
  | I1 u ->
    (* Direct call to [f], inlined *)
    u 3
  | I2 v ->
    (match v with Box (Box n) -> n)
