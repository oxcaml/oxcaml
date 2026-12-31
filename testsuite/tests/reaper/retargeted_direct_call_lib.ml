(* Compiled with join points and with unboxing disabled. *)
type inner1 = I1 of (int -> int) | I2 of (int -> #(int * int))

let[@inline always] c1 b1 b2 z (j : inner1) id1 id2 =
  let i =
    (* When this is simplified with join points, we know
       that if [i] is [I1 u], then [u] is [f]. When this
       is resimplified without join points and with
       [b1 = false], the closure allocation disappears,
       but only the subkind of [i] is kept, so the [I1]
       case below is not deleted. *)
    if b1 then
      let[@inline never] rec f x = x + z in
      I1 f
    else
      if b2 then
        (match id1 j with I2 _ as k -> k | I1 _ -> raise Exit)
      else
        (match id2 j with I2 _ as k -> k | I1 _ -> raise Exit)
  in
  match i with
  | I1 u ->
    (* Direct call to [f] *)
    u 3
  | I2 _ -> z


type inner2 = J1 of (int -> int -> int) | J2 of (int -> int)

let[@inline always] c2 b1 b2 z (j : inner2) id1 id2 =
  let i =
    if b1 then
      let[@inline never] rec f x y = x + y + z in
      J1 f
    else
      if b2 then
        (match id1 j with J2 _ as k -> k | J1 _ -> raise Exit)
      else
        (match id2 j with J2 _ as k -> k | J1 _ -> raise Exit)
  in
  match i with
  | J1 u ->
    (* Direct call to [f] *)
    u 3 4
  | J2 _ -> z
