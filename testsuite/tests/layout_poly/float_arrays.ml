(* TEST
 flags = "-extension layout_poly_alpha";
 flat-float-array;
 { bytecode; }
 { native; }
*)

external get : ('a : any separable). 'a array -> int -> 'a
  = "%array_safe_get" [@@layout_poly]
external set : ('a : any separable). 'a array -> int -> 'a -> unit
  = "%array_safe_set" [@@layout_poly]
external to_float : float# -> float = "%box_float"

(* [float] and [int] share the same [value] instantiation, so [singleton]
   and [replace] must distinguish their representations at runtime. *)
let () =
  let poly_ singleton x = [| x |] in
  let poly_ replace a x =
    let old = get a 0 in
    set a 0 x;
    old
  in
  let floats = singleton 1.0 in
  assert (Obj.tag (Obj.repr floats) = Obj.double_array_tag);
  assert (replace floats 2.0 = 1.0);
  assert (floats.(0) = 2.0);
  let ints = singleton 1 in
  assert (Obj.tag (Obj.repr ints) = 0);
  assert (replace ints 2 = 1);
  assert (ints.(0) = 2);
  let unboxed = singleton #1.0 in
  assert (Obj.tag (Obj.repr unboxed) = Obj.double_array_tag);
  assert (to_float (replace unboxed #2.0) = 1.0);
  assert (to_float (get unboxed 0) = 2.0)
