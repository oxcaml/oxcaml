(* TEST
 flambda2;
 flags += " -g -flambda2-expert-phantom-lets -dflambda-invariants";
 native;
*)

[@@@ocaml.flambda_o3]

(* The parameters of inlined functions become user-visible aliases. The
   resulting phantom lets must not keep the aliased variables live, or
   prevent unboxing. *)

let[@inline] make x = ref x

let[@inline] incr_by r i = r := !r + i

let[@zero_alloc] [@inline never] unboxed_ref n =
  let r = make 0 in
  for i = 1 to n do
    incr_by r i
  done;
  !r

let[@inline] trace _i msg = ignore msg

let[@zero_alloc] [@inline never] dead_parameter n =
  let rec loop i acc =
    if i >= n
    then i
    else (
      trace i acc;
      loop (i + 1) (i :: acc))
  in
  loop 0 []

let[@inline] add a b = a +. b

let[@zero_alloc] [@inline never] unboxed_float (arr : float array) =
  let rec loop i acc =
    if i >= Array.length arr
    then int_of_float acc
    else loop (i + 1) (add acc (Array.unsafe_get arr i))
  in
  loop 0 0.0

let () =
  assert (unboxed_ref 10 = 55);
  assert (dead_parameter 10 = 10);
  assert (unboxed_float [| 1.0; 2.0; 3.0 |] = 6)
