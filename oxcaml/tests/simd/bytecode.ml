external int_array_get_int64x2 : int array -> int -> int64x2
  = "%caml_int_array_get128"

(* The failure stub must not swallow effects in the operands. *)
let () =
  let seen = ref false in
  let array () =
    assert !seen;
    raise Exit
  in
  let index () =
    seen := true;
    0
  in
  match int_array_get_int64x2 (array ()) (index ()) with
  | exception Exit -> print_endline "Operands evaluated right to left"
  | _ -> assert false

(* Even with no operands, this must call the same failure stub. *)
let () = ignore ([||] : int64x2# array)
