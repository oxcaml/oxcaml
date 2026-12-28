(* TEST *)

(* Applying a partial application pushes the arguments it saved onto the
   stack. In bytecode, the stack must be grown to hold them: a new fiber's
   stack is smaller than the 61 arguments saved here. *)

let f _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _
    _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ x =
  x

let p =
  Sys.opaque_identity f 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0
    0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0

let rec deep n = if n = 0 then p 42 else 1 + deep (n - 1)

let () =
  for depth = 0 to 40 do
    let r =
      Effect.Deep.try_with deep depth { effc = (fun _ -> None) }
    in
    assert (r = 42 + depth)
  done;
  print_string "ok\n"
