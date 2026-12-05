(* TEST
 oxpect;
*)

(* From testsuite/tests/basic/maps.ml: the items of it that reach code in
   typing/ that no other coverage test reaches, converted to oxpect. *)

let () =
  print_endline "Union+concat";
  let f1 _ l r =
    match l, r with
    | Some x, None | None, Some x -> Some x
    | Some x, Some y when x = y -> None
    | Some x, Some y -> Some (x ^ y)
    | _ -> assert false
  in
  show (IntMap.merge f1 m1 m2);

  print_endline "Inter";
  let f2 _ l r =
    match l, r with
    | Some x, Some y when x = y -> Some x
    | _ -> None
  in
  show (IntMap.merge f2 m1 m2);

  print_endline "Union+concat (with Map.union)";
  let f3 _ l r = if l = r then None else Some (l ^ r) in
  show (IntMap.union f3 m1 m2);
  ()
[%%expect.warn {|
File "_", line 2, characters 6-8:
Warning 26 [unused-var]: unused variable f1.
|}]
[%%expect.error {|
File "_", line 9, characters 2-6:
Error: Unbound value show
|}]
