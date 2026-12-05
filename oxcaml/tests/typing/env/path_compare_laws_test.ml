(* [Path.compare] is a total order whose equality is [Path.same], and
   [Path.compare_extra] is a total order on the extra parts of type paths.
   The samples have one path of each shape, and pairs of each shape that
   differ in each component. Prints only the failures. *)

let a = Ident.create_local "a"

let b = Ident.create_local "b"

let g = Ident.create_persistent "G"

let extras = Path.[Pcstr_ty "A"; Pcstr_ty "B"; Pext_ty; Punboxed_ty]

(* Built afresh on each call, so that the copies are not physically equal. *)
let samples () =
  let open Path in
  [ Pident a;
    Pident b;
    Pident g;
    Pdot (Pident a, "x");
    Pdot (Pident a, "y");
    Pdot (Pident b, "x");
    Papply (Pident a, Pident a);
    Papply (Pident a, Pident b);
    Papply (Pident b, Pident a);
    Pextra_ty (Pident b, Pext_ty) ]
  @ List.map (fun e -> Pextra_ty (Pident a, e)) extras

let sign n = Int.compare n 0

let check_total_order ~name ~compare ~equal samples copies =
  let failures = ref 0 in
  let fail fmt =
    incr failures;
    Printf.printf fmt
  in
  List.iteri
    (fun i x ->
      List.iteri
        (fun j y ->
          let c = compare x y in
          if (c = 0) <> (i = j) then fail "%s: %d vs %d gives %d\n" name i j c;
          if equal x y <> (i = j) then fail "%s: %d and %d equal\n" name i j;
          if sign c <> -sign (compare y x)
          then fail "%s: %d vs %d not antisymmetric\n" name i j;
          List.iteri
            (fun k z ->
              if c <= 0 && compare y z <= 0 && compare x z > 0
              then fail "%s: %d, %d, %d not transitive\n" name i j k)
            samples)
        copies)
    samples;
  if !failures = 0 then Printf.printf "%s: ok\n" name

let () =
  check_total_order ~name:"Path.compare" ~compare:Path.compare
    ~equal:Path.same (samples ()) (samples ());
  check_total_order ~name:"Path.compare_extra" ~compare:Path.compare_extra
    ~equal:(fun x y -> Path.compare_extra x y = 0)
    extras extras
