(* [Ident.tbl] maps names to the identifiers bound with them, most recent first:
   [remove] removes the most recent binding of an identifier's name, and
   [find_all_seq] lists all the bindings of a name. *)

let names = ["d"; "b"; "f"; "a"; "c"; "e"; "g"]

let ids = List.map (fun n -> n, Ident.create_local n) names

let id n = List.assoc n ids

let contents tbl =
  Ident.fold_all
    (fun id v acc -> Printf.sprintf "%s=%d" (Ident.name id) v :: acc)
    tbl []
  |> List.sort String.compare |> String.concat " "

let tbl =
  List.fold_left
    (fun tbl (n, id) -> Ident.add id (Char.code n.[0]) tbl)
    Ident.empty ids

let () =
  Printf.printf "all: %s\n" (contents tbl);
  (* Removing each name, wherever it is in the tree. *)
  List.iter
    (fun n ->
      Printf.printf "without %s: %s\n" n (contents (Ident.remove (id n) tbl)))
    names;
  (* Removing names that aren't bound, before and after all the others. *)
  Printf.printf "without 0: %s\n"
    (contents (Ident.remove (Ident.create_local "0") tbl));
  Printf.printf "without z: %s\n"
    (contents (Ident.remove (Ident.create_local "z") tbl));
  (* Removing the root of a table whose root only has a left child. *)
  let two = Ident.add (id "a") 1 (Ident.add (id "b") 2 Ident.empty) in
  Printf.printf "b, a without b: %s\n" (contents (Ident.remove (id "b") two))

let a2 = Ident.create_local "a"

let shadowed = Ident.add a2 0 tbl

let bindings_of n tbl =
  List.of_seq (Ident.find_all_seq n tbl)
  |> List.map (fun (id, v) ->
      Printf.sprintf "%s%s=%d" (Ident.name id)
        (if Ident.same id a2 then "'" else "")
        v)
  |> String.concat " "

let () =
  (* The new binding of [a] shadows the old one, which removing it reveals. *)
  Printf.printf "a with a' bound: %s\n" (bindings_of "a" shadowed);
  Printf.printf "a with a' removed: %s\n"
    (bindings_of "a" (Ident.remove a2 shadowed));
  Printf.printf "c: %s\n" (bindings_of "c" shadowed);
  Printf.printf "z: [%s]\n" (bindings_of "z" shadowed)
