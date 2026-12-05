(* The parts of a path that [Path] projects out: its printed name, its head
   identifiers, its last component, and its prefix without extra type parts.
   Inline record types of extension constructors ([Pext_ty]) are named after
   the constructor; applications have no single head; and only paths to
   types (not applications) have unboxed versions. *)

(* Print identifiers without their stamps. *)
let () = Clflags.unique_ids := false

open Path

let t = Ident.create_local "t"

let f = Ident.create_local "F"

let x = Ident.create_local "X"

let ext = Pextra_ty (Pdot (Pident t, "E"), Pext_ty)

let app = Papply (Pident f, Pident x)

let fatal what g =
  Format.print_flush ();
  match g () with
  | _ -> Printf.printf "%s: no error\n%!" what
  | exception Misc.Fatal_error -> Printf.printf "%s: fatal error\n%!" what
  | exception Assert_failure _ -> Printf.printf "%s: assertion failure\n%!" what

let print p = Format.asprintf "%a" (Format_doc.compat Path.print) p

let () =
  Printf.printf "name of ext: %s\n" (name ext);
  Printf.printf "print of ext: %s\n" (print ext);
  Printf.printf "last of app: %s\n" (last app);
  Printf.printf "last of ext: %s\n" (last ext);
  Printf.printf "heads of app: %s\n"
    (String.concat " " (List.map Ident.name (heads app)));
  Printf.printf "flatten app: %s\n"
    (match flatten app with
    | `Contains_apply -> "contains apply"
    | `Ok _ -> "ok");
  Printf.printf "flatten ext: %s\n"
    (match flatten ext with
    | `Contains_apply -> "contains apply"
    | `Ok (id, l) -> String.concat "." (Ident.name id :: l));
  Printf.printf "scrape_extra_ty ext is t.E: %b\n"
    (same (scrape_extra_ty ext) (Pdot (Pident t, "E")));
  Printf.printf "scrape_extra_ty of app is app: %b\n"
    (scrape_extra_ty app == app);
  fatal "head of app" (fun () -> head app);
  fatal "name of unboxed app" (fun () ->
      name (Pextra_ty (app, Punboxed_ty)));
  fatal "print of unboxed app" (fun () ->
      print (Pextra_ty (app, Punboxed_ty)))
