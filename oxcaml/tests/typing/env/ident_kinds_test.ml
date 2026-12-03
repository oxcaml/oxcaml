(* The names and properties of each kind of identifier: local, scoped,
   persistent (global), predefined, and instances of parameterised globals
   (globals with arguments). Only local and scoped identifiers have stamps in
   their unique names, and only they can be renamed or used as keys. *)

(* Print identifiers without their stamps. *)
let () = Clflags.unique_ids := false

let local = Ident.create_local "x"

let scoped = Ident.create_scoped ~scope:1 "y"

let global = Ident.create_persistent "G"

let predef = Ident.create_predef "int"

let arg param value : Global_module.Name.argument =
  { param = Global_module.Parameter_name.of_string param;
    value = Global_module.Name.create_no_args value
  }

let instance = Ident.create_instance "G" [arg "P" "A"]

let instance' = Ident.create_instance "G" [arg "P" "B"]

let kinds =
  [ "local", local;
    "scoped", scoped;
    "global", global;
    "predef", predef;
    "instance", instance ]

let fatal what g =
  Format.print_flush ();
  match g () with
  | _ -> Printf.printf "%s: no error\n%!" what
  | exception Misc.Fatal_error -> Printf.printf "%s: fatal error\n%!" what

let print id = Format.asprintf "%a" Ident.print id

(* Stamps depend on what was created before: print them as [N]. *)
let without_stamp id s =
  let stamp = string_of_int (Ident.stamp id) in
  let n = String.length stamp and l = String.length s in
  if Ident.stamp id <> 0 && l > n && String.sub s (l - n) n = stamp
  then String.sub s 0 (l - n) ^ "N"
  else s

let () =
  List.iter
    (fun (kind, id) ->
      Printf.printf
        "%s: name %s, unique %s, toplevel %s, printed %s, global %b, instance \
         %b, to_global %s\n"
        kind (Ident.name id)
        (without_stamp id (Ident.unique_name id))
        (without_stamp id (Ident.unique_toplevel_name id))
        (print id) (Ident.is_global id) (Ident.is_instance id)
        (match Ident.to_global id with
        | None -> "none"
        | Some g -> Global_module.Name.to_string g))
    kinds;
  (* [Ident.output] writes the unique name. *)
  Printf.printf "output of global: %!";
  Ident.output stdout global;
  Printf.printf "\n%!";
  (* The canonical name is the unique name, or with -dcanonical-ids the plain
     name. *)
  Printf.printf "canonical name of local: %s\n"
    (without_stamp local (Ident.canonical_name local));
  Clflags.canonical_ids := true;
  Printf.printf "canonical name of local with -dcanonical-ids: %s\n"
    (Ident.canonical_name local);
  Clflags.canonical_ids := false;
  fatal "rename global" (fun () -> Ident.rename global);
  fatal "to_global_exn local" (fun () -> Ident.to_global_exn local);
  fatal "key for global" (fun () -> Ident.make_key_generator () global)

(* [equal] compares names, except for predefined identifiers, and [same]
   compares binding locations: both hold between an instance and an equal
   instance, but not between different kinds of identifiers. *)
let () =
  let copy = Ident.create_instance "G" [arg "P" "A"] in
  Printf.printf "instance equal/same to equal instance: %b %b\n"
    (Ident.equal instance copy)
    (Ident.same instance copy);
  Printf.printf "instance equal/same to other instance: %b %b\n"
    (Ident.equal instance instance')
    (Ident.same instance instance');
  Printf.printf "predef equal to itself: %b\n" (Ident.equal predef predef);
  Printf.printf "global equal to instance: %b\n" (Ident.equal global instance)

(* [compare] is a total order whose equality is [same]. Prints only the
   failures. *)
let () =
  let samples = List.map snd kinds @ [instance'; Ident.create_persistent "H"] in
  let sign n = Int.compare n 0 in
  let failures = ref 0 in
  List.iteri
    (fun i x ->
      List.iteri
        (fun j y ->
          let c = Ident.compare x y in
          if
            c = 0 <> (i = j)
            || Ident.same x y <> (i = j)
            || sign c <> -sign (Ident.compare y x)
          then (
            incr failures;
            Printf.printf "compare: %d vs %d\n" i j);
          List.iteri
            (fun k z ->
              if c <= 0 && Ident.compare y z <= 0 && Ident.compare x z > 0
              then (
                incr failures;
                Printf.printf "compare: %d %d %d\n" i j k))
            samples)
        samples)
    samples;
  if !failures = 0 then print_endline "compare: ok"
