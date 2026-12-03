(* Elaborated global names with their precision: exact names must agree, and an
   approximate name is an upper bound on the hidden arguments (the parameters
   that the module may take), so meeting two of them keeps the hidden arguments
   that both have. Visible arguments must always agree. Also: the names' order,
   duplicate arguments, and their printing. *)

open Global_module

let p = Parameter_name.of_string

let arg param value : argument = { param = p param; value }

let g ?(vis = []) ?(hid = []) head =
  create_exn head vis ~hidden_args:(List.map p hid)

let a = g "A"

let b = g "B"

let print_wp (t : With_precision.t) =
  Format.asprintf "%a" (Format_doc.compat With_precision.print) t

let meet what t1 t2 =
  Printf.printf "%s: %s\n" what
    (match With_precision.meet t1 t2 with
    | t -> print_wp t
    | exception With_precision.Inconsistent -> "inconsistent")

let () =
  let m_xy = g "M" ~hid:["X"; "Y"] and m_yz = g "M" ~hid:["Y"; "Z"] in
  let m_y = g "M" ~hid:["Y"] in
  meet "approx M{X}{Y} meet approx M{Y}{Z}" (m_xy, Approximate)
    (m_yz, Approximate);
  meet "approx M[X:A] meet approx M[Y:A]"
    (g "M" ~vis:[arg "X" a], Approximate)
    (g "M" ~vis:[arg "Y" a], Approximate);
  meet "approx M[X:A{Y}] meet approx M[X:A]"
    (g "M" ~vis:[arg "X" (g "A" ~hid:["Y"])], Approximate)
    (g "M" ~vis:[arg "X" a], Approximate);
  meet "approx M meet approx N" (g "M", Approximate) (g "N", Approximate);
  meet "approx M meet approx M[X:A]"
    (g "M", Approximate)
    (g "M" ~vis:[arg "X" a], Approximate);
  meet "exact M{Y} meet exact M{Y}" (m_y, Exact) (g "M" ~hid:["Y"], Exact);
  meet "exact M{Y} meet exact M{X}{Y}" (m_y, Exact) (m_xy, Exact);
  meet "exact M{Y} meet approx M{X}{Y}" (m_y, Exact) (m_xy, Approximate);
  meet "approx M{X}{Y} meet exact M{Y}" (m_xy, Approximate) (m_y, Exact);
  meet "exact M{X}{Y} meet approx M{Y}" (m_xy, Exact) (m_y, Approximate);
  Printf.printf
    "equal: exact M{Y}, exact M{Y}: %b; exact M{Y}, approx M{Y}: %b\n"
    (With_precision.equal (m_y, Exact) (m_y, Exact))
    (With_precision.equal (m_y, Exact) (m_y, Approximate));
  Printf.printf "precisions: %s, %s\n"
    (Format.asprintf "%a" (Format_doc.compat Precision.print) Precision.Exact)
    (Format.asprintf "%a"
       (Format_doc.compat Precision.print)
       Precision.Approximate)

(* Arguments are sorted by parameter name, and can't repeat a name, whether
   visible or hidden. *)
let () =
  let fatal what f =
    Format.print_flush ();
    match f () with
    | _ -> Printf.printf "%s: no error\n%!" what
    | exception Misc.Fatal_error -> Printf.printf "%s: fatal error\n%!" what
  in
  Printf.printf "M[Y:B][X:A]{Z} is %s\n"
    (to_string (g "M" ~vis:[arg "Y" b; arg "X" a] ~hid:["Z"]));
  Printf.printf "M[X:A]{X} is %s\n"
    (match create "M" [arg "X" a] ~hidden_args:[p "X"] with
    | Ok _ -> "fine"
    | Error (Duplicate { name; _ }) ->
      "a duplicate " ^ Parameter_name.to_string name);
  fatal "create_exn M[X:A][X:B]" (fun () -> g "M" ~vis:[arg "X" a; arg "X" b]);
  fatal "Name.create_exn M[X:A][X:B]" (fun () ->
      let n = Name.create_no_args in
      Name.create_exn "M"
        [{ param = p "X"; value = n "A" }; { param = p "X"; value = n "B" }])

(* A plain name, but not one with arguments, can be looked up as a parameter
   name. *)
let () =
  let map = Parameter_name.Map.singleton (p "X") () in
  let found n = Option.is_some (Name.find_in_parameter_map n map) in
  Printf.printf "X, Y, X[P:A] found in map of X: %b %b %b\n"
    (found (Name.create_no_args "X"))
    (found (Name.create_no_args "Y"))
    (found
       (Name.create_exn "X"
          [{ param = p "P"; value = Name.create_no_args "A" }]));
  Printf.printf "has arguments: A %b, M{X} %b, M[X:A] %b\n" (has_arguments a)
    (has_arguments (g "M" ~hid:["X"]))
    (has_arguments (g "M" ~vis:[arg "X" a]));
  (* Substituting inside a global with nothing to substitute leaves it
     unchanged. *)
  let m = g "M" ~hid:["X"] in
  Printf.printf "M{X} unchanged by subst_inside of Y: %b\n"
    (subst_inside m (Parameter_name.Map.singleton (p "Y") a) == m)

(* [compare] is a total order whose equality is [equal], for both forms of
   names. Prints only the failures. *)
let check_order name ~compare ~equal samples copies =
  let sign n = Int.compare n 0 in
  let failures = ref 0 in
  List.iteri
    (fun i x ->
      List.iteri
        (fun j y ->
          let c = compare x y in
          if
            c = 0 <> (i = j)
            || equal x y <> (i = j)
            || sign c <> -sign (compare y x)
          then (
            incr failures;
            Printf.printf "%s: %d vs %d\n" name i j);
          List.iteri
            (fun k z ->
              if c <= 0 && compare y z <= 0 && compare x z > 0
              then (
                incr failures;
                Printf.printf "%s: %d %d %d\n" name i j k))
            samples)
        copies)
    samples;
  if !failures = 0 then Printf.printf "%s: ok\n" name

(* Built afresh on each call, but sharing [shared], so that comparing the copies
   meets both physically equal and distinct arguments. *)
let shared = arg "X" a

let globals () =
  [ a;
    b;
    g "M" ~vis:[shared];
    g "M" ~vis:[arg "Y" a];
    g "M" ~vis:[arg "X" b];
    g "M" ~vis:[shared] ~hid:["Y"];
    g "M" ~vis:[shared] ~hid:["Z"] ]

(* Globals that differ in their visible parts, so their names differ. *)
let visible () = List.filteri (fun i _ -> i < 5) (globals ())

let () =
  check_order "Global_module.compare" ~compare ~equal (globals ()) (globals ());
  check_order "Name.compare" ~compare:Name.compare ~equal:Name.equal
    (List.map to_name (visible ()))
    (List.map to_name (visible ()));
  (* The printers that maps and sets use. *)
  let set = Set.of_list [a; g "M" ~hid:["X"]] in
  Format.printf "set: %a@." Set.print set;
  Format.printf "names: %a@." Name.Set.print (Name.Set.of_list [to_name a]);
  Format.printf "parameter names: %a@." Parameter_name.Set.print
    (Parameter_name.Set.of_list [p "X"])
