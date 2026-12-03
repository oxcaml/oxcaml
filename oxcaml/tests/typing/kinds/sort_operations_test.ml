(* Operations on sorts and layouts through [Jkind_types]' interface, on the
   shapes that source programs don't give them: universal and generic variables,
   addressable sorts, and sorts outside the cases the type checker asks about.
   Internal errors (on sorts that the operations are not defined on) print their
   message. The sort state is restored after each case. *)

module S = Jkind_types.Sort
module C = S.Const
module L = Jkind_types.Layout

let section name = Printf.printf "== %s\n" name

(* Runs [f], returning its result or the message of the internal error it raises
   (which [Misc.fatal_error] prints on [Format.err_formatter]). *)
let fatal f =
  let err = Format.err_formatter in
  Format.pp_print_flush err ();
  let saved = Format.pp_get_formatter_out_functions err () in
  let b = Buffer.create 80 in
  Format.pp_set_formatter_out_functions err
    { saved with
      out_string = (fun s pos len -> Buffer.add_substring b s pos len);
      out_flush = ignore
    };
  Fun.protect
    ~finally:(fun () -> Format.pp_set_formatter_out_functions err saved)
    (fun () ->
      match f () with
      | s -> s
      | exception Misc.Fatal_error ->
        Format.pp_print_flush err ();
        let msg = String.trim (Buffer.contents b) in
        let prefix = ">> Fatal error: " in
        let n = String.length prefix in
        "internal error: "
        ^
        if String.length msg >= n && String.sub msg 0 n = prefix
        then String.sub msg n (String.length msg - n)
        else msg)

let case name f =
  let snap = Btype.snapshot () in
  let result = Fun.protect ~finally:(fun () -> Btype.backtrack snap) f in
  Printf.printf "%s: %s\n" name result

let named : S.univar = { name = Some "l" }

let anonymous : S.univar = { name = None }

let const c = Format_doc.asprintf "%a" C.format c

let sort s = Format_doc.asprintf "%a" S.format s

let () =
  section "printing constant sorts";
  case "vec256, vec512 and mask" (fun () ->
      String.concat ", " (List.map const [C.vec256; C.vec512; C.mask]));
  case "a nested product" (fun () ->
      const (C.product [C.scannable; C.product [C.float64; C.bits8]]));
  case "universal variables" (fun () ->
      const (C.univar named) ^ ", " ^ const (C.univar anonymous));
  case "an addressable product" (fun () ->
      const (C.addressable (C.product [C.bits8; C.float32])));
  case "a generic variable, named for printing" (fun () ->
      let v = S.new_genvar () in
      S.print_with_genvars [v] (fun names ->
          String.concat "," names ^ " prints as " ^ const (C.genvar v)));
  case "an anonymous universal variable, as a sort" (fun () ->
      sort (S.of_desc (S.Univar anonymous)))

let () =
  section "queries on constant sorts";
  case "equal universal variables" (fun () ->
      string_of_bool (C.equal (C.univar named) (C.univar named)));
  case "void, addressable" (fun () ->
      fatal (fun () -> string_of_bool (C.all_void (C.addressable C.void))));
  case "all_void of a universal variable" (fun () ->
      fatal (fun () -> string_of_bool (C.all_void (C.univar named))));
  case "all_void of a generic variable" (fun () ->
      fatal (fun () -> string_of_bool (C.all_void (C.genvar (S.new_genvar ())))));
  case "an addressable universal variable is surely addressable" (fun () ->
      string_of_bool (C.is_surely_addressable (C.addressable (C.univar named))));
  case "an addressable value is scannable" (fun () ->
      (* Values are addressable already, so build the addressable sort
         directly. *)
      string_of_bool
        (C.is_scannable
           (S.assert_const (S.of_desc (S.Addressable S.scannable)))));
  case "Some of vec512 and of mask" (fun () ->
      String.concat ", "
        (List.map
           (function None -> "None" | Some c -> const c)
           [C.some C.vec512; C.some C.mask]));
  case "substituting in a product" (fun () ->
      let v = S.new_genvar () in
      const (C.subst [v, C.bits32] (C.product [C.genvar v; C.word])))

let () =
  section "sort variables";
  case "a variable for a cmi is a cmi variable, a generic one isn't" (fun () ->
      Printf.sprintf "%b, %b"
        (S.Var.is_cmi_var (S.new_genvar_for_cmi ()))
        (S.Var.is_cmi_var (S.new_genvar ())));
  case "a universal variable and a generic variable, as sorts" (fun () ->
      let v = S.new_genvar () in
      let shape (s : S.t) =
        match S.get_desc s with
        | Univar _ -> "a universal variable"
        | Var v' when v' == v -> "the variable"
        | Var _ | Base _ | Product _ | Addressable _ -> "something else"
      in
      shape (S.of_const (C.univar named))
      ^ ", "
      ^ shape (S.of_const (C.genvar v)));
  (* Equating a variable with a sort lowers the level of the sort's variables to
     the variable's, through links: equated with a variable at level 1, the
     variable at level 2 (which another variable is linked to) is no longer
     generalized at level 1. *)
  case "a variable under addressable, equated with one at a lower level"
    (fun () ->
      let low = S.proto_new_var ~level:1 in
      let high = S.proto_new_var ~level:2
      and linked = S.proto_new_var ~level:2 in
      ignore (S.equate ~allow_mutation:true (S.of_var linked) (S.of_var high));
      ignore
        (S.equate ~allow_mutation:true (S.of_var low)
           (S.of_desc (S.Addressable (S.of_var linked))));
      let (), generalized =
        S.generalize_with (fun () ->
            S.generalize ~current_level:1
              (S.of_desc (S.Addressable (S.of_var high))))
      in
      Printf.sprintf "%d variables generalized" (List.length generalized));
  case "a variable under addressable, generalized" (fun () ->
      let v = S.proto_new_var ~level:2 in
      let (), generalized =
        S.generalize_with (fun () ->
            S.generalize ~current_level:1
              (S.of_desc (S.Addressable (S.of_var v))))
      in
      Printf.sprintf "%d variables generalized" (List.length generalized));
  case "an instance of an addressable generic variable" (fun () ->
      let v = S.new_genvar () in
      let vs, s =
        S.instance_with
          ~new_var:(fun () -> S.proto_new_var ~level:0)
          [v]
          (fun () -> S.instance (S.of_desc (S.Addressable (S.of_var v))))
      in
      (* The instance is the fresh variable, under addressable. *)
      match vs, S.get_desc s with
      | [v'], Addressable inner -> (
        match S.get_desc inner with
        | Var v'' when v' == v'' -> "fresh, addressable"
        | _ -> "something else")
      | _ -> "something else");
  case "an instance of a generic variable outside of instance_with" (fun () ->
      fatal (fun () ->
          ignore (S.instance (S.of_var (S.new_genvar ())));
          "an instance"))

let () =
  section "constants of sorts";
  case "assert_const of a product and of a universal variable" (fun () ->
      const
        (S.assert_const
           (S.of_desc (S.Product [S.scannable; S.of_desc (S.Univar named)]))));
  case "assert_const of a non-generic variable" (fun () ->
      fatal (fun () ->
          const (S.assert_const (S.of_var (S.proto_new_var ~level:0)))));
  case "the default of a variable equated with vec512" (fun () ->
      let v = S.proto_new_var ~level:0 in
      ignore (S.equate ~allow_mutation:true (S.of_var v) (S.of_base Vec512));
      const (S.default_to_scannable_and_get (S.of_var v)));
  case "the default of a variable equated with a universal variable" (fun () ->
      let v = S.proto_new_var ~level:0 in
      ignore
        (S.equate ~allow_mutation:true (S.of_var v)
           (S.of_desc (S.Univar named)));
      const (S.default_to_scannable_and_get (S.of_var v)));
  (* Variables at [Btype.subject_level] are rigid. *)
  case "the default of a rigid variable" (fun () ->
      fatal (fun () ->
          const
            (S.default_to_scannable_and_get
               (S.of_var (S.proto_new_var ~level:Btype.subject_level)))));
  case "the default of vec512" (fun () ->
      const (S.default_to_scannable_and_get (S.of_base Vec512)))

let () =
  section "equating sorts";
  let equate ~allow_mutation a b =
    string_of_bool (Result.is_ok (S.equate ~allow_mutation a b))
  in
  case "a universal variable is not surely addressable" (fun () ->
      string_of_bool
        (Result.is_ok
           (S.constrain_addressable ~allow_mutation:false
              (S.of_desc (S.Univar named)))));
  case "two variables, without mutation" (fun () ->
      equate ~allow_mutation:false
        (S.of_var (S.proto_new_var ~level:0))
        (S.of_var (S.proto_new_var ~level:0)));
  case "products of different lengths" (fun () ->
      equate ~allow_mutation:true
        (S.of_desc (S.Product [S.scannable; S.scannable]))
        (S.of_desc (S.Product [S.scannable])))

let () =
  section "layouts";
  let sa = Jkind_types.Scannable_axes.max in
  let equal a b = string_of_bool (L.Const.equal a b) in
  case "equal universal variables" (fun () ->
      equal (L.Const.univar named sa) (L.Const.univar named sa));
  case "equal generic variables" (fun () ->
      let v = S.new_genvar () in
      equal (L.Const.genvar v sa) (L.Const.genvar v sa));
  (* Only layouts that may be scannable have scannable axes. *)
  case "the scannable axes of float64 and of a product, once set" (fun () ->
      let set c =
        L.Const.get_root_scannable_axes
          (L.Const.set_root_scannable_axes c
             Jkind_types.Scannable_axes.value_axes)
      in
      let pr = function None -> "None" | Some _ -> "Some" in
      pr (set (L.Const.Static.of_base Float64 sa))
      ^ ", "
      ^ pr (set (L.Const.product [L.Const.any sa; L.Const.any sa])));
  case "a universal and a generic variable, as layouts" (fun () ->
      let v = S.new_genvar () in
      let is_sort : _ L.t -> string = function
        | Sort _ -> "a sort"
        | Product _ | Any _ | Addressable _ | Box _ -> "not a sort"
      in
      is_sort (L.of_const (L.Const.univar named sa))
      ^ ", "
      ^ is_sort (L.of_const (L.Const.genvar v sa)));
  case "the product of no layouts" (fun () ->
      fatal (fun () ->
          ignore (L.product ([] : S.t L.t list));
          "a product"))

(* Cases ported from Leo White (AI)'s later version of this test, for code that
   no other test reaches. *)
let () =
  section "more operations";
  (* Sorts of different shapes are different. *)
  case "a base sort and a product, a product and a variable" (fun () ->
      string_of_bool
        (C.equal C.scannable (C.product [C.scannable; C.scannable]))
      ^ ", "
      ^ string_of_bool
          (C.equal (C.product [C.scannable; C.scannable]) (C.univar named)));
  case "a variable in a product, generalized" (fun () ->
      let v = S.proto_new_var ~level:2 in
      let (), generalized =
        S.generalize_with (fun () ->
            S.generalize ~current_level:1
              (S.of_desc (S.Product [S.of_var v; S.scannable])))
      in
      Printf.sprintf "%d variables generalized" (List.length generalized));
  (* Addressable is printed only when it adds to its sort. *)
  case "value addressable and bits8 addressable, as sorts" (fun () ->
      sort (S.of_desc (S.Addressable S.scannable))
      ^ ", "
      ^ sort (S.of_desc (S.Addressable (S.of_desc (S.Base Bits8)))));
  case "addressable universal variables, different, as layouts" (fun () ->
      let sa = Jkind_types.Scannable_axes.max in
      string_of_bool
        (L.Const.equal
           (L.Const.addressable (L.Const.univar named sa))
           (L.Const.addressable (L.Const.univar { name = Some "m" } sa))))
