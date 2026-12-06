(* Operations on layouts in states that no source program in the testsuite
   reaches: layouts built from sorts (rather than from annotations), with sort
   variables, nested [addressable], or boxes of unknown layouts. *)

open Jkind_test_util
module L = Jkind_types.Layout
module LC = Jkind_types.Layout.Const
module S = Jkind.Sort

let env = typecheck "kind_ k"

let max = Jkind_types.Scannable_axes.max

let non_null : Jkind_types.Scannable_axes.t =
  { max with nullability = Non_null }

let var () = S.of_var (S.new_var ~level:1)

let base b : S.t L.t = Sort (S.of_base b, max)

let kind (l : S.t L.t) : Types.jkind_lr =
  Jkind.set_layout (Jkind.Builtin.value ~why:Boxed) l

(* Sort variables are printed with a number that depends on what was printed
   before: print ['s] instead. *)
let erase_var_numbers s =
  let b = Buffer.create (String.length s) in
  let rec go i =
    if i < String.length s
    then
      if s.[i] = '\'' && i + 1 < String.length s && s.[i + 1] = 's'
      then (
        Buffer.add_string b "'s";
        let j = ref (i + 2) in
        while !j < String.length s && '0' <= s.[!j] && s.[!j] <= '9' do
          incr j
        done;
        go !j)
      else (
        Buffer.add_char b s.[i];
        go (i + 1))
  in
  go 0;
  Buffer.contents b

let layout jk = option Jkind.Layout.Const.to_string (Jkind.get_layout env jk)

let () =
  section "constant layouts";
  Printf.printf "float64 addressable from a sort: %s\n"
    (Jkind.Layout.Const.to_string
       (Jkind.Layout.Const.of_sort_const
          (S.Const.addressable S.Const.float64)
          max));
  (* An anonymous layout variable is printed as [_]. *)
  Printf.printf "anonymous univar: %s\n"
    (Jkind.Layout.Const.to_string (LC.univar { name = None } max));
  let g = LC.genvar (S.new_genvar ()) max in
  List.iter
    (fun (name, c) ->
      Printf.printf "has_genvar %s: %b\n" name (Jkind.Layout.Const.has_genvar c))
    [ "genvar & float64", LC.product [g; LC.Static.of_base Float64 max];
      "genvar box", LC.box g max;
      ( "value & float64",
        LC.product
          [LC.Static.of_base Scannable max; LC.Static.of_base Float64 max] ) ]

let () =
  section "addressable";
  (* [addressable] is idempotent, and a box is addressable. *)
  Printf.printf "float64 addressable addressable <= float64 addressable: %s\n"
    (match
       Jkind.Layout.sub
         (Addressable (Addressable (base Float64)))
         (Addressable (base Float64))
     with
    | Equal -> "equal"
    | Less -> "less"
    | Not_le _ -> "not_le");
  Printf.printf "bits8 box addressable = bits8 box: %b\n"
    (Result.is_ok
       (Jkind.equate env
          (kind (Addressable (Box (base Bits8, max))))
          (kind (Box (base Bits8, max)))));
  List.iter
    (fun (name, (l : S.Flat.t L.t)) ->
      Printf.printf "surely addressable %s: %b\n" name
        (Jkind.Layout.is_surely_addressable_flat l))
    [ "float64 addressable", L.Addressable (L.Sort (S.Flat.Base Float64, max));
      "bits8 box", L.Box (L.Sort (S.Flat.Base Bits8, max), max);
      "any", L.Any max ]

let () =
  section "sort variables";
  (* A sort variable can be equated with a product, but [float64] can't. *)
  let v = kind (Sort (var (), max)) in
  let equal =
    Result.is_ok
      (Jkind.equate env (kind (Product [base Scannable; base Scannable])) v)
  in
  Printf.printf "value & value = 's: %b, and then 's is %s\n" equal
    (erase_var_numbers (format env v));
  (* CR-someday lwhite: the components of ['s] have the scannable axes of [any],
     so ['s] is not [value & value] after all. *)
  Printf.printf "value & value = float64: %b\n"
    (Result.is_ok
       (Jkind.equate env
          (kind (Product [base Scannable; base Scannable]))
          (kind (base Float64))));
  (* The contents of a box of a sort variable imply nothing, but the box is
     still below itself. *)
  let v = var () in
  Printf.printf "'s box <= 's box: %b\n"
    (match
       Jkind.Layout.sub (Box (Sort (v, max), max)) (Box (Sort (v, max), max))
     with
    | Equal -> true
    | Less | Not_le _ -> false);
  List.iter
    (fun (name, l) ->
      Printf.printf "format %s: %s\n" name
        (erase_var_numbers
           (to_string (Jkind.Desc.format env) (Jkind.get (kind l)))))
    [ "'s addressable", L.Addressable (Sort (var (), max));
      (* A box is addressable anyway. *)
      "'s box addressable", L.Addressable (L.Box (L.Sort (var (), max), max));
      "'s box non_null", L.Box (L.Sort (var (), max), non_null) ]

let () =
  section "decompose_product";
  (* Only products, possibly addressable, can be decomposed. The components of
     an addressable product are addressable. *)
  List.iter
    (fun (name, l) ->
      Printf.printf "%s: %s\n" name
        (match Jkind.decompose_product env (kind l) with
        | None -> "none"
        | Some jks -> String.concat ", " (List.map layout jks)))
    [ "'s", L.Sort (var (), max);
      "float64", base Float64;
      ( "(float64 & bits8) addressable as a sort",
        L.Sort
          ( Jkind_types.Sort.of_desc
              (Addressable
                 (Jkind_types.Sort.of_desc
                    (Product [S.float64; S.of_base Bits8]))),
            max ) );
      "bits8 box", L.Box (base Bits8, max) ]

let () =
  section "or_null";
  (* [or_null] applies to non-null scannable layouts, making them nullable; its
     inverse applies to nullable scannable layouts. *)
  List.iter
    (fun a ->
      Printf.printf "%s or_null: %s\n" a
        (result (format env)
           (Jkind.apply_or_null_l env (Jkind.disallow_right (annot env a)))))
    ["value_or_null"; "any non_null"; "float64"; "value & value"; "k"];
  List.iter
    (fun (name, jk) ->
      Printf.printf "payload of %s: %s\n" name
        (result (format env)
           (Jkind.apply_or_null_r env (Jkind.disallow_left jk))))
    [ "float64", annot env "float64";
      "value_or_null addressable", kind (Addressable (Sort (S.scannable, max)));
      "k", annot env "k" ];
  Printf.printf "or_null variant of a value_or_null payload: %s\n"
    (result (format env)
       (Jkind.for_or_null_variant env ~payload_type:Predef.type_int
          ~modality:Mode.Modality.Const.id
          ~payload_jkind:(Jkind.disallow_right (annot env "value_or_null"))))

let () =
  section "printing";
  (* A product nested in a product is parenthesized, also when it is a sort. *)
  match
    Jkind.sub_or_error ~type_equal ~context env
      (kind
         (Product
            [ Sort
                ( Jkind_types.Sort.of_desc (Product [S.scannable; S.float64]),
                  max );
              base Bits8 ]))
      (annot env "value")
  with
  | Ok () -> print_endline "ok"
  | Error v -> print_endline (report env v)

let () =
  section "abstract kinds";
  (* An abstract kind may intersect with any layout of the same shape. *)
  Printf.printf "k addressable and any addressable may intersect: %b\n"
    (Jkind.may_have_intersection env
       (annot env "k addressable")
       (annot env "any addressable"))
