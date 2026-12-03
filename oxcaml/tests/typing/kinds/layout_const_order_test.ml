(* Not from an existing test: written for code of [Jkind_types] that the type
   checker doesn't reach. [Layout.Const.less_or_equal] has no callers in the
   compiler, and [Sort.get_level] and [Sort.constrain_addressable] are only
   called on the sorts of type variables and record fields. *)

module S = Jkind_types.Sort
module L = Jkind_types.Layout
module C = L.Const
module SA = Jkind_types.Scannable_axes

let le_result : Misc.Le_result.t -> string = function
  | Less -> "less"
  | Equal -> "equal"
  | Not_le -> "not_le"

let max = SA.max

let value = SA.value_axes

let scannable = C.Static.of_base Scannable max

let scannable_value = C.Static.of_base Scannable value

let float64 = C.Static.of_base Float64 max

let univar_l = C.univar { name = Some "l" } max

let univar_m = C.univar { name = Some "m" } max

let genvar1 = S.new_genvar ()

let genvar2 = S.new_genvar ()

let order name c1 c2 =
  Printf.printf "%s: %s\n" name (le_result (C.less_or_equal c1 c2))

let () =
  print_endline "== Layout.Const.less_or_equal";
  let addr_any = C.addressable (C.any max) in
  let addr_univar = C.addressable univar_l in
  order "addressable any, addressable any" addr_any addr_any;
  order "addressable univar, any" addr_univar (C.any max);
  order "addressable univar, scannable" addr_univar scannable;
  order "addressable univar, univar" addr_univar univar_l;
  order "scannable, addressable univar" scannable addr_univar;
  order "univar, addressable any" univar_l addr_any;
  let box = C.box float64 max in
  order "box, box" box box;
  order "box, scannable" box scannable;
  order "box, any" box (C.any max);
  order "box, float64" box float64;
  order "float64, box" float64 box;
  order "any, any" (C.any value) (C.any max);
  order "scannable, any" scannable_value (C.any max);
  order "scannable, any with smaller axes" scannable (C.any value);
  order "genvar, any" (C.genvar genvar1 value) (C.any max);
  order "float64, any" float64 (C.any max);
  order "any, float64" (C.any max) float64;
  order "scannable, scannable" scannable_value scannable;
  order "float64, float64" float64 float64;
  order "float64, scannable" float64 scannable;
  order "products of the same length"
    (C.product [float64; scannable_value])
    (C.product [float64; scannable]);
  order "products of different lengths"
    (C.product [float64; float64])
    (C.product [float64; float64; float64]);
  order "the same univar" univar_l univar_l;
  order "different univars" univar_l univar_m;
  order "the same genvar" (C.genvar genvar1 value) (C.genvar genvar1 max);
  order "different genvars" (C.genvar genvar1 max) (C.genvar genvar2 max);
  order "genvar, float64" (C.genvar genvar1 max) float64

let level s =
  let l = S.get_level s in
  if l = Btype.generic_level then "generic" else string_of_int l

let () =
  print_endline "== Sort.get_level";
  let snap = Btype.snapshot () in
  let v = S.of_var (S.proto_new_var ~level:3) in
  let w = S.of_var (S.proto_new_var ~level:5) in
  Printf.printf "base: %s\n" (level S.float64);
  Printf.printf "univar: %s\n" (level (S.of_desc (Univar { name = None })));
  Printf.printf "product: %s\n" (level (S.of_desc (Product [S.float64; v; w])));
  Printf.printf "addressable: %s\n" (level (S.of_desc (Addressable w)));
  ignore (S.equate ~allow_mutation:true v S.float64);
  Printf.printf "filled variable: %s\n" (level v);
  Btype.backtrack snap

let () =
  print_endline "== Sort.constrain_addressable";
  let ok s =
    match S.constrain_addressable ~allow_mutation:false s with
    | Ok () -> "ok"
    | Error _ -> "error"
  in
  Printf.printf "product of scannable and float64: %s\n"
    (ok (S.of_desc (Product [S.scannable; S.float64])));
  Printf.printf "product of scannable and void: %s\n"
    (ok (S.of_desc (Product [S.scannable; S.void])))
