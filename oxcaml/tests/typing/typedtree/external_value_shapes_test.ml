(* The runtime shapes of the arguments and results of external functions
   ([Vicuna_traverse_typed_tree], which the compiler uses to write them in .cms
   files). Each line is an external declared below, named after what it shows,
   with the shapes of its arguments and of its result: "imm" is an immediate,
   "*" any value, "block[t](...)" a block with tag [t] and the given fields, "a
   ∨ b" either. Compiler primitives (["%..."]) aren't extracted, and nor are
   externals whose types Vicuna doesn't support (e.g. mixed records): those are
   listed at the end. *)

open Typedtree_samples

let src =
  {|
type abstract
type variant = A | B of int | C of float * string | D
type constant = E | F
type record = { a : int; b : string }
type float_record = { x : float; y : float }
type ufloat_record = { u : float#; v : float# } [@@represent_as_float_array]
type mixed_record = { m : int; n : float# }
type single_unboxed_product = #{ p : string }
type unboxed_product = #{ q : int; r : int }
type unboxed_strings = #{ s : string; t : string }
type inline = I of { i : int; j : string } | J
type 'a param = P of 'a
type ext = ..
module type S = sig end
type poly_field = { f : 'a. 'a -> 'a }
type ('a : any) any_record = { any : 'a }

external immediates : int -> char -> unit -> bool -> int = "immediates"
external boxed_numbers : float -> int32 -> int64 -> nativeint -> float
  = "boxed_numbers"
external strings : string -> bytes -> string = "strings"
external exceptions : exn -> unit = "exceptions"
external float_arrays : floatarray -> float array -> float iarray -> unit
  = "float_arrays"
external arrays : int array -> string array -> int lazy_t array -> unit
  = "arrays"
external poly_array : 'a array -> 'a = "poly_array"
external nested_arrays : int array array array -> unit = "nested_arrays"
external abstract_array : abstract array -> record array -> unit
  = "abstract_array"
external variants : variant -> constant -> unit = "variants"
external boxed_record : record -> unit = "boxed_record"
external float_record : float_record -> unit = "float_record"
external ufloat_record : ufloat_record -> unit = "ufloat_record"
external mixed : mixed_record -> unit = "mixed"
external unboxed_products : single_unboxed_product -> unit = "unboxed_products"
external unboxed_product : (unboxed_product [@unpacked]) -> unit
  = "unboxed_product_byte" "unboxed_product"
external inline_records : inline -> unit = "inline_records"
external params : int param -> unit = "params"
external extensible : ext -> unit = "extensible"
external or_null : int or_null -> unit = "or_null"
external tuples : int * string -> unit = "tuples"
external poly_variants : [ `A | `B ] -> [ `C of int ] -> unit
  = "poly_variants"
external others : (int -> int) -> < m : int > -> (module S) -> 'a -> abstract
  = "others"
external optional : ?x:int -> unit -> unit = "optional"
external call_pos : call_pos:[%call_pos] -> unit -> unit = "call_pos"
external polymorphic : 'a. 'a -> 'a = "polymorphic"
external unboxed_tuple : (#(int * int) [@unpacked]) -> unit
  = "unboxed_tuple_byte" "unboxed_tuple"
external noalloc : int -> int = "noalloc" [@@noalloc]
external byte_and_native : int -> int = "byte_and_native" "native"
external old_noalloc : int -> int = "old_noalloc" "noalloc"
external old_noalloc_native : int -> int = "old_noalloc_native" "noalloc" "n"
external old_float : float -> float = "old_float" "n" "float"
external old_noalloc_float : float -> float
  = "old_noalloc_float" "noalloc" "n" "float"
external primitive : 'a -> 'a = "%identity"
external poly_field : poly_field -> unit = "poly_field"
external closure_array : (int -> int) array -> unit = "closure_array"
(* Vicuna only looks at types up to a fixed depth: deeper, any value. *)
external deep_arrays : int array array array array -> unit = "deep_arrays"
external deep_params : int param param param param -> unit = "deep_params"
external deep_tuples : 'a * ('a * ('a * ('a * 'a))) -> unit = "deep_tuples"
external deep_unboxed_product_array :
  int * (int * unboxed_strings array) -> unit
  = "deep_unboxed_product_array"
external of_kind : (type : value) -> unit = "of_kind"
external quote : <[ int ]> expr -> unit = "quote"
external eval : int eval -> unit = "eval"
external box : int box -> unit = "box"
external repr : ((repr_ 'a). 'a -> 'a) -> unit = "repr"
external any_record : int any_record -> unit = "any_record"
module M = struct
  external in_submodule : int -> int = "in_submodule"
end
|}

(* The shapes of float arrays depend on whether they are flat: those of the
   externals that have them are checked against both, so that the output doesn't
   depend on the configuration. *)
let float_array_shapes =
  [ ( "float_arrays",
      "args(float_array; float_array; float_array) -> imm",
      "args(float_array; array(double); array(double)) -> imm" );
    ( "poly_array",
      "args(float_array \u{2228} array(*)) -> *",
      "args(array(*)) -> *" );
    ( "abstract_array",
      "args(float_array \u{2228} array(*); array(block[0](imm; string))) -> imm",
      "args(array(*); array(block[0](imm; string))) -> imm" );
    ( "deep_unboxed_product_array",
      "args(block[0](imm; block[0](imm; float_array \u{2228} array(*)))) -> imm",
      "args(block[0](imm; block[0](imm; array(*)))) -> imm" );
    ( "missing",
      "args(*; float_array \u{2228} array(*)) -> imm",
      "args(*; array(*)) -> imm" ) ]

let print_shapes version extfuns =
  Format.asprintf "%a" Vicuna_value_shapes.print_extfuns_readable
    { Vicuna_value_shapes.version; extfuns }
  |> String.split_on_char '\n'
  |> List.iter (fun line ->
      let name, shapes =
        match String.index_opt line ':' with
        | Some i ->
          ( String.sub line 0 i,
            String.sub line (i + 2) (String.length line - i - 2) )
        | None -> "", ""
      in
      match List.find_opt (fun (n, _, _) -> n = name) float_array_shapes with
      | Some (_, flat, not_flat) ->
        if shapes = if Config.flat_float_array then flat else not_flat
        then
          Printf.printf "%s: %s with flat float arrays, %s without\n" name flat
            not_flat
        else Printf.printf "%s: unexpected %s\n" name shapes
      | None -> print_endline line)

let () =
  let str =
    try type_impl src
    with exn ->
      print_error "" exn;
      exit 1
  in
  let extfuns =
    List.rev (Vicuna_traverse_typed_tree.extract_from_typed_tree str)
  in
  print_shapes "test" extfuns;
  let extracted =
    List.map (fun (f : Vicuna_value_shapes.extfun) -> f.name) extfuns
  in
  List.iter
    (fun (item : Typedtree.structure_item) ->
      match item.str_desc with
      | Tstr_primitive { val_prim = name :: _; _ }
        when not (String.starts_with ~prefix:"%" name || List.mem name extracted)
        ->
        Printf.printf "unsupported: %s\n" name
      | _ -> ())
    str.str_items

(* The types of a .cmi file that is missing when the shapes are extracted (as
   with a missing -I option) can be any value. *)
let () =
  let dir = Filename.temp_dir "external_value_shapes" "" in
  let cmi = Filename.concat dir "missing.cmi" in
  let name = Compilation_unit.Name.of_string "Missing" in
  let cmi_impl = Compilation_unit.create Compilation_unit.Prefix.empty name in
  let _, sg, _, _, _, _ =
    Typemod.type_structure (Lazy.force Env.initial) (parse_impl "type t")
  in
  ignore
    (Env.save_signature ~alerts:Misc.Stdlib.String.Map.empty
       (sg, Mode.Staticity.Dynamic)
       name
       (Normal { cmi_impl; cmi_arg_signature = None })
       (Unit_info.Artifact.from_filename
          ~for_pack_prefix:Compilation_unit.Prefix.empty cmi));
  Load_path.add_dir { visibility = Visible; cmx_guaranteed = false } dir;
  let src =
    {|external missing : Missing.t -> Missing.t array -> unit = "missing"|}
  in
  let str =
    try type_impl src
    with exn ->
      print_error src exn;
      exit 1
  in
  Sys.remove cmi;
  Sys.rmdir dir;
  Load_path.remove_dir dir;
  Env.reset_cache ~preserve_persistent_env:false;
  Envaux.reset_cache ~preserve_persistent_env:false;
  let extfuns = Vicuna_traverse_typed_tree.extract_from_typed_tree str in
  print_shapes "missing cmi" extfuns
