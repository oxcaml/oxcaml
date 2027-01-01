(* This program generates [generated_box_unbox_test.ml]. It is run by
   [run_box_unbox_tests.ml], which checks that the generated test is up to
   date, and regenerates it when promoted.

   The generated test checks the [%box] and [%unbox] primitives on a fixed set
   of pairs of boxed/unboxed types, chosen at random. Reading the test helpers
   at the top of the generated file will help to understand the invariants we
   are testing for.

   Each test constructs values at random, using a single [seed]. The generator
   chooses the types with it, and the generated test starts with
   [Random.init seed].

   As a disclaimer, this generation file is mostly unreviewed, but the shape
   of the generated code has been reviewed. *)
(* CR box: Once supported, also generate boxing/unboxing of vectors, masks, and
   products with multiple [inherit] components. *)

let sprintf = Printf.sprintf

let line fmt = Printf.ksprintf print_endline fmt

let sum f l = List.fold_left (fun acc x -> acc + f x) 0 l

(* The number of randomly generated types, not counting the types nested
   inside of them. *)
let num_random_types = 32

(* The nesting depth of randomly generated types *)
let max_depth = 3

(* The only seed, both of this generator and of the generated test. *)
let seed = 0xb0c5

let () = Random.init seed

module Rng = struct
  let int bound = Random.int bound

  let percent p = int 100 < p

  let pick choices = List.nth choices (int (List.length choices))

  (* Pick a choice with probability proportional to its weight. *)
  let weighted choices =
    pick
      (List.concat_map
         (fun (weight, choice) -> List.init weight (fun _ -> choice))
         choices)
end

(* Types that are not products. The generated preamble defines [mk_<helper>]
   and [eq_<helper>] for each of them. *)
module Leaf = struct
  type t =
    (* Values *)
    | Int
    | String
    | Float
    | Int_option
    | Int8
    | Int16
    | Bool
    | Unit
    (* Unboxed numbers with a boxed version *)
    | Float_u
    | Int_u
    | Int8_u
    | Int16_u
    | Bool_u
    | Unit_u
    (* Unboxed numbers without one *)
    | Int32_u
    | Float32_u
    | Int64_u
    | Nativeint_u

  let code = function
    | Int -> "int"
    | String -> "string"
    | Float -> "float"
    | Int_option -> "int option"
    | Int8 -> "int8"
    | Int16 -> "int16"
    | Bool -> "bool"
    | Unit -> "unit"
    | Float_u -> "float#"
    | Int_u -> "int#"
    | Int8_u -> "int8#"
    | Int16_u -> "int16#"
    | Bool_u -> "bool#"
    | Unit_u -> "unit#"
    | Int32_u -> "int32_u"
    | Float32_u -> "float32_u"
    | Int64_u -> "int64_u"
    | Nativeint_u -> "nativeint_u"

  let helper = function
    | Int -> "int"
    | String -> "string"
    | Float -> "float"
    | Int_option -> "int_option"
    | Int8 -> "int8"
    | Int16 -> "int16"
    | Bool -> "bool"
    | Unit -> "unit"
    | Float_u -> "float_u"
    | Int_u -> "int_u"
    | Int8_u -> "int8_u"
    | Int16_u -> "int16_u"
    | Bool_u -> "bool_u"
    | Unit_u -> "unit_u"
    | Int32_u -> "int32_u"
    | Float32_u -> "float32_u"
    | Int64_u -> "int64_u"
    | Nativeint_u -> "nativeint_u"

  (* [boxed t] is [Some b] if [t box = b] *)
  let boxed = function
    | Float_u -> Some Float
    | Int_u -> Some Int
    | Int8_u -> Some Int8
    | Int16_u -> Some Int16
    | Bool_u -> Some Bool
    | Unit_u -> Some Unit
    | Int | String | Float | Int_option | Int8 | Int16 | Bool | Unit
    | Int32_u | Float32_u | Int64_u | Nativeint_u ->
      None

  (* The values used as components of products *)
  let values = [Int; String; Float; Int_option]

  let unboxed_numbers =
    [ Float_u;
      Int_u;
      Int8_u;
      Int16_u;
      Bool_u;
      Unit_u;
      Int32_u;
      Float32_u;
      Int64_u;
      Nativeint_u ]
end

module Type = struct
  (* A type that can be a component of a product: a value or something
     unboxed. A boxed record [t] is represented by its unboxed version [t#];
     likewise a boxed tuple by the unboxed tuple. *)
  type t =
    | Leaf of Leaf.t
    | Unboxed_tuple of
        { id : int;
          components : t list
        }
        (** [pN_u = #(...)], where [pN = (...)] is the boxed tuple *)
    | Unboxed_version of record
        (** [tN#], where [tN = { ... }] is a boxed record *)
    | Unboxed_record of record  (** [uN = #{ ... }] *)

  and record =
    { id : int;
      fields : field list
    }

  and field =
    { label : string;
      modifier : modifier;
      ty : t
    }

  and modifier =
    | Immutable
    | Mutable
    | Inherit  (** only on the sole field of an [Unboxed_record] *)

  (* How the generated code refers to a type: [code] is a type expression,
     and [mk_<helper>] and [eq_<helper>] are functions on that type. *)
  type names =
    { code : string;
      helper : string
    }

  let names ?(helper_suffix = "") ?(code_suffix = helper_suffix) base =
    { code = base ^ code_suffix; helper = base ^ helper_suffix }

  let leaf_names leaf = { code = Leaf.code leaf; helper = Leaf.helper leaf }

  (* The name of the test for a type *)
  let name = function
    | Leaf leaf -> Leaf.helper leaf
    | Unboxed_tuple { id; _ } -> sprintf "p%d" id
    | Unboxed_version { id; _ } -> sprintf "t%d" id
    | Unboxed_record { id; _ } -> sprintf "u%d" id

  let unboxed t =
    match t with
    | Leaf leaf -> leaf_names leaf
    | Unboxed_tuple _ -> names (name t) ~helper_suffix:"_u"
    | Unboxed_version _ -> names (name t) ~helper_suffix:"_u" ~code_suffix:"#"
    | Unboxed_record _ -> names (name t)

  (* [boxed t] is [Some b] if [t box = b] and a [b] can be built directly *)
  let boxed t =
    match t with
    | Leaf leaf -> Option.map leaf_names (Leaf.boxed leaf)
    | Unboxed_tuple _ | Unboxed_version _ -> Some (names (name t))
    | Unboxed_record _ -> None

  (* The number of leaves of a type. Each one is made from its own integer. *)
  let rec size = function
    | Leaf _ -> 1
    | Unboxed_tuple { components; _ } -> sum size components
    | Unboxed_version { fields; _ } | Unboxed_record { fields; _ } ->
      sum (fun field -> size field.ty) fields

  (* A boxed record whose fields are all floats is represented as a flat float
     array, and has no unboxed version. A singleton unboxed record of a float
     counts as a float here. *)
  let rec is_float = function
    | Leaf Float -> true
    | Unboxed_record { fields = [field]; _ } -> is_float field.ty
    | Leaf _ | Unboxed_tuple _ | Unboxed_version _ | Unboxed_record _ -> false
end

(* Random generation of types *)
module Gen = struct
  let next_id = ref 0

  let fresh_id () =
    let id = !next_id in
    incr next_id;
    id

  (* The products generated since the last call to [take_products], most
     recent first. This includes products nested in other products, which are
     registered before the product they are nested in. *)
  let products = ref []

  let register t =
    products := t :: !products;
    t

  let take_products () =
    let taken = List.rev !products in
    products := [];
    taken

  let label id index = sprintf "%c%d" (Char.chr (Char.code 'a' + index)) id

  let leaf () : Type.t =
    Leaf
      (if Rng.percent 40
       then Rng.pick Leaf.values
       else Rng.pick Leaf.unboxed_numbers)

  let record ~mutable_percent tys : Type.record =
    let id = fresh_id () in
    let field index ty : Type.field =
      let modifier : Type.modifier =
        if Rng.percent mutable_percent then Mutable else Immutable
      in
      { label = label id index; modifier; ty }
    in
    { id; fields = List.mapi field tys }

  let inherit_record ty =
    let id = fresh_id () in
    let field : Type.field = { label = label id 0; modifier = Inherit; ty } in
    register (Type.Unboxed_record { id; fields = [field] })

  (* A boxed record with a single field. This is the one case where making the
     field addressable changes how it is boxed. *)
  let singleton_record ty =
    register (Type.Unboxed_version (record ~mutable_percent:50 [ty]))

  (* [depth] bounds how deeply products are nested. *)
  let rec ty ~depth =
    if depth = 0
    then leaf ()
    else
      Rng.weighted
        [ 5, leaf;
          2, unboxed_tuple ~depth;
          1, unboxed_version ~depth;
          1, unboxed_record ~depth;
          1, inherit_record_of_random ~depth ]
        ()

  and components ~depth n = List.init n (fun _ -> ty ~depth:(depth - 1))

  and unboxed_tuple ~depth () =
    let components = components ~depth (2 + Rng.int 2) in
    register (Unboxed_tuple { id = fresh_id (); components })

  and unboxed_version ~depth () =
    let tys = components ~depth (1 + Rng.int 4) in
    if List.for_all Type.is_float tys
    then unboxed_version ~depth ()
    else register (Unboxed_version (record ~mutable_percent:30 tys))

  and unboxed_record ~depth () =
    let tys = components ~depth (1 + Rng.int 3) in
    register (Unboxed_record (record ~mutable_percent:0 tys))

  and inherit_record_of_random ~depth () =
    inherit_record (ty ~depth:(depth - 1))

  let product ~depth =
    Rng.weighted
      [ 4, unboxed_version ~depth;
        2, unboxed_tuple ~depth;
        1, unboxed_record ~depth;
        1, inherit_record_of_random ~depth ]
      ()
end

(* Printing of generated code, breaking lines only when needed *)
module Print = struct
  let width = 80

  let fits s = String.length s <= width

  let flat ~opening ~sep ~closing l =
    opening ^ String.concat (sep ^ " ") l ^ closing

  (* Print the items of [l] between [opening] and [closing], on one line if
     they fit and on one line each otherwise. *)
  let items ~indent ~opening ~sep ~closing l =
    let pad = String.make indent ' ' in
    let one_line = pad ^ flat ~opening ~sep ~closing l in
    if fits one_line
    then line "%s" one_line
    else
      let last = List.length l - 1 in
      List.iteri
        (fun i item ->
          let opening =
            if i = 0 then opening else String.make (String.length opening) ' '
          in
          line "%s%s%s%s" pad opening item (if i = last then closing else sep))
        l

  (* Print [head] followed by the items of [l], on the same line if they
     fit. *)
  let definition head ~opening ~sep ~closing l =
    let one_line = head ^ " " ^ flat ~opening ~sep ~closing l in
    if fits one_line
    then line "%s" one_line
    else (
      line "%s" head;
      items ~indent:2 ~opening ~sep ~closing l)
end

(* The declaration of each product, with a function [mk_<helper>] making one
   from an integer and a function [eq_<helper>] comparing two of them, for
   both the unboxed type and (if it has one) its boxed version. *)
module Define = struct
  let code ty = (Type.unboxed ty).code

  let helper ty = (Type.unboxed ty).helper

  (* Expressions making each component from the integer [i]. Each leaf gets a
     different integer, to tell apart components of the same type. *)
  let mk_components tys =
    let _, exprs =
      List.fold_left_map
        (fun offset ty ->
          let arg = if offset = 0 then "i" else sprintf "(i + %d)" offset in
          offset + Type.size ty, sprintf "mk_%s %s" (helper ty) arg)
        0 tys
    in
    exprs

  let mk_head (names : Type.names) =
    sprintf "let mk_%s i : %s =" names.helper names.code

  (* Equality takes local arguments so that it can also be used on boxes that
     are allocated on the stack, and on what we unbox from them. *)
  let eq_head (names : Type.names) =
    sprintf "let eq_%s (x : %s @ local) (y : %s @ local) =" names.helper
      names.code names.code

  (* Print the body of a function that is a conjunction of [conditions]. *)
  let conjunction conditions =
    let one_line = "  " ^ String.concat " && " conditions in
    if Print.fits one_line
    then line "%s" one_line
    else
      List.iteri
        (fun i condition ->
          line "  %s%s" (if i = 0 then "" else "&& ") condition)
        conditions

  let tuple (names : Type.names) ~hash tys =
    let opening = hash ^ "(" in
    Print.definition
      (sprintf "type %s =" names.code)
      ~opening:(if String.equal hash "" then "" else opening)
      ~sep:" *"
      ~closing:(if String.equal hash "" then "" else ")")
      (List.map code tys);
    Print.definition (mk_head names) ~opening ~sep:"," ~closing:")"
      (mk_components tys);
    let pattern var =
      Print.flat ~opening ~sep:"," ~closing:")"
        (List.mapi (fun i _ -> sprintf "%s%d" var i) tys)
    in
    line "%s" (eq_head names);
    line "  let %s = x in" (pattern "x");
    line "  let %s = y in" (pattern "y");
    conjunction
      (List.mapi (fun i ty -> sprintf "eq_%s x%d y%d" (helper ty) i i) tys)

  let modifier : Type.modifier -> string = function
    | Immutable -> ""
    | Mutable -> "mutable "
    | Inherit -> "inherit "

  let record (names : Type.names) ~hash ~declare (r : Type.record) =
    let opening = hash ^ "{ " in
    let fields f = List.map f r.fields in
    if declare
    then
      Print.definition
        (sprintf "type %s =" names.code)
        ~opening ~sep:";" ~closing:" }"
        (fields (fun field ->
             sprintf "%s%s : %s" (modifier field.modifier) field.label
               (code field.ty)));
    Print.definition (mk_head names) ~opening ~sep:";" ~closing:" }"
      (List.map2
         (fun (field : Type.field) expr -> sprintf "%s = %s" field.label expr)
         r.fields
         (mk_components (fields (fun field -> field.ty))));
    line "%s" (eq_head names);
    conjunction
      (fields (fun field ->
           sprintf "eq_%s x.%s%s y.%s%s" (helper field.ty) hash field.label hash
             field.label))

  let product (t : Type.t) =
    let unboxed = Type.unboxed t in
    let boxed = Type.names (Type.name t) in
    match t with
    | Leaf _ -> ()
    | Unboxed_tuple { components; _ } ->
      tuple unboxed ~hash:"#" components;
      tuple boxed ~hash:"" components
    | Unboxed_version r ->
      record boxed ~hash:"" ~declare:true r;
      record unboxed ~hash:"#" ~declare:false r
    | Unboxed_record r -> record unboxed ~hash:"#" ~declare:true r
end

(* The tests of each type: a call to one of the test helpers of the generated
   preamble, which describes their arguments. *)
module Test = struct
  (* Print the argument [~label:(fun params -> body)]. *)
  let closure ?(bindings = []) label params body =
    let one_line =
      sprintf "    ~%s:(fun %s -> %s)" label params
        (String.concat " " (bindings @ [body]))
    in
    if Print.fits one_line
    then line "%s" one_line
    else (
      line "    ~%s:(fun %s ->" label params;
      List.iter (line "      %s") bindings;
      line "      %s)" body)

  (* The arguments that box and unbox at the type [u], and that construct
     and read a [u inh] *)
  let boxing (u : Type.names) =
    let mk_u = sprintf "(mk_%s i)" u.helper in
    closure "box_u" "i" ("box " ^ mk_u);
    closure "box_u_local" "i" ("exclave_ box " ^ mk_u);
    (* [b] may be local, so the comparison must not be a tail call. *)
    closure "unbox_is_u" "b i"
      (sprintf "eq_%s (unbox b) %s [@nontail]" u.helper mk_u);
    closure "inherit_u" "i" (sprintf "{ a = %s }" mk_u);
    closure "inherit_is_u" "r i"
      ~bindings:["let { a } = r in"; sprintf "let u = mk_%s i in" u.helper]
      (sprintf "eq_%s a u && eq_%s r.a u" u.helper u.helper)

  (* The test of an unboxed type [u] whose boxed version [b] can be built
     directly *)
  let pair ~(u : Type.names) ~(b : Type.names) =
    line "  test_pair %S ~mk_b:mk_%s ~eq_b:eq_%s" u.code b.helper b.helper;
    boxing u;
    closure "rebox" "b" (sprintf "box (unbox b : %s)" u.code)

  (* The test of an unboxed type [u] such that [u box] is abstract *)
  let abstract ~(u : Type.names) =
    line "  test_abstract %S" u.code;
    boxing u

  let test t =
    let u = Type.unboxed t in
    line "let () =";
    match Type.boxed t with Some b -> pair ~u ~b | None -> abstract ~u
end

let header =
  {|(* TEST
 include stdlib_stable;
 include stdlib_upstream_compatible;
 flags = "-extension layouts_alpha";
 flambda2;
 {
   native;
 }{
   flags = "-extension layouts_alpha -O3";
   native;
 }{
   bytecode;
 }
*)

(* This file is generated by [generate_box_unbox_tests.ml], which describes
   what is tested. Do not edit it by hand: to regenerate it, run

     make promote-one TEST=typing-layouts-box/run_box_unbox_tests.ml *)

open Stdlib_stable
open Stdlib_upstream_compatible

external box : ('a : any). ('a[@local_opt]) -> ('a box[@local_opt]) = "%box"
[@@layout_poly]

external unbox : ('a : any). ('a box[@local_opt]) -> ('a[@local_opt])
  = "%unbox"
[@@layout_poly]

external globalize : 'a @ local -> 'a = "%obj_dup"

(* A boxed record whose only field is [inherit] is like a nominal version of
   [box], without the type equalities. *)
type ('a : any) inh = { inherit a : 'a }
|}

let harness =
  {|(* Test harness *)

let check name what ok = if not ok then failwith (name ^ ": failed " ^ what)

(* Prevents the optimizer from simplifying [unbox (box x)]. *)
external hide : ('a : value_or_null).
  ('a[@local_opt]) -> ('a[@local_opt]) = "%opaque"

(* [inh] is conservatively [value_or_null]. Today, we never use [null] in a
   boxed representation, so this is safe. *)
external repr : ('a : value_or_null). 'a -> Obj.t = "%obj_magic"
external magic : ('a : value_or_null) ('b : value_or_null). 'a -> 'b
  = "%obj_magic"

(* The number of random inputs that each test runs on *)
let num_draws = 100

(* Moves the values allocated so far to the major heap, which checks that
   the GC can scan them. Compacting also moves them within the major heap, but
   is much slower, so we only do it on the first draw of each test. *)
let collect draw = if draw = 0 then Gc.compact () else Gc.minor ()

(* Whether two values are the same immediate, or blocks with the same header.
   Polymorphic comparison cannot be used for this, as it raises on mixed
   blocks. *)
let same_shape (a : Obj.t) (b : Obj.t) =
  if Obj.is_int a || Obj.is_int b
  then a == b
  else
    Obj.tag a = Obj.tag b
    && Obj.size a = Obj.size b
    && Obj.Uniform_or_mixed.(repr (of_block a) = repr (of_block b))

(* Checks that [{ a = u } : u inh] is laid out like [box u]: they have the same
   shape, and reading either one as the other gives back [u]. *)
let check_inherit name ~boxed ~inherit_u ~inherit_is_u ~unbox_is_u i =
  let r = inherit_u i in
  check name "{ a = u } has the shape of box u"
    (same_shape (repr r) (repr boxed));
  check name "{ a = u }.a = u" (inherit_is_u (hide r) i);
  (* magic, since we don't have type equalities for [inh] *)
  check name "(box u).a = u" (inherit_is_u (magic (hide boxed)) i);
  check name "unbox { a = u } = u" (unbox_is_u (magic (hide r)) i)

(* Checks that boxing and unboxing are inverses, that boxing/unboxing is
   the same as constructing the boxed/unboxed version directly, and that
   [inh] is laid out like [box]. *)
let test_pair name ~mk_b ~(eq_b : 'b @ local -> 'b @ local -> bool) ~box_u
    ~(box_u_local : int -> 'b @ local)
    ~(unbox_is_u : 'b @ local -> int -> bool) ~rebox ~inherit_u ~inherit_is_u
    =
  for draw = 0 to num_draws - 1 do
    let i = Random.bits () in
    let b = mk_b i in
    let boxed = hide (box_u i) in
    collect draw;
    check name "box u = b" (eq_b boxed b);
    check name "box u has the shape of b"
      (same_shape (repr boxed) (repr b));
    check name "unbox b = u" (unbox_is_u (hide b) i);
    check name "unbox (box u) = u" (unbox_is_u boxed i);
    check_inherit name ~boxed ~inherit_u ~inherit_is_u ~unbox_is_u i;
    check name "{ a = u } = b" (eq_b (magic (hide (inherit_u i))) b);
    check name "unbox (box b) = b" (eq_b (unbox (hide (box b))) b);
    check_inherit (name ^ " box") ~boxed:(hide (box b))
      ~inherit_u:(fun _ -> { a = b })
      ~inherit_is_u:(fun r _ -> let { a } = r in eq_b a b && eq_b r.a b)
      ~unbox_is_u:(fun r _ -> eq_b (unbox r) b)
      i;
    check name "box (unbox b) = b" (eq_b (rebox (hide b)) b);
    let boxed @ local = hide (box_u_local i) in
    check name "local: box u = b" (eq_b boxed b);
    check name "local: unbox (box u) = u" (unbox_is_u boxed i);
    let boxed_b @ local = hide (box b) in
    check name "local: unbox (box b) = b" (eq_b (unbox boxed_b) b)
  done

(* Test that boxing followed by unboxing is the identity, and that [inh] is
   laid out like [box]. This is the most we can test for a type that cannot
   be unboxed or constructed directly. *)
let test_abstract name ~box_u ~(box_u_local : int -> 'ub @ local)
    ~(unbox_is_u : 'ub @ local -> int -> bool) ~inherit_u ~inherit_is_u =
  for draw = 0 to num_draws - 1 do
    let i = Random.bits () in
    let boxed = hide (box_u i) in
    collect draw;
    check name "unbox (box u) = u" (unbox_is_u boxed i);
    check_inherit name ~boxed ~inherit_u ~inherit_is_u ~unbox_is_u i;
    let boxed @ local = hide (box_u_local i) in
    check name "local: unbox (box u) = u" (unbox_is_u boxed i)
  done

(* Spread a small integer over the integers, so that the numbers made from it
   vary in sign and use their high bits. *)
let spread i = (i + 1) * 0x2545F491 * 0x4F6CDD1D

let mk_int i = spread i
let mk_string i = string_of_int i
let mk_float i = Float.of_int ((spread i land 0xffff) - 0x8000) /. 16.
let mk_int_option i = if i mod 3 = 0 then None else Some (spread i)
let mk_int8 i = Int8.of_int (spread i)
let mk_int16 i = Int16.of_int (spread i)
let mk_bool i = spread i < 0
let mk_unit (_ : int) = ()
let mk_int32 i = Int32.of_int (spread i)
let mk_float32 i = Float32.of_float (mk_float i)
let mk_int64 i = Int64.mul (Int64.of_int (spread i)) 0x9E3779B97F4A7C15L
let mk_nativeint i = Nativeint.mul (Nativeint.of_int (spread i)) 0x9E3779B9n

let mk_float_u i = Float_u.of_float (mk_float i)
let mk_int_u i = Int_u.of_int (mk_int i)
let mk_int8_u i = Int8_u.of_int8 (mk_int8 i)
let mk_int16_u i = Int16_u.of_int16 (mk_int16 i)
let mk_bool_u i = if mk_bool i then #true else #false
let mk_unit_u (_ : int) = #()
let mk_int32_u i = Int32_u.of_int32 (mk_int32 i)
let mk_float32_u i = Float32_u.of_float32 (mk_float32 i)
let mk_int64_u i = Int64_u.of_int64 (mk_int64 i)
let mk_nativeint_u i = Nativeint_u.of_nativeint (mk_nativeint i)

(* Equality takes local arguments, so that it can be used on what we read
   from boxes allocated on the stack. *)
let eq_int (x : int @ local) (y : int @ local) = x = y
let eq_string (x : string @ local) (y : string @ local) =
  String.equal (globalize x) (globalize y)
let eq_float (x : float @ local) (y : float @ local) =
  Float.equal (globalize x) (globalize y)
let eq_int_option (x : int option @ local) (y : int option @ local) =
  match x, y with
  | None, None -> true
  | Some x, Some y -> eq_int x y
  | None, Some _ | Some _, None -> false
let eq_int8 (x : Int8.t @ local) (y : Int8.t @ local) = Int8.equal x y
let eq_int16 (x : Int16.t @ local) (y : Int16.t @ local) = Int16.equal x y
let eq_bool (x : bool @ local) (y : bool @ local) = Bool.equal x y
let eq_unit (_ : unit @ local) (_ : unit @ local) = true

let bool_of_bool_u = function #true -> true | #false -> false

let eq_float_u x y = Float_u.equal x y
let eq_int_u x y = Int_u.equal x y
let eq_int8_u x y = Int8_u.equal x y
let eq_int16_u x y = Int16_u.equal x y
let eq_bool_u x y = Bool.equal (bool_of_bool_u x) (bool_of_bool_u y)
let eq_unit_u (_ : unit#) (_ : unit#) = true
let eq_int32_u x y = Int32_u.equal x y
let eq_float32_u x y = Float32_u.equal x y
let eq_int64_u x y = Int64_u.equal x y
let eq_nativeint_u x y = Nativeint_u.equal x y|}

(* Define and test each of [products] *)
let test_products title products =
  line "";
  line "(* %s *)" title;
  List.iter
    (fun t ->
      line "";
      Define.product t;
      line "";
      Test.test t)
    products

let () =
  let leaves =
    List.map (fun leaf -> Type.Leaf leaf) Leaf.(values @ unboxed_numbers)
  in
  List.iter
    (fun leaf ->
      if not (Type.is_float leaf)
      then ignore (Gen.singleton_record leaf : Type.t))
    leaves;
  let singleton_records = Gen.take_products () in
  for _ = 1 to num_random_types do
    ignore (Gen.product ~depth:max_depth : Type.t)
  done;
  let random_products = Gen.take_products () in
  print_string header;
  line "";
  line "(* The only seed. The generator also chooses the types with it. *)";
  line "let () = Random.init %#x" seed;
  line "";
  print_endline harness;
  line "";
  line "(* Unboxed numbers *)";
  List.iter
    (fun leaf ->
      line "";
      Test.test (Leaf leaf))
    Leaf.unboxed_numbers;
  test_products "Boxed records with a single field" singleton_records;
  test_products "Random products" random_products
