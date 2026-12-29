(* TEST
 flags = "-I ${ocamlsrcdir}/toplevel -I ${ocamlsrcdir}/typing -I ${ocamlsrcdir}/parsing -I ${ocamlsrcdir}/utils";
 {
   expect;
 }{
   flags += " -no-ikinds";
   expect;
 }
*)

(* Each case declares a type named [probe] or, where it needs an expression,
   binds a value named [probe] in a local function, and then prints a table
   for [probe]: what [Ctype.crossing_of_ty] says it crosses at least, with
   [At_least_crosses], and what it crosses at most, with [At_most_crosses], in
   addition to that, and what it does not cross even at most.

   The test runs with and without [-no-ikinds]; the results should be the
   same. *)

module Probe = struct
  (* The type named [probe] in the toplevel's environment, and that
     environment. *)
  let of_type () =
    let env = !Toploop.toplevel_env in
    let path, decl = Env.find_type_by_name (Longident.Lident "probe") env in
    (* [probe] may have parameters and the query needs a type, not a type
       constructor, so it is applied to the declaration's own parameters
       (['a probe] as declared). *)
    let apply_to_params () = Ctype.newconstr path decl.type_params in
    (* Under [-principal] a freshly built type counts as not principal, and the
       crossing query then gives its worst case instead of the type's real
       answer. Generalizing makes it count as principal, as a declared type
       does. *)
    let ty =
      Ctype.with_local_level_generalize ~before_generalize:ignore
        apply_to_params
    in
    env, ty

  (* Types that exist only inside an expression (a GADT equation, an
     existential, a type not yet principal) are probed by a value named [probe]
     bound in a function, found in the typed tree the toplevel saved for the
     phrase. No top-level value may be named [probe], as every expression sees
     it. *)
  let of_value () : (Env.t * Types.type_expr) option =
    let found = ref None in
    let expr self (e : Typedtree.expression) =
      (match Env.find_value_by_name (Longident.Lident "probe") e.exp_env with
      | _, vd when Option.is_none !found ->
        found := Some (e.exp_env, vd.val_type)
      | _ | (exception Not_found) -> ());
      Tast_iterator.default_iterator.expr self e
    in
    let it = { Tast_iterator.default_iterator with expr } in
    (match Cmt_format.get_saved_types () with
    | Cmt_format.Partial_structure s :: _ -> it.structure it s
    | _ -> ());
    !found

  (* The probe of the current phrase: the value named [probe] if there is one,
     else the type named [probe]. *)
  let current () = match of_value () with Some p -> p | None -> of_type ()
end

module Crossing_results = struct
  type t =
    { at_least : Mode.Crossing.t;
      at_most : Mode.Crossing.t
    }

  let of_probe (env, ty) =
    let crossing approximation_mode =
      Ctype.crossing_of_ty env ~approximation_mode ty
    in
    { at_least = crossing At_least_crosses; at_most = crossing At_most_crosses }

  (* Check [At_least_crosses] result is a subset of [At_most_crosses] result. *)
  let is_valid t = Mode.Crossing.le t.at_most t.at_least
end

module Crossing_table = struct
  (* The table has three columns: the axes crossed at least, those crossed at
     most in addition, and those not crossed even at most. Each axis is in one
     column, except that an axis crossed only part of the way shows the mode it
     crosses to, e.g. [contention(shared)], and is also in the second column if
     it may be crossed further. *)

  module Cell = struct
    type t =
      | Cell :
          { axis : 'a Mode.Crossing.Axis.t;
            crossing : 'a
          }
          -> t

    let is_partial_crossing (Cell { axis; crossing }) =
      let open Mode.Crossing.Per_axis in
      (* Neither the full crossing nor none. *)
      not (le axis crossing (min axis) || le axis (max axis) crossing)

    (* The axis name, with the mode it crosses to if it crosses only part of the
       way. *)
    let to_string (Cell { axis; crossing } as cell) =
      let (Mode.With_regionality.Axis.P ax) =
        Mode.Modality.Axis.to_value
          (Mode.Crossing.Axis.to_modality (Mode.Crossing.Axis.P axis))
      in
      let name = Format_doc.asprintf "%a" Mode.With_regionality.Axis.print ax in
      if is_partial_crossing cell
      then
        Format_doc.asprintf "%s(%a)" name
          (Mode.Crossing.Per_axis.print axis)
          crossing
      else name
  end

  type t =
    { crossed_at_least : Cell.t list;
      crossed_at_most_also : Cell.t list;
      not_crossed : Cell.t list
    }

  let of_results (results : Crossing_results.t) =
    let open Mode.Crossing in
    List.fold_right
      (fun ax t ->
        let (Axis.P a) = Axis.of_modality (Mode.Modality.Axis.of_value ax) in
        let least = proj a results.at_least in
        let most = proj a results.at_most in
        let crosses crossing = not (Per_axis.le a (Per_axis.max a) crossing) in
        let add_if cond crossing cells =
          if cond then Cell.Cell { axis = a; crossing } :: cells else cells
        in
        { crossed_at_least = add_if (crosses least) least t.crossed_at_least;
          crossed_at_most_also =
            add_if (not (Per_axis.le a least most)) most t.crossed_at_most_also;
          not_crossed = add_if (not (crosses most)) most t.not_crossed
        })
      Mode.With_regionality.Axis.all
      { crossed_at_least = []; crossed_at_most_also = []; not_crossed = [] }

  let print t =
    let column header cells =
      header, [String.concat "\n" (List.map Cell.to_string cells)]
    in
    Format.printf "@.%a@?" Misc.pp_table
      [ column "at least crosses" t.crossed_at_least;
        column "at most also crosses" t.crossed_at_most_also;
        column "does not cross" t.not_crossed ]
end

let test_probe_crossing () =
  let crossings_result = Crossing_results.of_probe (Probe.current ()) in
  assert (Crossing_results.is_valid crossings_result);
  Crossing_table.print (Crossing_table.of_results crossings_result)

[%%expect{|
module Probe :
  sig
    val of_type : unit -> Env.t * Types.type_expr
    val of_value : unit -> (Env.t * Types.type_expr) option
    val current : unit -> Env.t * Types.type_expr
  end
module Crossing_results :
  sig
    type t = { at_least : Mode.Crossing.t; at_most : Mode.Crossing.t; }
    val of_probe : Env.t * Types.type_expr -> t
    val is_valid : t -> bool
  end
module Crossing_table :
  sig
    module Cell :
      sig
        type t =
            Cell : { axis : 'a Mode.Crossing.Axis.t; crossing : 'a; } -> t
        val is_partial_crossing : t -> bool
        val to_string : t -> string
      end
    type t = {
      crossed_at_least : Cell.t list;
      crossed_at_most_also : Cell.t list;
      not_crossed : Cell.t list;
    }
    val of_results : Crossing_results.t -> t
    val print : t -> unit
  end
val test_probe_crossing : unit -> unit = <fun>
|}]

(******************************* Exactly known ********************************)
(* These should have nothing under "at most also crosses". *)

(* Built-in boxed types such as [float], [int64] and [string] do not cross
   locality: the box may be on the stack, so a local value must not be used as
   global. They also do not cross uniqueness or staticity. *)
type probe = float

let () = test_probe_crossing ()

[%%expect{|
type probe = float

|----------------------------------------------------------|
| at least crosses | at most also crosses | does not cross |
|----------------------------------------------------------|
| forkable         |                      | locality       |
| yielding         |                      | uniqueness     |
| linearity        |                      | staticity      |
| statefulness     |                      |                |
| visibility       |                      |                |
| portability      |                      |                |
| contention       |                      |                |
|----------------------------------------------------------|
|}]

type probe = private float

let () = test_probe_crossing ()

[%%expect{|
type probe = private float

|----------------------------------------------------------|
| at least crosses | at most also crosses | does not cross |
|----------------------------------------------------------|
| forkable         |                      | locality       |
| yielding         |                      | uniqueness     |
| linearity        |                      | staticity      |
| statefulness     |                      |                |
| visibility       |                      |                |
| portability      |                      |                |
| contention       |                      |                |
|----------------------------------------------------------|
|}]

(* The [global] modality adds [global], and also [aliased], as [global] implies
   [aliased] (see [Typemode.implied_modalities]); the rest is as for [float]. *)
type probe = { g : float @@ global } [@@unboxed]

let () = test_probe_crossing ()

[%%expect{|
type probe = { g : float @@ global; } [@@unboxed]

|----------------------------------------------------------|
| at least crosses | at most also crosses | does not cross |
|----------------------------------------------------------|
| locality         |                      | staticity      |
| forkable         |                      |                |
| yielding         |                      |                |
| linearity        |                      |                |
| uniqueness       |                      |                |
| statefulness     |                      |                |
| visibility       |                      |                |
| portability      |                      |                |
| contention       |                      |                |
|----------------------------------------------------------|
|}]

type probe =
  { b : float;
    c : float
  }

let () = test_probe_crossing ()

[%%expect{|
type probe = { b : float; c : float; }

|----------------------------------------------------------|
| at least crosses | at most also crosses | does not cross |
|----------------------------------------------------------|
| forkable         |                      | locality       |
| yielding         |                      | uniqueness     |
| linearity        |                      | staticity      |
| statefulness     |                      |                |
| visibility       |                      |                |
| portability      |                      |                |
| contention       |                      |                |
|----------------------------------------------------------|
|}]

type ('a, 'b) eq = Refl : ('a, 'a) eq

let () =
  let _f (type a) (Refl : (a, float) eq) (x : a) =
    let probe = x in
    ignore probe
  in
  test_probe_crossing ()

[%%expect{|
type ('a, 'b) eq = Refl : ('a, 'a) eq

|----------------------------------------------------------|
| at least crosses | at most also crosses | does not cross |
|----------------------------------------------------------|
| forkable         |                      | locality       |
| yielding         |                      | uniqueness     |
| linearity        |                      | staticity      |
| statefulness     |                      |                |
| visibility       |                      |                |
| portability      |                      |                |
| contention       |                      |                |
|----------------------------------------------------------|
|}]

(***************************** Not known exactly ******************************)
(* Abstract types, type variables, open polymorphic variants, first-class
   modules and existentials. *)

type probe

let () = test_probe_crossing ()

[%%expect{|
type probe

|----------------------------------------------------------|
| at least crosses | at most also crosses | does not cross |
|----------------------------------------------------------|
|                  | locality             |                |
|                  | forkable             |                |
|                  | yielding             |                |
|                  | linearity            |                |
|                  | uniqueness           |                |
|                  | statefulness         |                |
|                  | visibility           |                |
|                  | portability          |                |
|                  | contention           |                |
|                  | staticity            |                |
|----------------------------------------------------------|
|}]

(* [forkable], [unyielding] and [aliased] are implied by [global]. *)
type probe : value mod global

let () = test_probe_crossing ()

[%%expect{|
type probe : value mod global

|----------------------------------------------------------|
| at least crosses | at most also crosses | does not cross |
|----------------------------------------------------------|
| locality         | linearity            |                |
| forkable         | statefulness         |                |
| yielding         | visibility           |                |
| uniqueness       | portability          |                |
|                  | contention           |                |
|                  | staticity            |                |
|----------------------------------------------------------|
|}]

type 'a w

type probe = float w

let () = test_probe_crossing ()

[%%expect{|
type 'a w
type probe = float w

|----------------------------------------------------------|
| at least crosses | at most also crosses | does not cross |
|----------------------------------------------------------|
|                  | locality             |                |
|                  | forkable             |                |
|                  | yielding             |                |
|                  | linearity            |                |
|                  | uniqueness           |                |
|                  | statefulness         |                |
|                  | visibility           |                |
|                  | portability          |                |
|                  | contention           |                |
|                  | staticity            |                |
|----------------------------------------------------------|
|}]

(* [immediate] crosses everything except staticity. The type is abstract, so its
   real kind may be a subkind of [immediate] that crosses staticity too. *)
type probe : immediate

let () = test_probe_crossing ()

[%%expect{|
type probe : immediate

|----------------------------------------------------------|
| at least crosses | at most also crosses | does not cross |
|----------------------------------------------------------|
| locality         | staticity            |                |
| forkable         |                      |                |
| yielding         |                      |                |
| linearity        |                      |                |
| uniqueness       |                      |                |
| statefulness     |                      |                |
| visibility       |                      |                |
| portability      |                      |                |
| contention       |                      |                |
|----------------------------------------------------------|
|}]

type 'a probe = 'a

let () = test_probe_crossing ()

[%%expect{|
type 'a probe = 'a

|----------------------------------------------------------|
| at least crosses | at most also crosses | does not cross |
|----------------------------------------------------------|
|                  | locality             |                |
|                  | forkable             |                |
|                  | yielding             |                |
|                  | linearity            |                |
|                  | uniqueness           |                |
|                  | statefulness         |                |
|                  | visibility           |                |
|                  | portability          |                |
|                  | contention           |                |
|                  | staticity            |                |
|----------------------------------------------------------|
|}]

type 'a probe = { id : 'a } [@@unboxed]

let () = test_probe_crossing ()

[%%expect{|
type 'a probe = { id : 'a; } [@@unboxed]

|----------------------------------------------------------|
| at least crosses | at most also crosses | does not cross |
|----------------------------------------------------------|
|                  | locality             |                |
|                  | forkable             |                |
|                  | yielding             |                |
|                  | linearity            |                |
|                  | uniqueness           |                |
|                  | statefulness         |                |
|                  | visibility           |                |
|                  | portability          |                |
|                  | contention           |                |
|                  | staticity            |                |
|----------------------------------------------------------|
|}]

(* As for [type probe : immediate] above. *)
type ('a : immediate) probe = 'a

let () = test_probe_crossing ()

[%%expect{|
type ('a : immediate) probe = 'a

|----------------------------------------------------------|
| at least crosses | at most also crosses | does not cross |
|----------------------------------------------------------|
| locality         | staticity            |                |
| forkable         |                      |                |
| yielding         |                      |                |
| linearity        |                      |                |
| uniqueness       |                      |                |
| statefulness     |                      |                |
| visibility       |                      |                |
| portability      |                      |                |
| contention       |                      |                |
|----------------------------------------------------------|
|}]

(* Safe but not tight: an open row is modelled as a boxed value met with an
   unknown (see the CR in [Ikind]). No instance of the variant can cross more
   than the constructor [`A of float] alone, so [global], [aliased] and
   [dynamic] are over-estimates. *)
type 'a probe = 'a constraint 'a = [> `A of float]

let () = test_probe_crossing ()

[%%expect{|
type 'a probe = 'a constraint 'a = [> `A of float ]

|----------------------------------------------------------|
| at least crosses | at most also crosses | does not cross |
|----------------------------------------------------------|
|                  | locality             |                |
|                  | forkable             |                |
|                  | yielding             |                |
|                  | linearity            |                |
|                  | uniqueness           |                |
|                  | statefulness         |                |
|                  | visibility           |                |
|                  | portability          |                |
|                  | contention           |                |
|                  | staticity            |                |
|----------------------------------------------------------|
|}]

module type S = sig
  type t
end

type probe = (module S)

let () = test_probe_crossing ()

[%%expect{|
module type S = sig type t end
type probe = (module S)

|----------------------------------------------------------|
| at least crosses | at most also crosses | does not cross |
|----------------------------------------------------------|
|                  | locality             |                |
|                  | forkable             |                |
|                  | yielding             |                |
|                  | linearity            |                |
|                  | uniqueness           |                |
|                  | statefulness         |                |
|                  | visibility           |                |
|                  | portability          |                |
|                  | contention           |                |
|                  | staticity            |                |
|----------------------------------------------------------|
|}]

(* Safe but not tight: in the following cases, the first-class module is
   modelled like an open row, so at most it crosses everything; its signature
   and type equations are not looked at. *)
type probe = (module S with type t = float)

let () = test_probe_crossing ()

[%%expect{|
type probe = (module S with type t = float)

|----------------------------------------------------------|
| at least crosses | at most also crosses | does not cross |
|----------------------------------------------------------|
|                  | locality             |                |
|                  | forkable             |                |
|                  | yielding             |                |
|                  | linearity            |                |
|                  | uniqueness           |                |
|                  | statefulness         |                |
|                  | visibility           |                |
|                  | portability          |                |
|                  | contention           |                |
|                  | staticity            |                |
|----------------------------------------------------------|
|}]

(* A record holding a function crosses only visibility and contention. *)
type probe = { f : unit -> unit }

let () = test_probe_crossing ()

[%%expect{|
type probe = { f : unit -> unit; }

|----------------------------------------------------------|
| at least crosses | at most also crosses | does not cross |
|----------------------------------------------------------|
| visibility       |                      | locality       |
| contention       |                      | forkable       |
|                  |                      | yielding       |
|                  |                      | linearity      |
|                  |                      | uniqueness     |
|                  |                      | statefulness   |
|                  |                      | portability    |
|                  |                      | staticity      |
|----------------------------------------------------------|
|}]

(* A package holding the same function may, at most, cross every axis. *)
module type Fun_field = sig
  val f : unit -> unit
end

type probe = (module Fun_field)

let () = test_probe_crossing ()

[%%expect{|
module type Fun_field = sig val f : unit -> unit end
type probe = (module Fun_field)

|----------------------------------------------------------|
| at least crosses | at most also crosses | does not cross |
|----------------------------------------------------------|
|                  | locality             |                |
|                  | forkable             |                |
|                  | yielding             |                |
|                  | linearity            |                |
|                  | uniqueness           |                |
|                  | statefulness         |                |
|                  | visibility           |                |
|                  | portability          |                |
|                  | contention           |                |
|                  | staticity            |                |
|----------------------------------------------------------|
|}]

type any = Any : 'a -> any

let () =
  let _f (Any y) =
    let probe = y in
    ignore probe
  in
  test_probe_crossing ()

[%%expect{|
type any = Any : 'a -> any

|----------------------------------------------------------|
| at least crosses | at most also crosses | does not cross |
|----------------------------------------------------------|
|                  | locality             |                |
|                  | forkable             |                |
|                  | yielding             |                |
|                  | linearity            |                |
|                  | uniqueness           |                |
|                  | statefulness         |                |
|                  | visibility           |                |
|                  | portability          |                |
|                  | contention           |                |
|                  | staticity            |                |
|----------------------------------------------------------|
|}]

(******************************* Not principal ********************************)
(* The type of [probe] is inferred from its uses. With [-principal] it is not
   principal and gets the worst case on both sides (nothing at least, everything
   at most). *)

let r = ref None

let () =
  let _f x =
    let probe = x in
    r := Some probe;
    ignore (probe +. 1.)
  in
  test_probe_crossing ()

[%%expect{|
val r : '_weak1 option ref = {contents = None}

|----------------------------------------------------------|
| at least crosses | at most also crosses | does not cross |
|----------------------------------------------------------|
| forkable         |                      | locality       |
| yielding         |                      | uniqueness     |
| linearity        |                      | staticity      |
| statefulness     |                      |                |
| visibility       |                      |                |
| portability      |                      |                |
| contention       |                      |                |
|----------------------------------------------------------|
|}, Principal{|
val r : '_weak1 option ref = {contents = None}

|----------------------------------------------------------|
| at least crosses | at most also crosses | does not cross |
|----------------------------------------------------------|
|                  | locality             |                |
|                  | forkable             |                |
|                  | yielding             |                |
|                  | linearity            |                |
|                  | uniqueness           |                |
|                  | statefulness         |                |
|                  | visibility           |                |
|                  | portability          |                |
|                  | contention           |                |
|                  | staticity            |                |
|----------------------------------------------------------|
|}]

type t = { g : float @@ global } [@@unboxed]

let r = ref None

let () =
  let _f x =
    let probe = x in
    r := Some probe;
    ignore (probe.g +. 1.)
  in
  test_probe_crossing ()

[%%expect{|
type t = { g : float @@ global; } [@@unboxed]
val r : '_weak2 option ref = {contents = None}

|----------------------------------------------------------|
| at least crosses | at most also crosses | does not cross |
|----------------------------------------------------------|
| locality         |                      | staticity      |
| forkable         |                      |                |
| yielding         |                      |                |
| linearity        |                      |                |
| uniqueness       |                      |                |
| statefulness     |                      |                |
| visibility       |                      |                |
| portability      |                      |                |
| contention       |                      |                |
|----------------------------------------------------------|
|}, Principal{|
type t = { g : float @@ global; } [@@unboxed]
val r : '_weak2 option ref = {contents = None}

|----------------------------------------------------------|
| at least crosses | at most also crosses | does not cross |
|----------------------------------------------------------|
|                  | locality             |                |
|                  | forkable             |                |
|                  | yielding             |                |
|                  | linearity            |                |
|                  | uniqueness           |                |
|                  | statefulness         |                |
|                  | visibility           |                |
|                  | portability          |                |
|                  | contention           |                |
|                  | staticity            |                |
|----------------------------------------------------------|
|}]
