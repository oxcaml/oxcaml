(* Operations on constant modes of [Mode.With_regionality] that the type checker
   uses little or not at all. Each line gives the case, the expected result
   (with the reason when it isn't obvious) and the actual result. *)

[@@@ocaml.warning "-18"]

open Mode
module W = With_regionality
module C = W.Const

let pc c = Format_doc.asprintf "%a" C.print c

let check name ~expected actual =
  Printf.printf "%s: expected %s, got %s\n" name expected actual

let b = string_of_bool

(* Local (resp. once), and the rest at their minimum; global (resp. many) and
   the rest at their maximum. *)
let local_min = { C.min with areality = Regionality.Const.Local }

let once_min = { C.min with linearity = Linearity.Const.Once }

let global_max = { C.max with areality = Regionality.Const.Global }

let many_max = { C.max with linearity = Linearity.Const.Many }

let () =
  check "le min max" ~expected:"true" (b (C.le C.min C.max));
  check "le max min" ~expected:"false" (b (C.le C.max C.min));
  check "equal legacy legacy" ~expected:"true" (b (C.equal C.legacy C.legacy));
  check "equal min legacy" ~expected:"false" (b (C.equal C.min C.legacy));
  (* Each axis is joined (resp. met) separately. *)
  check "join of local (rest min) and once (rest min)"
    ~expected:
      "local,once,portable,forkable,unyielding,stateless,unique,uncontended,read_write,static"
    (pc (C.join local_min once_min));
  check "meet of global (rest max) and many (rest max)"
    ~expected:
      "global,many,nonportable,unforkable,yielding,stateful,aliased,contended,immutable,dynamic"
    (pc (C.meet global_max many_max));
  check "is_max of nonportable on portability" ~expected:"true"
    (b (C.is_max (Comonadic Portability) Portability.Const.Nonportable));
  check "is_max of shareable on portability" ~expected:"false"
    (b (C.is_max (Comonadic Portability) Portability.Const.Shareable));
  check "is_min of unique on uniqueness" ~expected:"true"
    (b (C.is_min (Monadic Uniqueness) Uniqueness.Const.Unique));
  check "is_min of aliased on uniqueness" ~expected:"false"
    (b (C.is_min (Monadic Uniqueness) Uniqueness.Const.Aliased));
  check "is_min of global on areality" ~expected:"true"
    (b (C.is_min (Comonadic Areality) Regionality.Const.Global));
  check "is_max of contended on contention" ~expected:"true"
    (b (C.is_max (Monadic Contention) Contention.Const.Contended));
  (* The locality axis of [With_locality] is the regionality axis of
     [With_regionality]; the other axes are the same. *)
  let p_axis (Mode.With_regionality.Axis.P ax) =
    Format_doc.asprintf "%a" W.Axis.print ax
  in
  check "with_locality_as_regionality of the locality and linearity axes"
    ~expected:"locality, linearity"
    (p_axis
       (Mode.Const.Axis.with_locality_as_regionality
          (With_locality.Axis.P (Comonadic Areality)))
    ^ ", "
    ^ p_axis
        (Mode.Const.Axis.with_locality_as_regionality
           (With_locality.Axis.P (Comonadic Linearity))));
  (* The modes are the combinations of the values of the ten axes: 3 * 2 * 4 * 2
     * 2 * 4 (areality, linearity, portability, forkable, yielding,
     statefulness) times 2 * 4 * 4 * 2 (uniqueness, contention, visibility,
     staticity) = 24576. *)
  let all = Lazy.force C.all in
  check "number of elements of all" ~expected:"24576"
    (string_of_int (List.length all));
  check "all are distinct" ~expected:"true"
    (b (List.length (List.sort_uniq compare all) = List.length all));
  let opt =
    C.Option.(
      none
      |> set (Comonadic Areality) (Some Regionality.Const.Local)
      |> set (Monadic Visibility) (Some Visibility.Const.Read))
  in
  check "print of an option with areality and visibility"
    ~expected:"Some local,None,None,None,None,None,None,None,Some read,None"
    (Format_doc.asprintf "%a" C.Option.print opt)

(* Per-axis operations, on a comonadic and a monadic axis of each product. *)
module Co = W.Comonadic.Const.Per_axis
module Mo = W.Monadic.Const.Per_axis

let is_eq : type a b. (a, b) Misc.is_eq -> bool = function
  | Misc.Is_eq -> true
  | Misc.Is_not_eq -> false

let () =
  check "min_with of the comonadic fragment sets one axis of its min"
    ~expected:"local,many,portable,forkable,unyielding,stateless"
    (Format_doc.asprintf "%a" W.Comonadic.Const.print
       (W.Comonadic.Const.min_with Areality Regionality.Const.Local));
  check "max_with of the monadic fragment sets one axis of its max"
    ~expected:"aliased,contended,read,dynamic"
    (Format_doc.asprintf "%a" W.Monadic.Const.print
       (W.Monadic.Const.max_with Visibility Visibility.Const.Read));
  let pl = Format_doc.asprintf "%a" (Co.print Linearity) in
  let pv = Format_doc.asprintf "%a" (Mo.print Visibility) in
  check "per-axis join of many and once" ~expected:"once"
    (pl (Co.join Linearity Many Once));
  check "per-axis meet of many and once" ~expected:"many"
    (pl (Co.meet Linearity Many Once));
  check "per-axis min and max of linearity" ~expected:"many, once"
    (pl (Co.min Linearity) ^ ", " ^ pl (Co.max Linearity));
  check "per-axis equal of once and once" ~expected:"true"
    (b (Co.equal Linearity Once Once));
  check "per-axis join of read and write" ~expected:"immutable"
    (pv (Mo.join Visibility Read Write));
  check "per-axis meet of read and write" ~expected:"read_write"
    (pv (Mo.meet Visibility Read Write));
  check "per-axis min and max of visibility" ~expected:"read_write, immutable"
    (pv (Mo.min Visibility) ^ ", " ^ pv (Mo.max Visibility));
  check "per-axis le of read_write and read" ~expected:"true"
    (b (Mo.le Visibility Read_write Read));
  check "per-axis equal of read and write" ~expected:"false"
    (b (Mo.equal Visibility Read Write));
  (* [compare_obj] is 0 exactly on equal axes, which [equal_obj] says. *)
  check "compare_obj and equal_obj of linearity and linearity"
    ~expected:"0, true"
    (string_of_int (Co.compare_obj Linearity Linearity)
    ^ ", "
    ^ b (is_eq (Co.equal_obj Linearity Linearity)));
  check "compare_obj and equal_obj of linearity and portability, nonzero"
    ~expected:"true, false"
    (b (Co.compare_obj Linearity Portability <> 0)
    ^ ", "
    ^ b (is_eq (Co.equal_obj Linearity Portability)));
  check
    "print_obj tells apart linearity and portability, visibility and contention"
    ~expected:"true, true"
    (b
       (Format_doc.asprintf "%a" Co.print_obj Linearity
       <> Format_doc.asprintf "%a" Co.print_obj Portability)
    ^ ", "
    ^ b
        (Format_doc.asprintf "%a" Mo.print_obj Visibility
        <> Format_doc.asprintf "%a" Mo.print_obj Contention));
  check "compare_obj and equal_obj of visibility and contention, nonzero"
    ~expected:"true, false"
    (b (Mo.compare_obj Visibility Contention <> 0)
    ^ ", "
    ^ b (is_eq (Mo.equal_obj Visibility Contention)))
