(* Unification of two conjunctive tags ([Reither] fields) of polymorphic variant
   types, in states built by hand: rows that aren't fixed but whose tags have
   arguments with universal variables (the compiler makes the row variables of
   variant types in polymorphic types universal too, which fixes the rows), and
   a tag whose argument contains the tag itself in another row (unifying the
   arguments then changes the tag). *)

open Test_util

let env = Lazy.force Env.initial

let row_var () = Ctype.newvar (Jkind.Builtin.value ~why:Row_variable)

let univar () =
  Ctype.newty (Tunivar { name = None; jkind = Jkind.Builtin.value ~why:Univar })

let either ?(matched = false) tys = Types.rf_either tys ~no_arg:false ~matched

(* [[< `A of tys ]], with a row variable. *)
let a_of ?matched tys = variant ~more:(row_var ()) ["A", either ?matched tys]

let poly ty vars = Ctype.newty (Tpoly (ty, vars))

(* [ty -> unit] *)
let fn ty =
  let legacy = Mode.With_locality.legacy in
  Ctype.newty
    (Tarrow ((Nolabel, legacy, legacy), ty, Predef.type_unit, Types.commu_ok))

let () =
  (* Unifying ['a. [< `A of 'a ] -> unit] and ['b. [< `A of 'b ] -> unit]
     unifies the universal variables ['a] and ['b] of the two tags. *)
  let a = univar () and b = univar () in
  Printf.printf
    "unify 'a. [< `A of 'a ] -> unit, 'b. [< `A of 'b ] -> unit: %b\n"
    (unifies env (poly (fn (a_of [a])) [a]) (poly (fn (a_of [b])) [b]));
  (* Unifying ['a. [< `A of 'a ] -> unit] and [[< `A of int ] -> unit] would
     give the tag the arguments ['a & int], where ['a] escapes. *)
  let a = univar () in
  Printf.printf "unify 'a. [< `A of 'a ] -> unit, [< `A of int ] -> unit: %b\n"
    (unifies env
       (poly (fn (a_of [a])) [a])
       (poly (fn (a_of [Predef.type_int])) []))

let () =
  (* [p] is [[ `A of 'p ] as 'p]. *)
  let p =
    let pv = var () in
    let p = variant ["A", Types.rf_present (Some pv)] in
    Types.link_type pv p;
    p
  in
  (* [f] is a matched tag `A whose argument is [[< `A ]] with the same tag [f]
     (a different row variable). *)
  let f = either ~matched:true [] in
  let arg = variant ~more:(row_var ()) ["A", f] in
  let f = Types.rf_either [arg] ~use_ext_of:f ~no_arg:false ~matched:true in
  let t1 = variant ~more:(row_var ()) ["A", f] in
  let t2 = a_of [p] in
  (* Unifying the arguments [arg] and [p] of the two tags makes `A present in
     [arg], and so in [t1]: the tags are then unified again, making `A present
     in [t2] too. *)
  Printf.printf "unify [< `A of [< `A ] ], [< `A of p ]: %b\n"
    (unifies env t1 t2);
  Printf.printf "  result: %s\n" (to_string t2)
