(* [Ctype.mcomp] (whether two types may be equal) on universal variables
   outside of their binders, which the compiler never passes it: they are
   not related to each other, so nothing says that they differ. Univars
   bound by the same binder are compared for contrast. *)

open Types

let () = ignore Printtyp.type_expr

let value = Jkind.Builtin.value ~why:(Unknown "mcomp_unbound_univars_test")

let mcomp name t1 t2 =
  Printf.printf "%s: %s\n" name
    (match Ctype.mcomp (Lazy.force Env.initial) t1 t2 with
     | () -> "compatible"
     | exception Ctype.Incompatible -> "incompatible")

let univar name = Btype.newgenty (Tunivar { name = Some name; jkind = value })

let () =
  mcomp "unbound univars" (univar "a") (univar "b");
  (* ['a 'b. 'a * 'b] and ['c 'd. 'd * 'd]: ['a] is paired with ['c], so it
     can't be ['d]. *)
  let poly vars ty = Btype.newgenty (Tpoly (ty, vars)) in
  let pair t1 t2 = Btype.newgenty (Ttuple [ None, t1; None, t2 ]) in
  let a = univar "a" and b = univar "b" and c = univar "c" and d = univar "d" in
  mcomp "bound univars" (poly [ a; b ] (pair a b)) (poly [ c; d ] (pair d d))
