(* TEST
 flags = "-nostdlib -nopervasives -dlambda -dcanonical-ids";
 expect;
*)

(******************************************************************************)

(* Check that the extra split indeed happens when the last row is made of
   "variables" only *)

let last_is_anys = function
  | true, false -> 1
  | _, false -> 2
  | _, _ -> 3
;;
[%%expect{|
(let
  (last_is_anys/0 =
     (function {nlocal = 0}
       param/0[value<(consts ()) (non_consts ([0: value<int>, value<int>]))>]
       : int
       (catch
         (if (mixedfield 0  (value<int>,value<int>) param/0)
           (if (mixedfield 1  (value<int>,value<int>) param/0) (exit 2) 1)
           (if (mixedfield 1  (value<int>,value<int>) param/0) (exit 2) 2))
        with (2) 3)))
  (apply (field_imm 1 (global Toploop!)) "last_is_anys" last_is_anys/0))
val last_is_anys : bool * bool -> int = <fun>
|}]

let last_is_vars = function
  | true, false -> 1
  | _, false -> 2
  | _x, _y -> 3
;;
[%%expect{|
(let
  (last_is_vars/0 =
     (function {nlocal = 0}
       param/1[value<(consts ()) (non_consts ([0: value<int>, value<int>]))>]
       : int
       (catch
         (if (mixedfield 0  (value<int>,value<int>) param/1)
           (if (mixedfield 1  (value<int>,value<int>) param/1) (exit 5) 1)
           (if (mixedfield 1  (value<int>,value<int>) param/1) (exit 5) 2))
        with (5) 3)))
  (apply (field_imm 1 (global Toploop!)) "last_is_vars" last_is_vars/0))
val last_is_vars : bool * bool -> int = <fun>
|}]

(******************************************************************************)

(* Check that the [| _, false, true -> 12] gets raised. *)

type t = ..
type t += A | B of unit | C of bool * int;;
[%%expect{|
0
type t = ..
(let
  (A/0 = (makeblock_unique 248 "A" (caml_fresh_oo_id 0))
   B/0 = (makeblock_unique 248 "B" (caml_fresh_oo_id 0))
   C/0 = (makeblock_unique 248 "C" (caml_fresh_oo_id 0)))
  (seq (apply (field_imm 1 (global Toploop!)) "A/29" A/0)
    (apply (field_imm 1 (global Toploop!)) "B/30" B/0)
    (apply (field_imm 1 (global Toploop!)) "C/31" C/0)))
type t += A | B of unit | C of bool * int
|}]

let f = function
  | A, true, _ -> 1
  | _, false, false -> 11
  | B _, true, _ -> 2
  | C _, true, _ -> 3
  | _, false, true -> 12
  | _ -> 4
;;
[%%expect{|
(let
  (C/0 =? (apply (field_imm 0 (global Toploop!)) "C/31")
   B/0 =? (apply (field_imm 0 (global Toploop!)) "B/30")
   A/0 =? (apply (field_imm 0 (global Toploop!)) "A/29")
   f/0 =
     (function {nlocal = 0}
       param/2[value<
                (consts ()) (non_consts ([0: *, value<int>, value<int>]))>]
       : int
       (let (*match*/0 =a (mixedfield 0  (*,value<int>,value<int>) param/2))
         (catch
           (if (%eq *match*/0 A/0)
             (if (mixedfield 1  (*,value<int>,value<int>) param/2) 1
               (exit 11))
             (exit 11))
          with (11)
           (if (mixedfield 1  (*,value<int>,value<int>) param/2)
             (if (%eq (field_imm 0 *match*/0) B/0) 2
               (if (%eq (field_imm 0 *match*/0) C/0) 3 4))
             (if (mixedfield 2  (*,value<int>,value<int>) param/2) 12 11))))))
  (apply (field_imm 1 (global Toploop!)) "f" f/0))
val f : t * bool * bool -> int = <fun>
|}]
