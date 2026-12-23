(* TEST
   flags = "-extension proofs -extension laws -dtlambda -dno-unique-ids";
   expect;
 *)

(* Proof markers must survive through tlambda (but no later): *)
assume_safe_ 42
[%%expect{|
(assume_safe_ 42)
- : int = 42
|}]
;;

(* Proofs are enabled: *)
proven_safe_ 42
[%%expect{|
(proven_safe_ 42)
- : int = 42
|}]
;;

(* Recursive calls are fine: *)
let rec count_down (i : int) : unit =
  assume_safe_ if i = 0 then () else count_down (i - 1)
[%%expect{|
(letrec
  (count_down
     (function {nlocal = 0} i[value<int>] : int
       (assume_safe_ (if (%eq i 0) 0 (apply count_down (%int_sub i 1))))))
  (apply (field_imm 1 (global Toploop!)) "count_down" count_down))
val count_down : int -> unit = <fun>
|}]
;;

(* So are straightforwardly recursive definitions: *)
let count_down : int -> unit =
  assume_safe_
    let rec f (i : int) : unit =
      if i = 0 then () else f (i - 1)
    in
    f
[%%expect{|
(let
  (count_down =
     (assume_safe_
       (letrec
         (f
            (function {nlocal = 0} i[value<int>] : int
              (if (%eq i 0) 0 (apply f (%int_sub i 1)))))
         f)))
  (apply (field_imm 1 (global Toploop!)) "count_down" count_down))
val count_down : int -> unit = <fun>
|}]
;;

(* But not definitions that are nontrivially recursive: *)
let rec count_down : int -> unit =
  assume_safe_ (fun (i : int) -> if i = 0 then () else count_down (i - 1))
[%%expect{|
Line 2, characters 15-74:
2 |   assume_safe_ (fun (i : int) -> if i = 0 then () else count_down (i - 1))
                   ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This recursive definition is not statically a syntactic function, so it needs to be split, but that could move some code out of this safe region
|}]
;;

(* Tuple elision cannot pull things out of a safe region: *)
let (a, b) = ((), 42)
[%%expect{|
(catch (let (b =[value<int>] 42 a =[value<int>] 0) (exit 4 a b))
 with (4 a[value<int>] b[value<int>])
  (seq (apply (field_imm 1 (global Toploop!)) "a" a)
    (apply (field_imm 1 (global Toploop!)) "b" b)))
val a : unit = ()
val b : int = 42
|}]
;;
let (a, b) = assume_safe_ ((), 42)
[%%expect{|
(let
  (*match* =[value<(consts ()) (non_consts ([0: value<int>, value<int>]))>]
     (assume_safe_ [0: 0 42])
   b =a? (mixedfield 1  (?,?) *match*)
   a =a? (mixedfield 0  (?,?) *match*))
  (seq (apply (field_imm 1 (global Toploop!)) "a" a)
    (apply (field_imm 1 (global Toploop!)) "b" b)))
val a : unit = ()
val b : int = 42
|}]
;;

(* Inline attributes pass through [Lsafe]: *)
module _ = struct
  module type F = functor (X : sig end) -> sig end
  module F =
    (val
       assume_safe_
         (module functor (X : sig end) -> struct end : F))
  [@@inline never]
end
[%%expect{|
(let
  (F =
     (sealed F
       (assume_safe_
         (sealed F
           (function {nlocal = 0} X is_a_functor never_inline never_loop
             (let (X =a X) (makeblock 0)))))))
  (makeblock 0 F))
|}]
;;

(* Modules that aren't explicitly sealed are treated as usual: *)
module M = struct let i = 42 end
[%%expect{|
(apply (field_imm 1 (global Toploop!)) "M/356"
  (let (i =[value<int>] 42) (makeblock 0 i)))
module M : sig val i : int end
|}]
;;

(* Modules that are explicitly sealed are wrapped in [Lsealed]: *)
module M : sig val i : int end = struct let i = 42 end
[%%expect{|
(apply (field_imm 1 (global Toploop!)) "M/359"
  (sealed sig val i : int end (let (i =[value<int>] 42) (makeblock 0 i))))
module M : sig val i : int end
|}]
;;

(* Inline attributes pass through [Lsealed]: *)
module _ = struct
  module type F = functor (X : sig end) -> sig end
  module F : F = functor (X : sig end) -> struct end
  [@@inline never]
end
[%%expect{|
(let
  (F =
     (sealed F
       (function {nlocal = 0} X is_a_functor never_inline never_loop
         (let (X =a X) (makeblock 0)))))
  (makeblock 0 F))
|}]
;;

(* Unpacked modules are sealed: *)
module _ = struct
  module type M = sig end
  module M = (val (module struct end : M))
end
[%%expect{|
(let (M = (sealed M (sealed M (makeblock 0)))) (makeblock 0 M))
|}]
;;

(* Laws survive through tlambda (but no later): *)
law_ proven (x : int) : x = 0 implies_ x = x
(* Implicitly followed by [()], which is the immediate [0] in lambda. *)
[%%expect{|
(law_ proven (x : int) : ((%eq x 0) =:= 1) implies_ ((%eq x x) =:= 1) 0)
law_ proven (x : int) : x = (0) implies_ x = x
|}]
;;

(* Tested (not proven) laws don't even survive through tlambda: *)
law_? tested : 1 = 1
[%%expect{|
0
law_? tested : (1) = (1)
|}]
;;
