(* TEST
 flags = "-extension unique -extension mode_polymorphism_alpha -extension mode_polymorphism_printing";
 expect;
*)

(*
 * This file tests parsing of polymorphic mode variables and bounds in
 * signatures
*)

(* Simple signatures *)

module type Id = sig
  val id : 'a @ [< 'm] -> 'a @ [> 'm]
end
[%%expect{|
module type Id = sig val id : 'a @ [< 'm] -> 'a @ [> 'm] end
|}]

module M_id : Id = struct
  let id x = x
end
[%%expect{|
module M_id : Id
|}]

let use_portable (_ @ portable) = ()
let f (x @ portable) = use_portable (M_id.id x)
[%%expect{|
val use_portable : 'a @ [< portable] -> unit @ 'm = <fun>
val f : 'a @ [< global portable] -> unit @ [> dynamic] = <fun>
|}]

module type Const = sig
  val const : 'a @ 'm -> unit @ 'n
end
[%%expect{|
module type Const = sig val const : 'a @ 'm -> unit @ 'n end
|}]

module M_const : Const = struct
  let const _ = ()
end
[%%expect{|
module M_const : Const
|}]

(* An unconstrained signature is not subsumed by a constrained
   implementation *)

module M_bad : Const = struct
  let const x = x
end
[%%expect{|
Lines 1-3, characters 23-3:
1 | .......................struct
2 |   let const x = x
3 | end
Error: Signature mismatch:
       Modules do not match:
         sig val const : 'a @ [< 'm] -> 'a @ [> 'm] end
       is not included in
         Const
       Values do not match:
         val const : 'a @ [< 'm] -> 'a @ [> 'm]
       is not included in
         val const : 'a @ 'm -> unit @ 'n
       The type "'a @ [< 'm] -> 'a @ [> 'm]" is not compatible with the type
         "'a @ 'n -> unit @ 'o"
       Type "'a" is not compatible with type "unit"
|}]

(* Bounds *)

(* A bare mode variable may be shared between positions *)

module type Shared = sig
  val shared : 'a @ 'm -> 'b @ 'm -> unit @ 'n
end
[%%expect{|
module type Shared =
  sig val shared : 'a @ [< 'm > 'n] -> 'b @ [< 'n > 'm] -> unit @ 'o end
|}]

(* Bounds do not need a counterpart *)

module type No_counterpart = sig
  val f : 'a @ [< 'm] -> 'b @ 'n
end
[%%expect{|
module type No_counterpart = sig val f : 'a @ 'm -> 'b @ 'n end
|}]

(* Bounds are not restricted by variance *)

module type No_variance = sig
  val f : 'a @ [> 'm] -> 'a @ [< 'm]
end
[%%expect{|
module type No_variance = sig val f : 'a @ [> 'm] -> 'a @ [< 'm] end
|}]

module Bad_variance : No_variance = struct
  let f x = x
end
[%%expect{|
Lines 1-3, characters 36-3:
1 | ....................................struct
2 |   let f x = x
3 | end
Error: Signature mismatch:
       Modules do not match:
         sig val f : 'a @ [< 'm] -> 'a @ [> 'm] end
       is not included in
         No_variance
       Values do not match:
         val f : 'a @ [< 'm] -> 'a @ [> 'm]
       is not included in
         val f : 'a @ [> 'm] -> 'a @ [< 'm]
       The type "'a @ [< 'm > past('n)] -> 'a @ [> 'm]"
       is not compatible with the type "'a @ [< past('n) > 'o] -> 'a @ [< 'o]"
       The return mode was expected to be "global" but is "local"
|}]

module No_variance_inhabited : sig
  val f : 'a @ [> 'm] -> int * int @ [< 'm]
end = struct
  let f x = (41, 42)
end
[%%expect{|
module No_variance_inhabited :
  sig val f : 'a @ [> 'm] -> int * int @ [< 'm] end
|}]

(* Combined bounds *)

module type Combined = sig
  val f : 'a @ [< 'm > 'n] -> 'a @ [< 'n > 'm]
end
[%%expect{|
module type Combined = sig val f : 'a @ [< 'm > 'n] -> 'a @ [< 'n > 'm] end
|}]

(* notice how the [contended] lower bound propagates to the result:
   let p1/p2 denote the mode variables in the argument/result.
   [f] collects the following constraints:
   - p1 < 'm, p1 < portable
   - 'n < p1, contended < p1
   - 'm < p2
   by transitivity, we get: contended < p2 *)
module type Combined_consts = sig
  val f : 'a @ [< 'm & portable many > 'n | contended] -> 'a @ [> 'm | aliased]
end
[%%expect{|
module type Combined_consts =
  sig
    val f :
      'a @ [< 'm & many portable > contended] ->
      'a @ [> 'm | aliased contended]
  end
|}]

let use_uncontended (x @ uncontended) = ()
[%%expect{|
val use_uncontended : 'a @ [< uncontended] -> unit @ 'm = <fun>
|}]

module Good_combined_consts : Combined_consts = struct
  let f x = x
end
[%%expect{|
module Good_combined_consts : Combined_consts
|}]

let foo x =
  let y = Good_combined_consts.f x in
  use_uncontended y
[%%expect{|
Line 3, characters 18-19:
3 |   use_uncontended y
                      ^
Error: This value is "contended" but is expected to be "uncontended".
|}]

module Bad_constant : Combined_consts = struct
  let f x = use_uncontended x; x
end
[%%expect{|
Lines 1-3, characters 40-3:
1 | ........................................struct
2 |   let f x = use_uncontended x; x
3 | end
Error: Signature mismatch:
       Modules do not match:
         sig
           val f : 'a @ [< 'm & many uncontended] -> 'a @ [> 'm | aliased]
         end
       is not included in
         Combined_consts
       Values do not match:
         val f : 'a @ [< 'm & many uncontended] -> 'a @ [> 'm | aliased]
       is not included in
         val f :
           'a @ [< 'm & many portable > contended] ->
           'a @ [> 'm | aliased contended]
       The type "'a @ [< 'm & many uncontended] -> 'a @ [> 'm | aliased]"
       is not compatible with the type
         "'a @ [< 'n & many portable > contended] ->
         'a @ [> 'n | aliased contended]"
       The argument mode was expected to be "uncontended" but is "contended"
|}]

(* Constant bounds *)

module M_expect_portable : sig
  val expect_portable : 'a @ [< portable] -> unit @ 'n
end = struct
  let expect_portable _ = ()
end

let ok (x @ portable) = M_expect_portable.expect_portable x
[%%expect{|
module M_expect_portable :
  sig val expect_portable : 'a @ [< portable] -> unit @ 'm end
val ok : 'a @ [< portable] -> unit @ [> dynamic] = <fun>
|}]

let bad (x @ nonportable) = M_expect_portable.expect_portable x
[%%expect{|
Line 1, characters 62-63:
1 | let bad (x @ nonportable) = M_expect_portable.expect_portable x
                                                                  ^
Error: This value is "nonportable" but is expected to be "portable".
|}]

module type Id_portable = sig
  val id_portable : 'a @ [< 'm & portable] -> 'a @ [> 'm]
end
[%%expect{|
module type Id_portable =
  sig val id_portable : 'a @ [< 'm & portable] -> 'a @ [> 'm] end
|}]

module type Lower_const = sig
  val lower_const : 'a @ 'n -> 'a @ [> contended]
end
[%%expect{|
module type Lower_const =
  sig val lower_const : 'a @ 'm -> 'a @ [> contended] end
|}]

(* A constant bound is a single constant mode annotation at the end of the
   bound *)

module type Multi_const = sig
  val multi : 'a @ [< 'm & portable global] -> 'a @ [> 'm]
end
[%%expect{|
module type Multi_const =
  sig val multi : 'a @ [< 'm & global portable] -> 'a @ [> 'm] end
|}]

(* Unlike constant mode annotations, constant bounds do not apply mode
   implications: unspecified axes are unbounded and default to min/max *)

module M_bound_global : sig val f : 'a @ [< global] -> unit end = struct
  let f (x @ global) = ()
end
let g (x @ global unforkable) = M_bound_global.f x
[%%expect{|
module M_bound_global : sig val f : 'a @ [< global] -> unit end
val g : 'a @ [< global > unforkable] -> unit @ [> dynamic] = <fun>
|}]

module M_const_global : sig val f : 'a @ global -> unit end = struct
  let f (x @ global) = ()
end
let g (x @ global unforkable) = M_const_global.f x
[%%expect{|
module M_const_global : sig val f : 'a -> unit end
Line 4, characters 49-50:
4 | let g (x @ global unforkable) = M_const_global.f x
                                                     ^
Error: This value is "unforkable" but is expected to be "forkable".
|}]

(* Invalid signatures *)

(* Invalid: constant modes cannot be mixed with mode variables *)

module type Bad = sig
  val bad : 'a @ local 'm -> 'a @ [> 'm]
end
[%%expect{|
Line 2, characters 17-22:
2 |   val bad : 'a @ local 'm -> 'a @ [> 'm]
                     ^^^^^
Error: Constant modes and mode variables cannot be mixed in a mode annotation.
|}]

(* Invalid: a mode annotation is a single variable or a single bounds
   annotation *)

module type Bad = sig
  val bad : 'a @ 'm 'n -> unit @ 'k
end
[%%expect{|
Line 2, characters 17-19:
2 |   val bad : 'a @ 'm 'n -> unit @ 'k
                     ^^
Error: A mode annotation must be a single mode variable or a single bounds annotation.
|}]

module type Bad = sig
  val bad : 'a @ [< 'm] [> 'n] -> unit @ 'k
end
[%%expect{|
Line 2, characters 17-23:
2 |   val bad : 'a @ [< 'm] [> 'n] -> unit @ 'k
                     ^^^^^^
Error: A mode annotation must be a single mode variable or a single bounds annotation.
|}]

(* Invalid: duplicated axes within a constant bound *)

module type Bad = sig
  val bad : 'a @ [< 'm & portable nonportable] -> 'a @ [> 'm]
end
[%%expect{|
Line 2, characters 34-45:
2 |   val bad : 'a @ [< 'm & portable nonportable] -> 'a @ [> 'm]
                                      ^^^^^^^^^^^
Error: The portability axis has already been specified.
|}]

(* Invalid: conflicting constraints *)

module type Bad = sig
  val bad : 'a @ [< global > local] -> 'a
end
[%%expect{|
Line 2, characters 17-35:
2 |   val bad : 'a @ [< global > local] -> 'a
                     ^^^^^^^^^^^^^^^^^^
Error: This mode bound cannot be satisfied.
|}]
