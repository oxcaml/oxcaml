(* TEST
 flags += "-extension mode_polymorphism_alpha -extension mode_polymorphism_printing";
 expect;
*)

module M = struct
  let id x = x
  let const a b = a
  let compose f g x = f (g x)
  let curried a b c d = (a, b, c, d)
end
[%%expect{|
module M :
  sig
    val id : 'a @ [< 'm] -> 'a @ [> 'm]
    val const : 'a @ [< 'm & global] -> 'b @ 'n -> 'a @ [> 'm]
    val compose :
      ('a @ [> 'm | dynamic] -> 'b @ [< 'n & global]) @ [< global] ->
      ('c @ [> 'o] -> 'a @ [< 'm & global]) @ [< global] ->
      'c @ [< 'o] -> 'b @ [> 'n | dynamic]
    val curried :
      'a @ [< 'm & global] ->
      'b @ [< 'n & global] ->
      'c @ [< 'o & global] ->
      'd @ [< 'p & global] -> 'a * 'b * 'c * 'd @ [> 'p | 'o | 'n | 'm]
  end
|}]

module M_self : module type of M = M
[%%expect{|
module M_self :
  sig
    val id : 'a @ [< 'm] -> 'a @ [> 'm] @@ stateless
    val const : 'a @ [< 'm & global] -> 'b @ 'n -> 'a @ [> 'm] @@ stateless
    val compose :
      ('a @ [> 'm | dynamic] -> 'b @ [< 'n & global]) @ [< global] ->
      ('c @ [> 'o] -> 'a @ [< 'm & global]) @ [< global] ->
      'c @ [< 'o] -> 'b @ [> 'n | dynamic] @@ stateless
    val curried :
      'a @ [< 'm & global] ->
      'b @ [< 'n & global] ->
      'c @ [< 'o & global] ->
      'd @ [< 'p & global] -> 'a * 'b * 'c * 'd @ [> 'p | 'o | 'n | 'm] @@
      stateless
  end
|}]

module M_restruct : module type of M = struct
  let id x = x
  let const a b = a
  let compose f g x = f (g x)
  let curried a b c d = (a, b, c, d)
end
[%%expect{|
module M_restruct :
  sig
    val id : 'a @ [< 'm] -> 'a @ [> 'm] @@ stateless
    val const : 'a @ [< 'm & global] -> 'b @ 'n -> 'a @ [> 'm] @@ stateless
    val compose :
      ('a @ [> 'm | dynamic] -> 'b @ [< 'n & global]) @ [< global] ->
      ('c @ [> 'o] -> 'a @ [< 'm & global]) @ [< global] ->
      'c @ [< 'o] -> 'b @ [> 'n | dynamic] @@ stateless
    val curried :
      'a @ [< 'm & global] ->
      'b @ [< 'n & global] ->
      'c @ [< 'o & global] ->
      'd @ [< 'p & global] -> 'a * 'b * 'c * 'd @ [> 'p | 'o | 'n | 'm] @@
      stateless
  end
|}]

module type S = module type of M

module M_via_sig : S = M
[%%expect{|
module type S =
  sig
    val id : 'a @ [< 'm] -> 'a @ [> 'm] @@ stateless
    val const : 'a @ [< 'm & global] -> 'b @ 'n -> 'a @ [> 'm] @@ stateless
    val compose :
      ('a @ [> 'm | dynamic] -> 'b @ [< 'n & global]) @ [< global] ->
      ('c @ [> 'o] -> 'a @ [< 'm & global]) @ [< global] ->
      'c @ [< 'o] -> 'b @ [> 'n | dynamic] @@ stateless
    val curried :
      'a @ [< 'm & global] ->
      'b @ [< 'n & global] ->
      'c @ [< 'o & global] ->
      'd @ [< 'p & global] -> 'a * 'b * 'c * 'd @ [> 'p | 'o | 'n | 'm] @@
      stateless
  end
module M_via_sig : S
|}]

let use_portable (x @ portable) = x

let use_local (x @ local) = ()
[%%expect{|
val use_portable : 'a @ [< 'm & portable] -> 'a @ [> 'm] = <fun>
val use_local : 'a @ [> local] -> unit @ 'm = <fun>
|}]

module Bounded = struct
  let annotated_arg (x @ portable) = x
  let constrained_by_use x = use_portable x
  let local_arg (x @ local) = ()
  let two_axes (x @ global) (y @ unique) = x
  let dup x = (x, x)

  let tick =
    let r = ref 0 in
    fun () ->
      incr r;
      !r
end
[%%expect{|
module Bounded :
  sig
    val annotated_arg : 'a @ [< 'm & portable] -> 'a @ [> 'm]
    val constrained_by_use :
      'a @ [< 'm & global portable] -> 'a @ [> 'm | dynamic]
    val local_arg : 'a @ [> local] -> unit @ 'm
    val two_axes : 'a @ [< 'm & global] -> 'b @ [< unique] -> 'a @ [> 'm]
    val dup : 'a @ [< 'm & global many] -> 'a * 'a @ [> 'm | aliased]
    val tick : unit -> int @ [> dynamic]
  end
|}, Principal{|
module Bounded :
  sig
    val annotated_arg : 'a @ [< 'm & portable] -> 'a @ [> 'm]
    val constrained_by_use :
      'a @ [< 'm & global portable] -> 'a @ [> 'm | dynamic]
    val local_arg : 'a @ [> local] -> unit @ 'm
    val two_axes : 'a @ [< 'm & global] -> 'b @ [< unique] -> 'a @ [> 'm]
    val dup : 'a @ [< 'm & global many] -> 'a * 'a @ [> 'm | aliased]
    val tick : unit -> int @ [> aliased nonportable stateful dynamic]
  end
|}]

module Bounded_self : module type of Bounded = Bounded
[%%expect{|
module Bounded_self :
  sig
    val annotated_arg : 'a @ [< 'm & portable] -> 'a @ [> 'm] @@ stateless
    val constrained_by_use :
      'a @ [< 'm & global portable] -> 'a @ [> 'm | dynamic]
    val local_arg : 'a @ [> local] -> unit @ 'm @@ stateless
    val two_axes : 'a @ [< 'm & global] -> 'b @ [< unique] -> 'a @ [> 'm] @@
      stateless
    val dup : 'a @ [< 'm & global many] -> 'a * 'a @ [> 'm | aliased] @@
      stateless
    val tick : unit -> int @ [> dynamic]
  end
|}, Principal{|
module Bounded_self :
  sig
    val annotated_arg : 'a @ [< 'm & portable] -> 'a @ [> 'm] @@ stateless
    val constrained_by_use :
      'a @ [< 'm & global portable] -> 'a @ [> 'm | dynamic]
    val local_arg : 'a @ [> local] -> unit @ 'm @@ stateless
    val two_axes : 'a @ [< 'm & global] -> 'b @ [< unique] -> 'a @ [> 'm] @@
      stateless
    val dup : 'a @ [< 'm & global many] -> 'a * 'a @ [> 'm | aliased] @@
      stateless
    val tick : unit -> int @ [> aliased nonportable stateful dynamic]
  end
|}]

module Bounded_restruct : module type of Bounded = struct
  let annotated_arg (x @ portable) = x
  let constrained_by_use x = use_portable x
  let local_arg (x @ local) = ()
  let two_axes (x @ global) (y @ unique) = x
  let dup x = (x, x)

  let tick =
    let r = ref 0 in
    fun () ->
      incr r;
      !r
end
[%%expect{|
module Bounded_restruct :
  sig
    val annotated_arg : 'a @ [< 'm & portable] -> 'a @ [> 'm] @@ stateless
    val constrained_by_use :
      'a @ [< 'm & global portable] -> 'a @ [> 'm | dynamic]
    val local_arg : 'a @ [> local] -> unit @ 'm @@ stateless
    val two_axes : 'a @ [< 'm & global] -> 'b @ [< unique] -> 'a @ [> 'm] @@
      stateless
    val dup : 'a @ [< 'm & global many] -> 'a * 'a @ [> 'm | aliased] @@
      stateless
    val tick : unit -> int @ [> dynamic]
  end
|}, Principal{|
module Bounded_restruct :
  sig
    val annotated_arg : 'a @ [< 'm & portable] -> 'a @ [> 'm] @@ stateless
    val constrained_by_use :
      'a @ [< 'm & global portable] -> 'a @ [> 'm | dynamic]
    val local_arg : 'a @ [> local] -> unit @ 'm @@ stateless
    val two_axes : 'a @ [< 'm & global] -> 'b @ [< unique] -> 'a @ [> 'm] @@
      stateless
    val dup : 'a @ [< 'm & global many] -> 'a * 'a @ [> 'm | aliased] @@
      stateless
    val tick : unit -> int @ [> aliased nonportable stateful dynamic]
  end
|}]

module Pass_stronger_sig : sig
  val f : 'a @ portable -> 'a
end = struct
  let f x = x
end
[%%expect{|
module Pass_stronger_sig : sig val f : 'a @ portable -> 'a end
|}]

module Portable_arg = struct
  let f (x @ portable) = x
end
[%%expect{|
module Portable_arg : sig val f : 'a @ [< 'm & portable] -> 'a @ [> 'm] end
|}]

module More_general_than_portable : module type of Portable_arg = struct
  let f x = x
end
[%%expect{|
module More_general_than_portable :
  sig val f : 'a @ [< 'm & portable] -> 'a @ [> 'm] @@ stateless end
|}]

module Local_arg = struct
  let f (x @ local) = ()
end
[%%expect{|
module Local_arg : sig val f : 'a @ [> local] -> unit @ 'm end
|}]

module More_general_than_local : module type of Local_arg = struct
  let f x = ()
end
[%%expect{|
module More_general_than_local :
  sig val f : 'a @ [> local] -> unit @ 'm @@ stateless end
|}]

module Use_constrained = struct
  let f x = use_portable x
end
[%%expect{|
module Use_constrained :
  sig val f : 'a @ [< 'm & global portable] -> 'a @ [> 'm | dynamic] end
|}]

module More_general_than_use : module type of Use_constrained = struct
  let f x = x
end
[%%expect{|
module More_general_than_use :
  sig val f : 'a @ [< 'm & global portable] -> 'a @ [> 'm | dynamic] end
|}]

module Base = struct
  let f x = x
end
[%%expect{|
module Base : sig val f : 'a @ [< 'm] -> 'a @ [> 'm] end
|}]

module Fail_less_polymorphic_local : module type of Base = struct
  let f (x @ local) = x
end
[%%expect{|
Lines 1-3, characters 59-3:
1 | ...........................................................struct
2 |   let f (x @ local) = x
3 | end
Error: Signature mismatch:
       Modules do not match:
         sig val f : 'a @ [< 'm > local] -> 'a @ [> 'm | local] end
       is not included in
         sig val f : 'a @ [< 'm] -> 'a @ [> 'm] @@ stateless end
       Values do not match:
         val f : 'a @ [< 'm > local] -> 'a @ [> 'm | local]
       is not included in
         val f : 'a @ [< 'm] -> 'a @ [> 'm] @@ stateless
       The type "'a @ [< 'm > past('n) | local] -> 'a @ [> 'm | local]"
       is not compatible with the type "'a @ [< 'o & past('n)] -> 'a @ [> 'o]"
       The return mode was expected to be "global" but is "local"
|}]

module Fail_less_polymorphic_unique : module type of Base = struct
  let f (x @ unique) = x
end
[%%expect{|
Lines 1-3, characters 60-3:
1 | ............................................................struct
2 |   let f (x @ unique) = x
3 | end
Error: Signature mismatch:
       Modules do not match:
         sig val f : 'a @ [< 'm & unique] -> 'a @ [> 'm] end
       is not included in
         sig val f : 'a @ [< 'm] -> 'a @ [> 'm] @@ stateless end
       Values do not match:
         val f : 'a @ [< 'm & unique] -> 'a @ [> 'm]
       is not included in
         val f : 'a @ [< 'm] -> 'a @ [> 'm] @@ stateless
       The type "'a @ [< 'm & unique] -> 'a @ [> 'm]"
       is not compatible with the type "'a @ [< 'n] -> 'a @ [> 'n]"
       The argument mode was expected to be "unique" but is "aliased"
|}]

module Fail_less_polymorphic_global : module type of Base = struct
  let f (x @ global) = x
end
[%%expect{|
Lines 1-3, characters 60-3:
1 | ............................................................struct
2 |   let f (x @ global) = x
3 | end
Error: Signature mismatch:
       Modules do not match:
         sig val f : 'a @ [< 'm & global] -> 'a @ [> 'm] end
       is not included in
         sig val f : 'a @ [< 'm] -> 'a @ [> 'm] @@ stateless end
       Values do not match:
         val f : 'a @ [< 'm & global] -> 'a @ [> 'm]
       is not included in
         val f : 'a @ [< 'm] -> 'a @ [> 'm] @@ stateless
       The type "'a @ [< 'm & global] -> 'a @ [> 'm]"
       is not compatible with the type "'a @ [< 'n] -> 'a @ [> 'n]"
       The argument mode was expected to be "global" but is "local"
|}]

module Fail_less_polymorphic_portable : module type of Base = struct
  let f (x @ portable) = x
end
[%%expect{|
Lines 1-3, characters 62-3:
1 | ..............................................................struct
2 |   let f (x @ portable) = x
3 | end
Error: Signature mismatch:
       Modules do not match:
         sig val f : 'a @ [< 'm & portable] -> 'a @ [> 'm] end
       is not included in
         sig val f : 'a @ [< 'm] -> 'a @ [> 'm] @@ stateless end
       Values do not match:
         val f : 'a @ [< 'm & portable] -> 'a @ [> 'm]
       is not included in
         val f : 'a @ [< 'm] -> 'a @ [> 'm] @@ stateless
       The type "'a @ [< 'm & portable] -> 'a @ [> 'm]"
       is not compatible with the type "'a @ [< 'n] -> 'a @ [> 'n]"
       The argument mode was expected to be "portable" but is "nonportable"
|}]

module Fail_irrelevant_modes_before : sig
  val f : (int -> int) -> 'a @ [< 'm] -> 'a @ [> 'm]
end = struct
  let f g (x @ portable) = ignore (g 0); x
end
[%%expect{|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   let f g (x @ portable) = ignore (g 0); x
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig
           val f :
             (int @ 'm ->
              'a @ [< global many uncontended forkable unyielding read_write]) @ 'n ->
             'b @ [< 'o & portable] -> 'b @ [> 'o]
         end
       is not included in
         sig val f : (int -> int) -> 'a @ [< 'm] -> 'a @ [> 'm] end
       Values do not match:
         val f :
           (int @ 'm ->
            'a @ [< global many uncontended forkable unyielding read_write]) @ 'n ->
           'b @ [< 'o & portable] -> 'b @ [> 'o]
       is not included in
         val f : (int -> int) -> 'a @ [< 'm] -> 'a @ [> 'm]
       The type "(int -> int) -> 'a @ [< 'm & portable] -> 'a @ [> 'm]"
       is not compatible with the type
         "(int -> int) -> 'a @ [< 'n] -> 'a @ [> 'n]"
       Type "'a @ [< 'm & portable] -> 'a @ [> 'm]" is not compatible with type
         "'a @ [< 'n] -> 'a @ [> 'n]"
       The argument mode was expected to be "portable" but is "nonportable"
|}]

module Fail_irrelevant_modes_after : sig
  val f : 'a @ [< 'm] -> int -> 'a @ [> 'm]
end = struct
  let f (x @ portable) _ = x
end
[%%expect{|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   let f (x @ portable) _ = x
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig val f : 'a @ [< 'm & portable] -> 'b @ 'n -> 'a @ [> 'm] end
       is not included in
         sig val f : 'a @ [< 'm] -> int -> 'a @ [> 'm] end
       Values do not match:
         val f : 'a @ [< 'm & portable] -> 'b @ 'n -> 'a @ [> 'm]
       is not included in
         val f : 'a @ [< 'm] -> int -> 'a @ [> 'm]
       The type "'a @ [< 'm & portable] -> int -> 'a @ [> 'm]"
       is not compatible with the type "'a @ [< 'n] -> int -> 'a @ [> 'n]"
       The argument mode was expected to be "portable" but is "nonportable"
|}]

module Producer = struct
  let f x y = y
end
[%%expect{|
module Producer :
  sig val f : 'a @ [< global] -> 'b @ [< 'm] -> 'b @ [> 'm] end
|}]

module Good_client : module type of Producer = struct
  let f x y = y
end

let keep = Good_client.f 1
[%%expect{|
module Good_client :
  sig val f : 'a @ [< global] -> 'b @ [< 'm] -> 'b @ [> 'm] @@ stateless end
val keep : '_weak1 -> '_weak1 @ [> aliased nonportable stateful dynamic] =
  <fun>
|}]

(* Without subsumption, the following inclusion is wrongly accepted and the
   partial application of the coerced [f] is miscompiled. curry_mode_subsumption.ml is the
   executable version demonstrating what goes wrong. *)
module Bad_client : module type of Producer = struct
  let f (x @ local) y = y
end
[%%expect{|
Lines 1-3, characters 46-3:
1 | ..............................................struct
2 |   let f (x @ local) y = y
3 | end
Error: Signature mismatch:
       Modules do not match:
         sig val f : 'a @ [> local] -> 'b @ [< 'm] -> 'b @ [> 'm] end
       is not included in
         sig
           val f : 'a @ [< global] -> 'b @ [< 'm] -> 'b @ [> 'm] @@ stateless
         end
       Values do not match:
         val f : 'a @ [> local] -> 'b @ [< 'm] -> 'b @ [> 'm]
       is not included in
         val f : 'a @ [< global] -> 'b @ [< 'm] -> 'b @ [> 'm] @@ stateless
       The type
         "'a @ [< past('m) > past('n) | local] ->
         ('b @ [< 'o > past('p)] -> 'b @ [> 'o]) @ [> past('m) | local]"
       is not compatible with the type
         "'a @ [< past('q) & past('n) & global] ->
         ('b @ [< 'mm0 & past('p)] -> 'b @ [> 'mm0]) @ [> past('q)]"
       The return mode was expected to be "global" but is "local"
|}]

module Fail_local_escapes : sig
  val f : 'a @ local -> 'a
end = struct
  let f x = x
end
[%%expect{|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   let f x = x
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig val f : 'a @ [< 'm] -> 'a @ [> 'm] end
       is not included in
         sig val f : 'a @ local -> 'a end
       Values do not match:
         val f : 'a @ [< 'm] -> 'a @ [> 'm]
       is not included in
         val f : 'a @ local -> 'a
       The type
         "'a @ local ->
         'a @ [> local aliased nonportable unforkable yielding stateful dynamic]"
       is not compatible with the type "'a @ local -> 'a"
       The return mode was expected to be "global" but is "local"
|}]

module Fail_arg_needs_portable : sig
  val f : 'a -> 'a
end = struct
  let f x = use_portable x
end
[%%expect{|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   let f x = use_portable x
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig
           val f : 'a @ [< 'm & global portable] -> 'a @ [> 'm | dynamic]
         end
       is not included in
         sig val f : 'a -> 'a end
       Values do not match:
         val f : 'a @ [< 'm & global portable] -> 'a @ [> 'm | dynamic]
       is not included in
         val f : 'a -> 'a
       The type "'a @ [< 'm & global portable] -> 'a @ [> 'm | dynamic]"
       is not compatible with the type "'a -> 'a"
       The argument mode was expected to be "portable" but is "nonportable"
|}]

module Fail_nonportable_modality : sig
  val f : unit -> int @@ portable
end = struct
  let r = ref 0

  let f () =
    incr r;
    !r
end
[%%expect{|
Lines 3-9, characters 6-3:
3 | ......struct
4 |   let r = ref 0
5 |
6 |   let f () =
7 |     incr r;
8 |     !r
9 | end
Error: Signature mismatch:
       Modules do not match:
         sig val r : int ref val f : unit @ 'm -> int @ [> dynamic] end @ nonportable
       is not included in
         sig val f : unit -> int @@ portable end @ nonportable
       Values do not match:
         val f : unit @ 'm -> int @ [> dynamic] (* in a structure at nonportable *)
       is not included in
         val f : unit -> int @@ portable (* in a structure at nonportable *)
       The first is "nonportable"
         because it contains a usage (of the value "r" at line 7, characters 9-10)
         which is expected to be "uncontended".
       However, the second is "portable".
|}, Principal{|
Lines 3-9, characters 6-3:
3 | ......struct
4 |   let r = ref 0
5 |
6 |   let f () =
7 |     incr r;
8 |     !r
9 | end
Error: Signature mismatch:
       Modules do not match:
         sig
           val r : int ref
           val f :
             unit @ 'm -> int @ [> aliased nonportable stateful dynamic]
         end @ nonportable
       is not included in
         sig val f : unit -> int @@ portable end @ nonportable
       Values do not match:
         val f : unit @ 'm -> int @ [> aliased nonportable stateful dynamic] (* in a structure at nonportable *)
       is not included in
         val f : unit -> int @@ portable (* in a structure at nonportable *)
       The first is "nonportable"
         because it contains a usage (of the value "r" at line 7, characters 9-10)
         which is expected to be "uncontended".
       However, the second is "portable".
|}]

module Self_simplified : sig
  val f : 'a @ local -> ('a @ local -> unit) -> unit
end = struct
  let run () = ()
  let run = run

  let f x apply = apply x
end
[%%expect{|
module Self_simplified :
  sig val f : 'a @ local -> ('a @ local -> unit) -> unit end
|}]

module Self_simplified_self : sig
  val f : 'a @ local -> ('a @ local -> unit) -> unit
end = struct
  let f () = ()

  let f x apply = apply x
end
[%%expect{|
module Self_simplified_self :
  sig val f : 'a @ local -> ('a @ local -> unit) -> unit end
|}]

module Weak_mode_at_application = struct
  let mk () = fun (x : string) (y : int) -> y
  let h = mk ()
  module F (X : sig end) = struct let f = h end
  module M = F (struct end)
  let force (s @ local) = h s 0
end
[%%expect{|
module Weak_mode_at_application :
  sig
    val mk : unit @ 'm -> string @ 'n -> int @ 'o -> int @ 'p
    val h : string @ local -> int -> int @ [> dynamic]
    module F :
      functor (X : sig end) ->
        sig val f : string @ local -> int -> int @ [> dynamic] end
    module M : sig val f : string @ local -> int -> int @ [> dynamic] end
    val force : string @ [> local] -> int @ [> dynamic]
  end
|}]

module Tight_modes : sig
  val f : get:(int -> 'a) @ local -> compare:('a -> int) @ local -> int list
end = struct
  let f ~(get @ local) ~(compare @ local) = compare (get 0)
end
[%%expect{|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   let f ~(get @ local) ~(compare @ local) = compare (get 0)
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig
           val f :
             get:(int @ 'm -> 'a @ [< 'n & global]) @ [> local] ->
             compare:('a @ [> 'n | dynamic] -> 'b @ [< 'o & global]) @ [> local] ->
             'b @ [> 'o | dynamic]
         end
       is not included in
         sig
           val f :
             get:(int -> 'a) @ local ->
             compare:('a -> int) @ local -> int list
         end
       Values do not match:
         val f :
           get:(int @ 'm -> 'a @ [< 'n & global]) @ [> local] ->
           compare:('a @ [> 'n | dynamic] -> 'b @ [< 'o & global]) @ [> local] ->
           'b @ [> 'o | dynamic]
       is not included in
         val f :
           get:(int -> 'a) @ local -> compare:('a -> int) @ local -> int list
       The type "get:(int -> 'a) @ local -> compare:('a -> int) @ local -> int"
       is not compatible with the type
         "get:(int -> 'a) @ local -> compare:('a -> int) @ local -> int list"
       Type "int" is not compatible with type "int list"
|}]

module Type_error_with_mode_variables : sig
  val f : ('a -> 'b @ [> 'm] -> 'c) -> 'a -> 'b @ [< 'm] -> 'c * 'a
end = struct
  let f g x y = (g x (y : int), x)
end
[%%expect{|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   let f g x y = (g x (y : int), x)
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig
           val f :
             ('a @ [> 'm | aliased] -> int @ 'n -> 'b @ [< 'o & global]) @ 'p ->
             'a @ [< 'q & 'm & global many] ->
             int @ 'mm0 -> 'b * 'a @ [> 'q | 'o | aliased dynamic]
         end
       is not included in
         sig
           val f : ('a -> 'b @ [> 'm] -> 'c) -> 'a -> 'b @ [< 'm] -> 'c * 'a
         end
       Values do not match:
         val f :
           ('a @ [> 'm | aliased] -> int @ 'n -> 'b @ [< 'o & global]) @ 'p ->
           'a @ [< 'q & 'm & global many] ->
           int @ 'mm0 -> 'b * 'a @ [> 'q | 'o | aliased dynamic]
       is not included in
         val f : ('a -> 'b @ [> 'm] -> 'c) -> 'a -> 'b @ [< 'm] -> 'c * 'a
       The type "('a -> int -> 'b) -> 'a -> int -> 'b * 'a"
       is not compatible with the type
         "('a -> 'c @ [> 'm] -> 'd) -> 'a -> 'c @ [< 'm] -> 'd * 'a"
       Type "int" is not compatible with type "'c"
|}]
