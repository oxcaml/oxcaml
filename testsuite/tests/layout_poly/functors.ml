(* TEST
 flags = "-extension layout_poly_alpha";
 { expect.opt; }
 { expect; }
*)

(* Tests for *applications* of static functors: instantiation of the
   [Ltemplate]s that static functors compile to.

   The toplevel translates each structure item as its own phrase, which
   currently loses the compile-time half of templates across items. *)

external to_float : float# -> float = "%box_float"
external to_int64 : int64_u -> int64 = "%box_int64"

module type S = sig val y : int end

module type Id = sig
  val id : layout_ l. ('a : l). 'a -> 'a
end

module type IdF = functor (M : Id @ static) -> Id @ static

[%%expect{|
external to_float : float# -> float = "%box_float"
external to_int64 : int64_u -> int64 = "%box_int64"
module type S = sig val y : int end
module type Id = sig val poly_ id : 'a -> 'a end
module type IdF = functor (M : Id @ static) -> Id @ static
|}]

(* Static functors using dynamic data. *)
let r1 =
  let module F (X : S @ static) = struct let z = X.y + 1 end in
  let module R = F (struct let y = 1 end) in
  R.z
[%%expect{|
val r1 : int = 2
|}]

(* Capture dynamic value from the enclosing scope. *)
let r2 =
  let k = 10 in
  let module F (X : S @ static) = struct let z = X.y + k end in
  let module R = F (struct let y = 2 end) in
  R.z
[%%expect{|
val r2 : int = 12
|}]

(* Static functors using static data. *)
let (r3i, r3f) =
  let module IdA = struct let poly_ id x = x end in
  let module F (M : Id @ static) = struct
    let i = M.id 42
    let f = M.id #1.0
  end in
  let module R = F (IdA) in
  (R.i, to_float R.f)
[%%expect{|
val r3i : int = 42
val r3f : float = 1.
|}]

(* [@inline never] static functors using static data. *)
let (r3ai, r3af) =
  let module IdA = struct let[@inline never] poly_ id x = x end in
  let module F = functor[@inline never] (M : Id @ static) -> struct
    let i = M.id 42
    let f = M.id #1.0
  end in
  (* F must be invoked twice otherwise it gets inlined anyway. *)
  let module R = F (IdA) in
  let module S = F (IdA) in
  (R.i, to_float S.f)
[%%expect{|
val r3ai : int = 42
val r3af : float = 1.
|}]


(* Applied to an inline structure rather than a named module. *)
let (r4i, r4f) =
  let module F (M : Id @ static) = struct
    let i = M.id 42
    let f = to_float (M.id #1.5)
  end in
  let module R = F (struct let poly_ id x = x end) in
  (R.i, R.f)
[%%expect{|
val r4i : int = 42
val r4f : float = 1.5
|}]

(* The same functor applied twice: two instantiations of one template,
   distinguished by a constant in the argument. *)
module type IdC = sig
  val c : int
  val id : layout_ l. ('a : l). 'a -> 'a
end
let (r5, r5') =
  let module F (M : IdC @ static) = struct
    let i = M.id M.c
    let f = to_float (M.id #1.0)
  end in
  let module R = F (struct let c = 1 let poly_ id x = x end) in
  let module R' = F (struct let c = 2 let poly_ id x = x end) in
  (R.i, R'.i)
[%%expect{|
module type IdC = sig val c : int val poly_ id : 'a -> 'a end
val r5 : int = 1
val r5' : int = 2
|}]

(* The same functor applied twice to the *same* argument, the static part is
   memoized but the dynamic part should run twice. *)
let (r5c, r5m, r5m') =
  let counter = ref 0 in
  let module M = struct let poly_ id x = x end in
  let module F (M : Id @ static) = struct
    let _ = incr counter
    let i = M.id 1
    let f = to_float (M.id #2.0)
  end in
  let module R1 = F (M) in
  let module R2 = F (M) in
  (!counter, R1.i + R2.i, R1.f +. R2.f)
[%%expect{|
val r5c : int = 2
val r5m : int = 2
val r5m' : float = 4.
|}]

(* The argument to [F] has no static content, so it is statically [Missing]
   and all three applications share one instance. But at runtime, the
   applications _of_ that instance must _not_ be shared. *)
let (missing_calls, missing_first, missing_second, missing_again) =
  let calls = ref 0 in
  let module F = functor[@inline never] (X : S @ static) -> struct
    let z = incr calls; X.y + !calls
  end in
  let module A = struct let y = 10 end in
  let module B = struct let y = 20 end in
  let module R1 = F (A) in
  let module R2 = F (B) in
  let module R3 = F (A) in
  (!calls, R1.z, R2.z, R3.z)
[%%expect{|
val missing_calls : int = 3
val missing_first : int = 11
val missing_second : int = 22
val missing_again : int = 13
|}]

(* A static parameter the body never uses. *)
let r6 =
  let module F (M : Id @ static) = struct let z = 9 end in
  let module R = F (struct let poly_ id x = x end) in
  R.z
[%%expect{|
val r6 : int = 9
|}]

(* Result coercion at the definition. *)
let r7 =
  let module F (M : Id @ static) : sig val i : int end = struct
    let i = M.id 5
    let extra = "dropped"
  end in
  let module R = F (struct let poly_ id x = x end) in
  R.i
[%%expect{|
val r7 : int = 5
|}]

(* Result coercion at the use site. *)
let r8 =
  let module F (M : Id @ static) = struct
    let i = M.id 6
    let extra = "dropped"
  end in
  let module R : sig val i : int end = F (struct let poly_ id x = x end) in
  R.i
[%%expect{|
val r8 : int = 6
|}]

(* Argument coercion. *)
let r9 =
  let module F (M : Id @ static) = struct let i = M.id 7 end in
  let module Big = struct
    let poly_ id x = x
    let unrelated = "extra"
  end in
  let module R = F (Big) in
  R.i
[%%expect{|
val r9 : int = 7
|}]

(* Functor coercion. *)
let c1 =
  let module Inner (N : Id @ static) = struct
    let i = N.id 4
    let extra = 5
  end in
  let module U : functor (N : Id @ static) -> sig val i : int end = Inner in
  let module R = U (struct let poly_ id x = x end) in
  R.i
[%%expect{|
val c1 : int = 4
|}]

module type T = functor (Y : S @ static) -> sig val i : int end
[%%expect{|
module type T = functor (Y : S @ static) -> sig val i : int end
|}]

(* Curried application of a template functor that returns a template
   functor, coerced through a curried template functor type. *)
let c2 =
  let module G (Y : S @ static) = struct let i = Y.y let extra = 0 end in
  let module F (X : S @ static) = G in
  let module H = (F : functor (X : S @ static) -> T @ static) in
  let module R = H (struct let y = 1 end) (struct let y = 2 end) in
  R.i
[%%expect{|
val c2 : int = 2
|}]

module type T2 = functor (Y : S @ static) -> T @ static
module type T3 = functor (X : S @ static) -> T2 @ static
[%%expect{|
module type T2 = functor (Y : S @ static) -> T @ static
module type T3 = functor (X : S @ static) -> T2 @ static
|}]

(* Over-application whose intermediate result is a partial application: the
   coercion stub applies [F] to three arguments. *)
let c3 =
  let module G (X : S @ static) (Y : S @ static) (Z : S @ static) = struct
    let i = 100 * X.y + 10 * Y.y + Z.y
    let extra = 0
  end in
  let module F (X : S @ static) = G (X) in
  let module H = (F : T3 @ static) in
  let module R =
    H (struct let y = 1 end) (struct let y = 2 end) (struct let y = 3 end)
  in
  R.i
[%%expect{|
val c3 : int = 123
|}]

(* Overapplication of a partial application *)
let c4 =
  let module K (Z : S @ static) = struct let i = Z.y let extra = 0 end in
  let module G (X : S @ static) (Y : S @ static) = K in
  let module P = G (struct let y = 1 end) in
  let module H = (P : T2 @ static) in
  let module R = H (struct let y = 2 end) (struct let y = 3 end) in
  R.i
[%%expect{|
val c4 : int = 3
|}]

(* The functor is aliased before being applied. *)
let r9a =
  let module F (M : Id @ static) = struct let i = M.id 7 end in
  let module G = F in
  let module R = G (struct let poly_ id x = x end) in
  R.i
[%%expect{|
val r9a : int = 7
|}]

(* The argument is itself a static functor application. *)
let (r10i, r10f) =
  let module Wrap (M : Id @ static) = struct let poly_ id x = M.id x end in
  let module F (M : Id @ static) = struct
    let i = M.id 8
    let f = to_float (M.id #8.0)
  end in
  let module R = F (Wrap (struct let poly_ id x = x end)) in
  (R.i, R.f)
[%%expect{|
val r10i : int = 8
val r10f : float = 8.
|}]

(* The same static functor composed with itself: the argument of the outer
   application is the result of an inner application of the same functor. *)
let r10s =
  let module Wrap (M : Id @ static) = struct let poly_ id x = M.id x end in
  let module F (M : Id @ static) = struct let i = M.id 9 end in
  let module R = F (Wrap (Wrap (struct let poly_ id x = x end))) in
  R.i
[%%expect{|
val r10s : int = 9
|}]

(* A static functor applied inside another static functor's body. *)
let (r11i, r11f) =
  let module F (M : Id @ static) = struct
    let i = M.id 10
    let f = to_float (M.id #10.0)
  end in
  let module Outer (M : Id @ static) = struct
    module R = F (M)
    let i = R.i
    let f = R.f
  end in
  let module R = Outer (struct let poly_ id x = x end) in
  (R.i, R.f)
[%%expect{|
val r11i : int = 10
val r11f : float = 10.
|}]

(* Immediate application of an anonymous functor. *)
let r12 =
  let module R =
    (functor (M : Id @ static) -> struct let i = M.id 11 end)
      (struct let poly_ id x = x end)
  in
  R.i
[%%expect{|
val r12 : int = 11
|}]

(* Template functor [IdF] only available dynamically as an argument of [G]. *)
module G (H : IdF) = H (struct let poly_ id x = x end)
[%%expect{|
Line 1, characters 21-22:
1 | module G (H : IdF) = H (struct let poly_ id x = x end)
                         ^
Error: The functor is "dynamic"
       but is expected to be "static"
         because it is a template functor instantiated here.
|}]

(* [G] is a template functor, so all is fine. *)
module G (H : IdF @ static) = H (struct let poly_ id x = x end)
[%%expect{|
module G : functor (H : IdF @ static) -> Id
|}]

(* same as before, but with an [include functor] application *)
module G (H : IdF) = struct let poly_ id x = x include functor H end
[%%expect{|
Line 1, characters 47-64:
1 | module G (H : IdF) = struct let poly_ id x = x include functor H end
                                                   ^^^^^^^^^^^^^^^^^
Error: The functor is "dynamic"
       but is expected to be "static"
         because it is a template functor instantiated here.
|}]

(* [include functor] of a static functor: the enclosing structure is the
   argument, and the application is a template instantiation. *)
let (r13i, r13f) =
  let module F (M : Id @ static) = struct
    let i = M.id 12
    let f = to_float (M.id #12.0)
  end in
  let module R = struct
    let poly_ id x = x
    include functor F
  end in
  (R.i, R.f)
[%%expect{|
val r13i : int = 12
val r13f : float = 12.
|}]

(* The same with a generative static functor: instantiate, then apply to unit. *)
let (r13gi, r13gf) =
  let module F (M : Id @ static) () = struct
    let i = M.id 13
    let f = to_float (M.id #13.0)
  end in
  let module R = struct
    let poly_ id x = x
    include functor F
  end in
  (R.i, R.f)
[%%expect{|
val r13gi : int = 13
val r13gf : float = 13.
|}]

(* Generative non-template [include functor] should return [@ dynamic] *)
let _ =
  let module F (M : sig end) () = struct
    let poly_ id x = x
  end in
  let module M = struct
    include functor F
  end in
  M.id 1
[%%expect{|
Line 8, characters 2-6:
8 |   M.id 1
      ^^^^
Error: The value "M.id" is "dynamic"
         because generative functor applications are always dynamic.
       However, the value "M.id" highlighted is expected to be "static"
         because it is layout-polymorphic and being instantiated here.
|}]

(* Generative [include functor] should return [@ dynamic] *)
let _ =
  let module F (M : sig end @ static) () = struct
    let poly_ id x = x
  end in
  let module M = struct
    include functor F
  end in
  M.id 1
[%%expect{|
Line 8, characters 2-6:
8 |   M.id 1
      ^^^^
Error: The value "M.id" is "dynamic"
         because generative functor applications are always dynamic.
       However, the value "M.id" highlighted is expected to be "static"
         because it is layout-polymorphic and being instantiated here.
|}]

(* Abstraction of a template functor with a consistent functor type. *)
let _ =
  let module M : sig
    module F : functor (_ : Id @ static) -> Id @ static
  end = struct
    module F (X : Id @ static) = X
  end in
  let module M = M.F (struct let poly_ id x = x end) in
  M.id 1
[%%expect{|
- : int = 1
|}]

(* Abstraction of a template functor with a weakened functor type
   returning [@ dynamic]. *)
let _ =
  let module M : sig
    module F : functor (_ : Id @ static) -> Id
  end = struct
    module F (X : Id @ static) = X
  end in
  let module M = M.F (struct let poly_ id x = x end) in
  M.id 1
[%%expect{|
Line 8, characters 2-6:
8 |   M.id 1
      ^^^^
Error: The value "M.id" is "dynamic"
         because it is the value "id" in the structure at line 8, characters 2-3
         which is "dynamic".
       However, the value "M.id" highlighted is expected to be "static"
         because it is layout-polymorphic and being instantiated here.
|}]

(* template functor coercion *)
let _ =
  let module M : sig
    module F (X : sig end @ static) : sig val j : int end
  end = struct
    module F (X : sig end @ static) = struct let i = 1 let j = 2 end
  end in
  let module M = M.F (struct end) in
  M.j
[%%expect{|
- : int = 2
|}]

(* Captured values of several layouts at once. *)
let (k1i, k1f, k1s, k1l) =
  let ci = 17 in
  let cf = #2.5 in
  let cs = "cap" in
  let cl = #3L in
  let module K (M : Id @ static) = struct
    let i = M.id ci
    let f = M.id cf
    let s = M.id cs
    let l = M.id cl
  end in
  let module R = K (struct let poly_ id x = x end) in
  (R.i, to_float R.f, R.s, to_int64 R.l)
[%%expect{|
val k1i : int = 17
val k1f : float = 2.5
val k1s : string = "cap"
val k1l : int64 = 3L
|}]

(* Captured values of several layouts at once, no inlining. *)
let (k1ai, k1af, k1as, k1al) =
  let ci = Sys.opaque_identity 17 in
  let cf = Sys.opaque_identity #2.5 in
  let cs = Sys.opaque_identity "cap" in
  let cl = Sys.opaque_identity #3L in
  let module K (M : Id @ static) = struct
    let i = M.id ci
    let f = M.id cf
    let s = M.id cs
    let l = M.id cl
  end in
  let module M = struct let[@inline never] poly_ id x = x end in
  (* Called twice to prevent continuation optimisation. *)
  let module R = K (M) in
  let module S = K (M) in
  (R.i, to_float R.f, S.s, to_int64 S.l)
[%%expect{|
val k1ai : int = 17
val k1af : float = 2.5
val k1as : string = "cap"
val k1al : int64 = 3L
|}]

(* Capture a module and use a field of it. *)
let k2 =
  let module CM = struct let v = 21 end in
  let module K (M : Id @ static) = struct
    let i = M.id CM.v
  end in
  let module R = K (struct let poly_ id x = x end) in
  R.i
[%%expect{|
val k2 : int = 21
|}]

(* Capture a layout-polymorphic value bound outside the functor and use it
   at two layouts inside: a kind template in the template's environment. *)
let (k3i, k3f) =
  let poly_ myid x = x in
  let module K (M : Id @ static) = struct
    let i = myid 31
    let f = to_float (myid #31.0)
  end in
  let module R = K (struct let poly_ id x = x end) in
  (R.i, R.f)
[%%expect{|
val k3i : int = 31
val k3f : float = 31.
|}]

(* Capture the outer functor's parameter from an inner, unmerged functor:
   the inner template's environment holds the outer parameter. *)
let (k4i, k4f) =
  let module Outer (M : Id @ static) = struct
    module Inner (N : Id @ static) = struct
      let i = M.id 41
      let f = to_float (N.id #41.0)
    end
  end in
  let module Half = Outer (struct let poly_ id x = x end) in
  let module R = Half.Inner (struct let poly_ id x = x end) in
  (R.i, R.f)
[%%expect{|
val k4i : int = 41
val k4f : float = 41.
|}]

(* The argument module captures. *)
module type IdK = sig
  val k : int
  val id : layout_ l. ('a : l). 'a -> 'a
end
let k5 =
  let n = 51 in
  let module K (M : IdK @ static) = struct
    let i = M.id M.k
  end in
  let module R = K (struct let poly_ id x = x let k = n end) in
  R.i
[%%expect{|
module type IdK = sig val k : int val poly_ id : 'a -> 'a end
val k5 : int = 51
|}]

(* A class defined inside the static functor body: the class table bound by
   the enclosing [oo_wrap] and the unit-level shared constant land in the
   template's environment. It also does some weird projection that prevents
   static eval from seeing what's going on. *)
let k6 =
  let module K (M : Id @ static) = struct
    class c = object method v = M.id 61 end
    let i = (new c)#v
  end in
  let module R = K (struct let poly_ id x = x end) in
  R.i
[%%expect{|
>> Fatal error: slambda eval: Expected value at line 3, characters 32-36
to not be missing because it's a kind template being instantiated
Uncaught exception: Misc.Fatal_error

|}]

(* Capture an exception constructor from the enclosing scope. *)
let k7 =
  let exception Boom of int in
  let module K (M : Id @ static) = struct
    let i = try raise (Boom (M.id 71)) with Boom n -> n | _ -> 0
  end in
  let module R = K (struct let poly_ id x = x end) in
  R.i
[%%expect{|
val k7 : int = 71
|}]

(* A static parameter followed by a dynamic one. *)

let (d1i, d1f) =
  let module F (M : Id @ static) (X : S) = struct
    let i = M.id X.y
    let f = to_float (M.id #4.0)
  end in
  let module R = F (struct let poly_ id x = x end) (struct let y = 1 end) in
  (R.i, R.f)
[%%expect{|
val d1i : int = 1
val d1f : float = 4.
|}]

(* A generative second parameter. *)
let d3 =
  let module F (M : Id @ static) () = struct
    let i = M.id 44
  end in
  let module R = F (struct let poly_ id x = x end) () in
  R.i
[%%expect{|
val d3 : int = 44
|}]

(* Nested static functors (these don't get merged). *)
let (u1i, u1f) =
  let module U (M : Id @ static) :
    (functor (N : Id @ static) -> sig val i : int val f : float end)
      @ static =
    functor (N : Id @ static) -> struct
      let i = M.id 1
      let f = to_float (N.id #2.0)
    end
  in
  let module Half = U (struct let poly_ id x = x end) in
  let module R = Half (struct let poly_ id x = x end) in
  (R.i, R.f)
[%%expect{|
val u1i : int = 1
val u1f : float = 2.
|}]

(* Two static parameters. *)
let g1 =
  let module G (M : Id @ static) (N : Id @ static) = struct
    let i = M.id (N.id 6)
  end in
  let module Half = G (struct let poly_ id x = x end) in
  let module R = Half (struct let poly_ id x = x end) in
  R.i
[%%expect{|
val g1 : int = 6
|}]

module type IdY = sig
  val id : layout_ l. ('a : l). 'a -> 'a
  val y : int
end
[%%expect{|
module type IdY = sig val poly_ id : 'a -> 'a val y : int end
|}]

(* Partially applying a partial application. *)
let (g2i, g2f) =
  let module G (M : IdY @ static) (N : IdY @ static) (O : IdY @ static) =
  struct
    let i = M.id (N.id (O.id (100 * M.y + 10 * N.y + O.y)))
    let f = to_float (O.id (N.id (M.id #3.0)))
  end in
  let module P1 = G (struct let poly_ id x = x let y = 1 end) in
  let module P2 = P1 (struct let poly_ id x = x let y = 2 end) in
  let module R = P2 (struct let poly_ id x = x let y = 3 end) in
  (R.i, R.f)
[%%expect{|
val g2i : int = 123
val g2f : float = 3.
|}]

(* A partial application passed as a static argument. *)
let p1 =
  let module G (M : Id @ static) (N : Id @ static) = struct
    let poly_ id x = M.id (N.id x)
  end in
  let module Apply (H : IdF @ static) = H (struct let poly_ id x = x end) in
  let module R = Apply (G (struct let poly_ id x = x end)) in
  to_float (R.id #5.0)
[%%expect{|
val p1 : float = 5.
|}]

(* Arguments to partial applications are evaluated in the same order as for a
   dynamic functor. *)
let order_static =
  let log = ref [] in
  let module G (X : S @ static) (Y : S @ static) (Z : S @ static) = struct
    let () = log := "G" :: !log
  end in
  let module P = G (struct let () = log := "X" :: !log let y = 1 end) in
  let module _ =
    P (struct let () = log := "Y" :: !log let y = 2 end)
      (struct let () = log := "Z" :: !log let y = 3 end)
  in
  List.rev !log

let order_dynamic =
  let log = ref [] in
  let module G (X : S) (Y : S) (Z : S) = struct
    let () = log := "G" :: !log
  end in
  let module P = G (struct let () = log := "X" :: !log let y = 1 end) in
  let module _ =
    P (struct let () = log := "Y" :: !log let y = 2 end)
      (struct let () = log := "Z" :: !log let y = 3 end)
  in
  List.rev !log
[%%expect{|
val order_static : string list = ["X"; "Z"; "Y"; "G"]
val order_dynamic : string list = ["X"; "Z"; "Y"; "G"]
|}]

(* Recursive functor. Recursive modules compile to calls to CamlinternalMod,
   which slambda eval can't see through, so they must be dynamic. *)
let x12 =
 let module Recursive = struct
    module rec F12 : (functor (X : Id @ static) -> Id @ static) @ static =
      functor (X : Id @ static) -> struct
        let poly_ id x = M12.id x
      end
    and M12 : Id @ static = struct
      module Y = F12 (M12)
      let poly_ id x = Y.id x
    end
  end in
  Recursive.M12.id 7
[%%expect{|
Line 3, characters 15-18:
3 |     module rec F12 : (functor (X : Id @ static) -> Id @ static) @ static =
                   ^^^
Error: The module is "dynamic" because recursive modules are always dynamic.
       However, the module highlighted is expected to be "static".
|}]

(* An unsafe recursive module is evaluated directly, not through
   CamlinternalMod, but it must be dynamic like every recursive module. [M16] is
   unsafe because of [k]. *)
let x16 =
  let module Recursive = struct
    module rec M16 : sig
      val id : layout_ l. ('a : l). 'a -> 'a
      val k : int
    end @ static = struct
      let poly_ id x = x
      let k = 1
    end
  end in
  Recursive.M16.id 7
[%%expect{|
Line 3, characters 15-18:
3 |     module rec M16 : sig
                   ^^^
Error: The module is "dynamic" because recursive modules are always dynamic.
       However, the module highlighted is expected to be "static".
|}]

(* Recursive first-class functor *)
module type F =
  functor (X : sig end @ static) -> sig
      val f : unit -> int
    end

let rec p13 =
  (module functor (X : sig end @ static) -> struct
    let f () = ignore p13; 1
  end : F)
[%%expect{|
module type F = functor (X : sig end @ static) -> sig val f : unit -> int end
Lines 7-9, characters 2-10:
7 | ..(module functor (X : sig end @ static) -> struct
8 |     let f () = ignore p13; 1
9 |   end : F)
Error: This kind of expression is not allowed as right-hand side of "let rec"
|}]

(* A static functor in a [let rec] that does not refer to itself *)
let rec p14 =
  (module functor (X : sig end @ static) -> struct
    let f () = 1
  end : F)
[%%expect{|
val p14 : (module F) = <module>
|}]

(* A constrained static functor (with the trivial coercion) in a [let rec] *)
let rec p15 =
  (module (functor (X : sig end @ static) -> struct
    let f () = ignore p15; 1
  end : F) : F)
[%%expect{|
Lines 2-4, characters 2-15:
2 | ..(module (functor (X : sig end @ static) -> struct
3 |     let f () = ignore p15; 1
4 |   end : F) : F)
Error: This kind of expression is not allowed as right-hand side of "let rec"
|}]

(* A static functor taking another static functor as its argument *)
let (h2i, h2f) =
  let module Wrap (M : Id @ static) = struct let poly_ id x = M.id x end in
  let module Apply (G : IdF @ static) = struct
    module W = G (struct let poly_ id x = x end)
    let i = W.id 43
    let f = to_float (W.id #43.0)
  end in
  let module R = Apply (Wrap) in
  (R.i, R.f)
[%%expect{|
val h2i : int = 43
val h2f : float = 43.
|}]

(* A static functor taking another static functor as its argument. No inline. *)
let (h3i, h3f) =
  let module Wrap = functor[@inline never] (M : Id @ static) -> struct
    let[@inline never] poly_ id x = M.id x end
  in
  let module Apply = functor[@inline never] (G : IdF @ static) -> struct
    module W = G (struct let[@inline never] poly_ id x = x end)
    let i = W.id 43
    let f = to_float (W.id #43.0)
  end in
  let module R = Apply (Wrap) in
  (R.i, R.f)
[%%expect{|
val h3i : int = 43
val h3f : float = 43.
|}]

(* A recursive module containing a layout-polymorphic value. Compiling it must
   not mutate the shared [Id] signature. Must be the last test: if it does, the
   later uses of [Id] fail. *)
module rec D15 : sig module Y : Id end = struct
  module Y = struct let poly_ id x = x end
end

module L15 : Id = struct let poly_ id x = x end
[%%expect{|
module rec D15 : sig module Y : Id end
module L15 : Id
|}]
