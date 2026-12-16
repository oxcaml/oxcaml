(* TEST
 flags = "-extension omnidirectionality";
 expect;
*)

(* Mode crossing waits for the type variables that a type's kind depends on.

   Tests are grouped by the first stage of the implementation at which they
   should behave as intended.

   - Defaulting: the existing default rule is preserved.
   - Always rejected: programs that are ill-typed under every stage,
     whether due to defaulting or otherwise.
   - Stage 1: eager defaulting
   - Stage 2: lazy defaulting

   There are two additional sections for reported examples and
   edge cases / regressions. *)

(* unify3 is used due to application introducing a local region while
   typechecking the spine. *)
let unify3 (_ : 'a) (_ : 'a) (_ : 'a) = ()
let unify (_ : 'a) (_ : 'a) = ()
[%%expect{|
val unify3 : 'a -> 'a -> 'a -> unit = <fun>
val unify : 'a -> 'a -> unit = <fun>
|}]

(* ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~ Defaulting ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~ *)

(* Weak variables *)

let r = (fun x -> ref x) (Obj.magic 0)
[%%expect{|
val r : '_weak1 ref = {contents = <poly>}
|}]

let r = ref None
[%%expect{|
val r : '_weak2 option ref = {contents = None}
|}]

let g (x @ portable) = r := Some x
[%%expect{|
val g : '_weak2 @ portable -> unit = <fun>
|}]

let _ = r
[%%expect{|
- : '_weak2 option ref = {contents = None}
|}]

(* A failed phrase leaves nothing pending. [f] fails with [x]'s crossing still
   waiting on [r]'s weak variable. If that crossing were kept, the next phrase
   would default it and report [f]'s portability error.  *)

let r = ref None
let f (x @ nonportable) = r := Some (x : _ @ portable); 1 + ""
[%%expect{|
val r : '_weak3 option ref = {contents = None}
Line 2, characters 60-62:
2 | let f (x @ nonportable) = r := Some (x : _ @ portable); 1 + ""
                                                                ^^
Error: This constant has type "string" but an expression was expected of type
         "int"
|}]

let g (x @ portable) = r := Some x
let _ = r
[%%expect{|
val g : '_weak3 @ portable -> unit = <fun>
- : '_weak3 option ref = {contents = None}
|}]

(* [module type of] must default, rewriting [Tivar]s to weak [Tvar]s. *)
module type S = module type of struct let r = ref [] end
[%%expect{|
Line 1, characters 31-56:
1 | module type S = module type of struct let r = ref [] end
                                   ^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The type of this module, sig val r : '_weak4 list ref end,
       contains non-generalizable type variable(s).
       (see manual section 6.1.2)
Line 1, characters 42-43:
1 | module type S = module type of struct let r = ref [] end
                                              ^
  The type of this value, "'_weak4 list ref",
  contains the non-generalizable type variable(s) "'_weak4".
|}]

(* ~~~~~~~~~~~~~~~~~~~~~~~~~~~~ Always rejected ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~ *)

let f (local_ x) = (x, ignore (x ^ ""))
[%%expect{|
Line 1, characters 31-32:
1 | let f (local_ x) = (x, ignore (x ^ ""))
                                   ^
Error: This value is "local" to the parent region but is expected to be "global".
|}]

let f (x @ nonportable) = (x : _ @ portable), unify x (Some (fun () -> ()))
[%%expect{|
Line 1, characters 27-28:
1 | let f (x @ nonportable) = (x : _ @ portable), unify x (Some (fun () -> ()))
                               ^
Error: This value is "nonportable" but is expected to be "portable".
|}]

let f (x @ nonportable) =
  (x : _ @ portable), unify x (Some None), unify x (Some (Some (fun () -> ())))
[%%expect{|
Line 2, characters 3-4:
2 |   (x : _ @ portable), unify x (Some None), unify x (Some (Some (fun () -> ())))
       ^
Error: This value is "nonportable" but is expected to be "portable".
|}]

(* The weak variable of [r] is defaulted at the end of the functor body *)
module F (X : sig end) = struct
  let r = ref None

  let g (x @ nonportable) = r := Some (x : _ @ portable)
end
[%%expect{|
Line 4, characters 39-40:
4 |   let g (x @ nonportable) = r := Some (x : _ @ portable)
                                           ^
Error: This value is "nonportable" but is expected to be "portable".
|}]

module type S = module type of struct
  let r = ref None

  let g (x @ portable) = r := Some x
end
[%%expect{|
Lines 1-5, characters 31-3:
1 | ...............................struct
2 |   let r = ref None
3 |
4 |   let g (x @ portable) = r := Some x
5 | end
Error: The type of this module,
       sig val r : '_weak5 option ref val g : '_weak5 @ portable -> unit end,
       contains non-generalizable type variable(s).
       (see manual section 6.1.2)
Line 2, characters 6-7:
2 |   let r = ref None
          ^
  The type of this value, "'_weak5 option ref",
  contains the non-generalizable type variable(s) "'_weak5".
|}]


(* Checks delayed by an inclusion check are done before it returns *)
module M : sig
  val f : 'a @ local -> 'a ref
end = struct
  let f (x : 'a) = ref x
end
[%%expect{|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   let f (x : 'a) = ref x
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig val f : 'a -> 'a ref end
       is not included in
         sig val f : 'a @ local -> 'a ref end
       Values do not match:
         val f : 'a -> 'a ref
       is not included in
         val f : 'a @ local -> 'a ref
       The type "'a -> 'a ref" is not compatible with the type
         "'a @ local -> 'a ref"
       The argument mode was expected to be "global"
       because it crosses with something but is "local"
|}]

(* Synchronous error is preferred *)
module M : sig
  val f : ('a @ local -> 'a ref) * string
end = struct
  let f = (fun (x : 'a) -> ref x), 1
end
[%%expect{|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   let f = (fun (x : 'a) -> ref x), 1
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig val f : ('a -> 'a ref) * int end
       is not included in
         sig val f : ('a @ local -> 'a ref) * string end
       Values do not match:
         val f : ('a -> 'a ref) * int
       is not included in
         val f : ('a @ local -> 'a ref) * string
       The type "('a -> 'a ref) * int" is not compatible with the type
         "('a @ local -> 'a ref) * string"
       Type "int" is not compatible with type "string"
|}]

class type ['a] ct = object
  method m : 'a @ local -> 'a ref
end

class ['a] c : ['a] ct =
  object
    method m (x : 'a) = ref x
  end
[%%expect{|
class type ['a] ct = object method m : 'a @ local -> 'a ref end
Lines 6-8, characters 2-5:
6 | ..object
7 |     method m (x : 'a) = ref x
8 |   end
Error: The class type object method m : 'a -> 'a ref end
       is not matched by the class type ['_a] ct
       The class type object method m : 'a -> 'a ref end
       is not matched by the class type
         object method m : 'a @ local -> 'a ref end
       The method m has type "'a -> 'a ref" but is expected to have type
         "'a @ local -> 'a ref"
       Type "'a -> 'a ref" is not compatible with type "'a @ local -> 'a ref"
       The argument mode was expected to be "global"
       because it crosses with something but is "local"
|}]

(* The synchronous error is preferred *)
class type ['a] ct = object
  method m : 'a @ local -> 'a ref

  method n : string
end

class ['a] c : ['a] ct =
  object
    method m (x : 'a) = ref x

    method n = 1
  end
[%%expect{|
class type ['a] ct =
  object method m : 'a @ local -> 'a ref method n : string end
Lines 8-12, characters 2-5:
 8 | ..object
 9 |     method m (x : 'a) = ref x
10 |
11 |     method n = 1
12 |   end
Error: The class type object method m : 'a -> 'a ref method n : int end
       is not matched by the class type ['_a] ct
       The class type object method m : 'a -> 'a ref method n : int end
       is not matched by the class type
         object method m : 'a @ local -> 'a ref method n : string end
       The method n has type "int" but is expected to have type "string"
       Type "int" is not compatible with type "string"
|}]

(* ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~ Stage 1 ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~ *)

let f (local_ x) = (x, ignore (x + 1))
[%%expect {|
val f : int @ local -> int * unit = <fun>
|}]

let f (x @ nonportable) = (x : _ @ portable), ignore (x = Some 1)
[%%expect{|
val f : int option -> int option * unit = <fun>
|}]

let f (x @ nonportable) =
  (x : _ @ portable), unify3 x (Some None) (Some (Some 1))
[%%expect{|
val f : int option option -> int option option * unit = <fun>
|}]

let f (x @ nonportable) y = (x : _ @ portable), unify3 x y 1
[%%expect{|
val f : int -> int -> int * unit = <fun>
|}]

let unify6 (_ : 'a) (_ : 'a) (_ : 'b) (_ : 'b) (_ : 'c) (_ : 'c) = ()

let f (x @ nonportable) (y @ nonportable) (z @ nonportable) =
  (x : _ @ portable), (y : _ @ portable), (z : _ @ portable),
  unify6 x (Some y) y (Some z) z 1
[%%expect{|
val unify6 : 'a -> 'a -> 'b -> 'b -> 'c -> 'c -> unit = <fun>
val f :
  int option option ->
  int option -> int -> int option option * int option * int * unit = <fun>
|}]

(* Other crossing sites *)

let alias (local_ x) = match x with _ as y -> y, ignore (y + 1)
[%%expect {|
val alias : int @ local -> int * unit = <fun>
|}]

let array (local_ x) = [| x |], ignore (x + 1)
[%%expect {|
val array : int @ local -> int array * unit = <fun>
|}]

type 'a box = { contents : 'a }

let field (local_ r) = r.contents, ignore (r.contents + 1)
[%%expect {|
type 'a box = { contents : 'a; }
val field : int box @ local -> int * unit = <fun>
|}]

(* Crossings are resolved inside other toplevel items *)

module F (X : sig end) = struct
  let f (x @ nonportable) = (x : _ @ portable), ignore (x = Some 1)
end
[%%expect{|
module F :
  functor (X : sig end) -> sig val f : int option -> int option * unit end
|}]

include struct
  let f (x @ nonportable) = (x : _ @ portable), ignore (x = Some 1)
end
[%%expect{|
val f : int option -> int option * unit = <fun>
|}]

class c =
  object
    method m (x @ nonportable) = (x : _ @ portable), ignore (x = Some 1)
  end
[%%expect{|
class c : object method m : int option -> int option * unit end
|}]

(* [module type of] defaults its own scope before checking generalizability *)
module type S = module type of struct
  let f (x @ nonportable) = (x : _ @ portable), ignore (x = Some 1)
end
[%%expect{|
module type S = sig val f : int option -> int option * unit @@ portable end
|}]

(* An empty structure introduces no generalization scope *)
let f (x @ nonportable) =
  ( (x : _ @ portable),
    (let open struct end in
     ()),
    ignore (x = Some 1) )
[%%expect{|
val f : int option -> int option * unit * unit = <fun>
|}]

(* ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~ Stage 2 ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~ *)

let f (x @ nonportable) =
  (x : _ @ portable), unify x (Some None), unify x (Some (Some 1))
[%%expect{|
val f : int option option -> int option option * unit * unit = <fun>
|}]

let f (x @ nonportable) =
  (x : _ @ portable), match x with Some 1 -> () | _ -> ()
[%%expect {|
val f : int option -> int option * unit = <fun>
|}]

let f (x @ nonportable) =
  let p = (x : _ @ portable), () in
  ignore (x = Some 1);
  p
[%%expect {|
val f : int option -> int option * unit = <fun>
|}]

(* Local modules enter new generalization regions.
   We only default completely at the toplevel *)
let f (x @ nonportable) =
  ( (x : _ @ portable),
    (let module M = struct
       let y = ()
     end in
     M.y),
    ignore (x = Some 1) )
[%%expect{|
val f : int option -> int option * unit * unit = <fun>
|}]

let f (x @ nonportable) =
  ( (x : _ @ portable),
    (let module M = struct end in
     ()),
    ignore (x = Some 1) )
[%%expect{|
val f : int option -> int option * unit * unit = <fun>
|}]

let f (x @ nonportable) =
  ( (x : _ @ portable),
    (let open struct
       let y = ()
     end in
     y),
    ignore (x = Some 1) )
[%%expect{|
val f : int option -> int option * unit * unit = <fun>
|}]

let f (x @ nonportable) =
  ( (x : _ @ portable),
    (let module M : module type of struct end = struct end in
     ()),
    ignore (x = Some 1) )
[%%expect{|
val f : int option -> int option * unit * unit = <fun>
|}]

(* The earliest failing use is reported (in stage 2) *)

let f (x @ nonportable) = (x : _ @ portable), (x : _ @ portable), x ()
[%%expect{|
Line 1, characters 27-28:
1 | let f (x @ nonportable) = (x : _ @ portable), (x : _ @ portable), x ()
                               ^
Error: This value is "nonportable" but is expected to be "portable".
|}]

let f (r : _ ref) (x @ nonportable) =
  r := (x : _ @ portable);
  ignore (x = Some 1)
[%%expect{|
val f : int option ref -> int option -> unit = <fun>
|}]

let f (r : _ ref) (x @ nonportable) y =
  r := (x : _ @ portable);
  unify x y;
  ignore (y = Some 1)
[%%expect{|
val f : int option ref -> int option -> int option -> unit = <fun>
|}]

let f (r : _ ref) (x @ nonportable) =
  r := (x : _ @ portable);
  let _y = 1 in
  ignore (x = Some 1)
[%%expect{|
val f : int option ref -> int option -> unit = <fun>
|}]

let f (r : _ ref) (x @ nonportable) =
  let () = r := (x : _ @ portable) in
  ignore (x = Some 1)
[%%expect{|
val f : int option ref -> int option -> unit = <fun>
|}]

let f (x @ nonportable) =
  let _ = (x : _ @ portable) in
  ignore (x = Some 1)
[%%expect{|
val f : int option -> unit = <fun>
|}]

(* ~~~~~~~~~~~~~~~~~~~~~~~~~~~ Reported examples ~~~~~~~~~~~~~~~~~~~~~~~~~~~~ *)

let hof : ('a @ local -> unit) = fun _ -> ()
let g : int -> unit = fun _ -> ()
let _ = hof g
[%%expect {|
val hof : 'a @ local -> unit = <fun>
val g : int -> unit = <fun>
- : unit = ()
|}]

type 'a t = Variant of 'a
let foo (type a : value mod portable contended) (_ : a) = ()

let variant = Variant ()

let works1 = foo variant
let works2 = foo (Variant () : _)
let doesn't_work = foo (Variant ())
[%%expect {|
type 'a t = Variant of 'a
val foo : ('a : value mod portable contended). 'a -> unit = <fun>
val variant : unit t = Variant ()
val works1 : unit = ()
val works2 : unit = ()
val doesn't_work : unit = ()
|}, Principal{|
type 'a t = Variant of 'a
val foo : ('a : value mod portable contended). 'a -> unit = <fun>
val variant : unit t = Variant ()
Line 6, characters 17-24:
6 | let works1 = foo variant
                     ^^^^^^^
Error: The value "variant" has type "unit t"
       but an expression was expected of type
         "('a : value mod portable contended)"
       The kind of unit t is immutable_data with unit
         because of the definition of t at line 1, characters 0-25.
       But the kind of unit t must be a subkind of
           value mod portable contended
         because of the definition of foo at line 2, characters 8-60.
|}]

let l x y = exclave_ (x, y)
let g x y = x, y

let (_ : _) =
  let x, y = l 1 2 in
  g x y
[%%expect {|
val l : 'a -> 'b -> 'a * 'b @ local = <fun>
val g : 'a -> 'b -> 'a * 'b = <fun>
- : int * int = (1, 2)
|}]

let f (local_ r) =
  let rec loop i = if i >= r then i else loop (i + 1) in
  loop 0
[%%expect {|
val f : int @ local -> int = <fun>
|}]

(* ~~~~~~~~~~~~~~~~~~~~~~~~ Regressions / Edge cases ~~~~~~~~~~~~~~~~~~~~~~~~ *)

(* Toplevel defaulting *)

(* [check_coercions] registers a crossing after the class's level has
   been drained. *)
module M : sig end = struct
  class ['a] c =
    object (self)
      method m : local_ 'a -> unit = fun _ -> ()

      method coerce = (self :> 'a c)
    end
end
[%%expect {|
module M : sig end
|}]

(* A crossing pending inside a module unpacking is defaulted at the end of the
   toplevel item. [S] has no values, so the toplevel inclusion check does not
   default it *)
module type S = sig end

type 'a t =
  { f : (module S);
    g : 'a option
  }

module M =
  (val let x @ nonportable =
         (fun () -> { f = (module struct end : S); g = None }) ()
       in
       (x : _ @ portable).f)
[%%expect {|
module type S = sig end
type 'a t = { f : (module S); g : 'a option; }
Line 12, characters 8-9:
12 |        (x : _ @ portable).f)
             ^
Error: This value is "nonportable" but is expected to be "portable".
|}]

(* An inclusion check defaults the crossings it delays *)
module M : sig
  val f : local_ 'a -> local_ 'b -> unit
end = struct
  let f : 'a -> 'b -> unit = fun _ _ -> ()
end
[%%expect {|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   let f : 'a -> 'b -> unit = fun _ _ -> ()
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig val f : 'a -> 'b -> unit end
       is not included in
         sig val f : 'a @ local -> 'b @ local -> unit end
       Values do not match:
         val f : 'a -> 'b -> unit
       is not included in
         val f : 'a @ local -> 'b @ local -> unit
       The type "'a -> 'b -> unit" is not compatible with the type
         "'a @ local -> 'b @ local -> unit"
       Type "'b -> unit" is not compatible with type "'b @ local -> unit"
       The argument mode was expected to be "global"
       because it crosses with something but is "local"
|}]

(* Record mutability is checked at the field's instance type *)

type t = { mutable x : int }
let make () @ portable = { x = 1 }

[%%expect {|
type t = { mutable x : int; }
val make : unit -> t @ portable = <fun>
|}]

type 'a t = { mutable x : 'a }
let make () @ portable = { x = 1 }

[%%expect {|
type 'a t = { mutable x : 'a; }
val make : unit -> int t @ portable = <fun>
|}]

(* Mutable fields kept by a record update are crossed at the instance of
   their type. *)
type 'a u = { mutable m : 'a; k : int }
let update r @ portable = ({ r with k = 1 }, ignore (r.m + 1))
[%%expect {|
type 'a u = { mutable m : 'a; k : int; }
val update : int u -> int u * unit @ portable = <fun>
|}]

(* Pending variables copied by [Subst] *)

let exhaustive (local_ x) =
  ((match x with exception Not_found -> x | y -> y), ignore (x + 1))
[%%expect {|
val exhaustive : int @ local -> int * unit = <fun>
|}]

type _ gadt = Int : int gadt | Bool : bool gadt
[%%expect {|
type _ gadt = Int : int gadt | Bool : bool gadt
|}]

let gadt_branches (type a) (w : a gadt) (local_ x) =
  ((match w with Int -> x | Bool -> x), ignore (x + 1))
[%%expect {|
val gadt_branches : 'a gadt -> int @ local -> int * unit = <fun>
|}]

let newtype = fun (type a) (local_ x) -> (x, ignore (x + 1))
[%%expect {|
val newtype : int @ local -> int * unit = <fun>
|}]

(* Pending variables unified under a GADT equation *)

let gadt_equation : type a. a gadt -> a option = fun w ->
  let r = ref None in
  (match w with Int -> r := Some (1 : a) | Bool -> ());
  !r
[%%expect {|
val gadt_equation : 'a gadt -> 'a option = <fun>
|}]

type 'a field = { fld : 'a }
let gadt_field (type a) (w : a gadt) (y : a) =
  match w with Int -> { fld = y }.fld | Bool -> y
[%%expect {|
type 'a field = { fld : 'a; }
val gadt_field : 'a gadt -> 'a -> 'a = <fun>
|}]

(* Simple abbreviations cannot leak between branches *)
type (_, _) eq = Refl : ('a, 'a) eq

module T : sig
  type t

  type s = t
end = struct
  type t

  type s = t
end

type r =
  { x : int;
    y : int
  }

let f (w : (T.t, r) eq option) (c : T.s) =
  match w with None -> c | Some Refl -> { c with x = 0 }
[%%expect {|
type (_, _) eq = Refl : ('a, 'a) eq
module T : sig type t type s = t end
type r = { x : int; y : int; }
val f : (T.t, r) eq option -> T.s -> T.s = <fun>
|}, Principal{|
type (_, _) eq = Refl : ('a, 'a) eq
module T : sig type t type s = t end
type r = { x : int; y : int; }
Line 19, characters 40-56:
19 |   match w with None -> c | Some Refl -> { c with x = 0 }
                                             ^^^^^^^^^^^^^^^^
Error: This expression has type "r" but an expression was expected of type
         "T.s" = "r"
       This instance of "r" is ambiguous:
       it would escape the scope of its equation
|}]

let f (w : (T.t, r) eq option) (c : T.s) =
  match w with Some Refl -> { c with x = 0 } | None -> c
[%%expect {|
Line 2, characters 55-56:
2 |   match w with Some Refl -> { c with x = 0 } | None -> c
                                                           ^
Error: The value "c" has type "T.s" = "T.t" but an expression was expected of type
         "r"
|}]

module type S = sig
  val v : int
end

type 'a t =
  { f : (module S);
    g : 'a option
  }

module rec A : sig
  val v : int
end =
  (val let x @ nonportable =
         (fun () ->
           { f =
               (module struct
                 let v = 1
               end : S);
             g = None
           })
           ()
       in
       (x : _ @ portable).f)

and B : sig end = struct end
[%%expect {|
module type S = sig val v : int end
type 'a t = { f : (module S); g : 'a option; }
Line 23, characters 8-9:
23 |        (x : _ @ portable).f)
             ^
Error: This value is "nonportable" but is expected to be "portable".
|}]

let f () =
  let module M = struct
    module rec A : sig
      val r : (unit -> unit) option ref
    end = struct
      let r = ref None

      let g (x @ nonportable) = r := Some (x : _ @ portable)
    end

    and B : sig end = struct end
  end in
  ()
[%%expect {|
Line 8, characters 43-44:
8 |       let g (x @ nonportable) = r := Some (x : _ @ portable)
                                               ^
Error: This value is "nonportable" but is expected to be "portable".
|}]

module F (X : sig
  type t
end) =
struct
  module type S = sig
    val v : int
  end

  module type T = sig
    val v : X.t
  end

  type _ w = W : (module S) w

  let f (local_ p : _ * (module T) w) = match p with x, W -> [x]
end
[%%expect {|
Line 15, characters 62-63:
15 |   let f (local_ p : _ * (module T) w) = match p with x, W -> [x]
                                                                   ^
Error: This value is "local" to the parent region
         because it is an element of the tuple at line 15, characters 46-47
         which is "local" to the parent region.
       However, the highlighted expression is expected to be "global"
         because it is contained (via constructor "::") in the value at line 15, characters 61-64
         which is expected to be "global" because it is an allocation
         which is expected to be "local" to the parent region or "global"
         because it is a function return value.
         Hint: Use exclave_ to return a local value.
|}]
