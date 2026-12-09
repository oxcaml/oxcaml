(* TEST
 flags = "-extension omnidirectionality";
 expect;
*)

(* Mode crossing waits for the type variables that a type's kind depends on. *)

(* unify3 is used due to application introducing a local region while
   typechecking the spine. *)
let unify3 (_ : 'a) (_ : 'a) (_ : 'a) = ()
let unify (_ : 'a) (_ : 'a) = ()
[%%expect{|
val unify3 : 'a -> 'a -> 'a -> unit = <fun>
val unify : 'a -> 'a -> unit = <fun>
|}]

let f (local_ x) = (x, ignore (x + 1))
[%%expect {|
val f : int @ local -> int * unit = <fun>
|}]

let f (local_ x) = (x, ignore (x ^ ""))
[%%expect{|
Line 1, characters 20-21:
1 | let f (local_ x) = (x, ignore (x ^ ""))
                        ^
Error: This value is "local" to the parent region
       but is expected to be "global"
         because it is an element of the tuple at line 1, characters 19-39
         which is expected to be "global" because it is an allocation
         which is expected to be "local" to the parent region or "global"
         because it is a function return value.
         Hint: Use exclave_ to return a local value.
|}]

let f (x @ nonportable) = ((x : _ @ portable), ignore (x = Some 1))
[%%expect{|
val f : int option -> int option * unit = <fun>
|}]

let f (x @ nonportable) =
  ((x : _ @ portable), unify3 x (Some None) (Some (Some 1)))
[%%expect{|
val f : int option option -> int option option * unit = <fun>
|}]

let f (x @ nonportable) y = ((x : _ @ portable), unify3 x y 1)
[%%expect{|
val f : int -> int -> int * unit = <fun>
|}]

let f (x @ nonportable) =
  ((x : _ @ portable), unify x (Some (fun () -> ())))
[%%expect{|
Line 2, characters 4-5:
2 |   ((x : _ @ portable), unify x (Some (fun () -> ())))
        ^
Error: This value is "nonportable" but is expected to be "portable".
|}]


let f (x @ nonportable) =
  ((x : _ @ portable), unify x (Some None), unify x (Some (Some (fun () -> ()))))
[%%expect{|
Line 2, characters 4-5:
2 |   ((x : _ @ portable), unify x (Some None), unify x (Some (Some (fun () -> ()))))
        ^
Error: This value is "nonportable" but is expected to be "portable".
|}]

(* CR-soon omni: this test should change once defaulting is lazier *)
let f (x @ nonportable) =
  ((x : _ @ portable), unify x (Some None), unify x (Some (Some 1)))
[%%expect{|
Line 2, characters 4-5:
2 |   ((x : _ @ portable), unify x (Some None), unify x (Some (Some 1)))
        ^
Error: This value is "nonportable" but is expected to be "portable".
|}]

(* Reported examples *)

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
Line 3, characters 2-6:
3 |   loop 0
      ^^^^
Error: This value is "local"
         because it is allocated at line 2, characters 15-53 containing data
         which is "local" to the parent region
         because it closes over the value "r" at line 2, characters 27-28
         which is "local" to the parent region.
       However, the highlighted expression is expected to be "local" to the parent region or "global"
         because it is the function in a tail call.
|}]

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

(* Other crossing sites *)

let alias (local_ x) = match x with (_ as y) -> (y, ignore (y + 1))
[%%expect {|
val alias : int @ local -> int * unit = <fun>
|}]

let array (local_ x) = ([| x |], ignore (x + 1))
[%%expect {|
val array : int @ local -> int array * unit = <fun>
|}]

let return (local_ x) = exclave_ (fun y -> (y, ignore (y + 1))) x
[%%expect {|
val return : int @ local -> int * unit @ local = <fun>
|}]

type 'a box = { contents : 'a }
let field (local_ r) = (r.contents, ignore (r.contents + 1))
[%%expect {|
type 'a box = { contents : 'a; }
val field : int box @ local -> int * unit = <fun>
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

(* CR-soon omni: rejected due to eager defaulting *)
let f (x @ nonportable) =
  ((x : _ @ portable), (match x with Some 1 -> () | _ -> ()))
[%%expect {|
Line 2, characters 4-5:
2 |   ((x : _ @ portable), (match x with Some 1 -> () | _ -> ()))
        ^
Error: This value is "nonportable" but is expected to be "portable".
|}]

(* CR-soon omni: rejected due to eager defaulting *)
let f (x @ nonportable) =
  let p = ((x : _ @ portable), ()) in
  ignore (x = Some 1);
  p
[%%expect {|
Line 2, characters 12-13:
2 |   let p = ((x : _ @ portable), ()) in
                ^
Error: This value is "nonportable" but is expected to be "portable".
|}]

(* Toplevel edge case *)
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

module M : sig end = struct
  (* [check_coercions] registers a crossing after the class's level has been
     drained. *)
  class ['a] c =
    object (self)
      method m : local_ 'a -> unit = fun _ -> ()

      method coerce = (self :> 'a c)
    end
end
[%%expect {|
module M : sig end
|}]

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
       The argument mode was expected to be "global"
       because it crosses with something but is "local"
|}]
