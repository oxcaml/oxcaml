(* TEST
 flags = "-extension-universe alpha";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-unique/unique_local_module_uses.ml, an expect test. *)

(* The uniqueness analysis doesn't check the inside of a local module, an
   object or a local [open] with the surrounding code: it treats every free
   variable of the module, wherever it occurs inside it, as used aliased. So
   a variable already used as unique can't occur anywhere inside one. *)

let unique_id (x @ unique) = ignore x


(* In mutable variables, and assignments to them. *)
let f () =
  let x = "foo" in
  unique_id x;
  let module M = struct
    let y = let mutable z = x in z
  end in
  ()
[%%expect.warn {|
File "_", line 4, characters 24-25:
Warning 186 [unmutated-mutable]: mutable variable z was never mutated.
|}]
[%%expect.error {|
File "_", line 4, characters 28-29:
Error: This value is used here, but it has already been used as unique at:
File "_", line 2, characters 12-13:
  
|}]


let f () =
  let x = "foo" in
  unique_id x;
  let module M = struct
    let y = let mutable z = "" in z <- x; z
  end in
  ()
[%%expect.error {|
File "_", line 4, characters 39-40:
Error: This value is used here, but it has already been used as unique at:
File "_", line 2, characters 12-13:
  
|}]


(* In the record that an unboxed record update copies. *)
type r = #{ a : string; b : string }
let f () =
  let x = #{ a = "foo"; b = "bar" } in
  unique_id x.#a;
  let module M = struct
    let y = #{ x with a = "baz" }
  end in
  ()
[%%expect.error {|
File "_", line 4, characters 15-16:
Error: This value is used here,
       but part of it has already been used as unique at:
File "_", line 2, characters 12-16:
  
|}]


(* In class initializers and class types. *)
let f () =
  let x = "foo" in
  unique_id x;
  let module M = struct
    class c = object initializer ignore x end
  end in
  ()
[%%expect.error {|
File "_", line 4, characters 40-41:
Error: This value is used here, but it has already been used as unique at:
File "_", line 2, characters 12-13:
  
|}]


(* Declarations contain no uses; the analysis still goes through them. *)
module type T = sig type t end
module type S = sig
  type t
  module type T = T
  kind_ k = value
end
module F (X : sig type t end) = struct type u = X.t end
module G (X : sig type t end) () = struct type v = X.t end
module X = struct
  type t = int
  module type T = T
  kind_ k = value
end
let f () =
  let x = "foo" in
  unique_id x;
  let module M = struct
    type t = int
    include functor F
    include functor G
    type 'a c = 'a list constraint 'a = int
    module type S1 = sig
      type u := int
      module type T0 := T
      [@@@attr]
      kind_ k = value
    end
    module type S2 = S with X
    module type S3 = S with module type T = T
    module type S4 = S with module type T := T
    module type S5 = S with kind_ k = value
    module type S6 = S with kind_ k := value
    class type ct = object
      method m : int
    end
    class type ct2 = object
      inherit ct
      constraint 'a = 'a
      [@@@attr]
    end
    class type ct3 = let open List in object end
    type v = List.(int t)
    type w = [ `A | `B ]
    type w2 = [ w | `C ]
    type z = (type : value)
    class d = object
      [@@@attr]
    end
    class c1 ?(x = 1) () = object method m = x end
    class d1 = c1 ()
    let g ~(call_pos : [%call_pos]) () = call_pos
    let h (f : (repr_ 'a). 'a -> unit) = ()
    type ex = Ex : 'a * ('a -> int) -> ex
    let k1 (Ex (type a) ((v, g) : a * (a -> int))) = g v
    let k2 (List.([] | _ :: _)) = ()
    let k3 (type (a : value)) (v : a) = v
    let o = object method id : 'a. 'a -> 'a = fun v -> v end
    let k4 = o#id 1
    let pf (g : 'a. 'a -> 'a) = g 1
    let k5 = pf (fun v -> v)
    let k6 = [%probe_is_enabled "p"]
    let pf' : ('a. 'a -> 'a) -> int = fun g -> g 1
    class c2 a ~b = object method m : int = a + b end
    class d2 = c2 ~b:1
    type cp = call_pos:[%call_pos] -> unit -> unit
    type o1 = < m : int >
    type o2 = < o1; n : int >
    let k9 (s : string) = String.length (borrow_ s)
    let k10 = fun (type (a : value)) (v : a) -> v
    let k7 (i : (string array, string) idx_mut) = (.idx_mut(i))
    module type P = sig
      val p : layout_ l. ('a : l). 'a -> 'a
    end
    let y = x
  end in
  ()
[%%expect.warn {|
File "_", line 12, characters 6-21:
Warning 191 [unused-kind-declaration]: unused kind k.
|}]
[%%expect.error {|
File "_", line 60, characters 12-13:
Error: This value is used here, but it has already been used as unique at:
File "_", line 2, characters 12-13:
  
File "_", line 47, characters 32-35:
Error: Undefined probe name `p' used in %probe_is_enabled. Not found [%probe "p" ...] in the same compilation unit.
|}]

