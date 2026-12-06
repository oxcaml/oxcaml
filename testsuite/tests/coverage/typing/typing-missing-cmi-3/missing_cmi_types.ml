(* TEST
 readonly_files = "missing_original.ml missing_middle.ml";
 setup-ocamlc.byte-build-env;
 module = "missing_original.ml";
 ocamlc.byte;
 module = "missing_middle.ml";
 ocamlc.byte;
 script = "rm -f missing_original.cmi";
 script;
 flags += " -I ocamlc.byte";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-missing-cmi-3/missing_cmi_types.ml, an expect test. *)



(* The type checker works with types whose declarations are in a missing cmi
   file, treating them as abstract types of unknown variance. *)

let y = ([] : 'a Missing_middle.u list)


let y = (fun x -> x) ([] : 'a Missing_middle.u list)
[%%expect.error {|
File "_", line 1, characters 4-5:
Error: The type of this expression, '_a Missing_middle.u list,
       contains the non-generalizable type variable(s): '_a.
       (see manual section 6.1.2)
|}]


(* CR-someday: checking this match crashes with [Not_found]. *)
(* Moved to missing_cmi_types_crash.ml: the compiler fails, which oxpect can't record as it compiles the test as one file. *)

let f () = (Obj.magic 0 : Missing_middle.s list)


let f () = match (Obj.magic 0 : Missing_middle.s) with { f } -> f
[%%expect.error {|
File "_", line 1, characters 57-58:
Error: Unbound record field f
|}]


let f : int Missing_middle.u Missing_middle.g -> unit =
  function Missing_middle.G -> ()
[%%expect.warn {|
File "_", line 1, characters 2-33:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: H
|}]


let f : int Missing_middle.u Missing_middle.g -> unit =
  function Missing_middle.G -> () | Missing_middle.H -> ()


type (_, _) eq = Refl : ('a, 'a) eq
let f (type a) (e : (a Missing_middle.u, int Missing_middle.u) eq) =
  match e with Refl -> ()


type _ t =
  | A : [`X of int Missing_middle.u] t
  | B : [`X of string Missing_middle.u] t
let f : [`X of int Missing_middle.u] t -> unit = function A -> ()
[%%expect.warn {|
File "_", line 1, characters 49-65:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: B
|}]


let f () =
  let module M = struct type t = T end in
  ([] : M.t Missing_middle.u list)
[%%expect.error {|
File "_", line 2, characters 2-34:
Error: This expression has type M.t Missing_original.t list
       but an expression was expected of type 'a
       The type constructor M.t would escape its scope
|}]


let f (o : Missing_middle.obj) = (o :> < m : int Missing_middle.u >)


let f (x : int Missing_middle.pv) = (x :> [ `A of int Missing_middle.u | `B ])


let f (o : < m : 'a. 'a Missing_middle.u -> unit >) = o


type r = { p : 'a. 'a Missing_middle.u -> 'a Missing_middle.u }


(* Comparing GADT indices: a missing declaration may be anything. *)

module M = struct type r = { x : int Missing_middle.u } end
module N = struct type r = { x : int * int } end
type _ t = A : [`X of M.r] t | B : [`X of N.r] t
let f : [`X of M.r] t -> unit = function A -> ()
[%%expect.warn {|
File "_", line 1, characters 32-48:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: B
|}]


(* Checking that univars don't escape through a missing declaration. *)

type t2 = < m : 'a. 'a * 'foo > as 'foo
let f (x : Missing_middle.rec_obj) : t2 = x
[%%expect.error {|
File "_", line 1, characters 42-43:
Error: The value x has type Missing_middle.rec_obj
       but an expression was expected of type t2
       The method m has type
       'c. 'c * 'a Missing_original.t * < m : 'c. 'b > as 'b,
       but the expected method type was 'a. 'a * < m : 'a. 'd > as 'd
       The universal variable 'a would escape its scope
|}]

