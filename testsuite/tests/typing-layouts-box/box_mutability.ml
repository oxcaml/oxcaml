(* TEST
 include stdlib_stable;
 flags = "-extension layouts_alpha";
 flambda2;
 {
   native;
 }{
   flags = "-extension layouts_alpha -O3";
   native;
 }{
   bytecode;
 }
*)

(* A box that may be mutable must be a fresh block, and reading it must see
   the latest writes. These would fail with [-O3] if a box were wrongly
   treated as immutable. *)

external box : ('a : any). ('a[@local_opt]) -> ('a box[@local_opt]) = "%box"
[@@layout_poly]
external unbox : ('a : any). ('a box[@local_opt]) -> ('a[@local_opt])
  = "%unbox" [@@layout_poly]

type inner = #{ ix : int; iy : int }
type outer = { mutable u : inner; tag : int }

(* Aliasing and mutability. This test would fail on bytecode if [box] did not
   deeply copy.

   If we said that the boxed version was [Immutable], optimizations
   could cause a stale value to be read. Similarly, two different allocations
   could be CSE-ed away. *)
let () =
  let un = #{ u = #{ ix = Sys.opaque_identity 1; iy = 2 }; tag = 7 } in
  let r1 = (box un : outer @ global) in
  let r2 = (box un : outer @ global) in
  assert (r1 != r2);
  (* Write into the nested product in place. *)
  Stdlib_stable.Idx_mut.set r1 (.u.#ix) 10;
  assert (r1.u.#ix = 10 && r2.u.#ix = 1 && un.#u.#ix = 1);
  (* Replace the nested product wholesale. *)
  r1.u <- #{ ix = 20; iy = 30 };
  assert (r1.u.#iy = 30 && r2.u.#iy = 2 && un.#u.#iy = 2)

(* In bytecode unboxed products are blocks, so [unbox] must copy deeply.
   Such records may be mutable, so unboxing must read the current contents. *)

let read_write_read (r : outer) =
  let before = unbox r in
  (* Write into the nested product in place. *)
  Stdlib_stable.Idx_mut.set r (.u.#ix) 10;
  let after = unbox r in
  assert (before.#u.#ix = 1 && after.#u.#ix = 10);
  (* Replace the nested product wholesale. *)
  r.u <- #{ ix = 20; iy = 30 };
  assert (before.#u.#iy = 2 && after.#u.#iy = 2 && (unbox r).#u.#iy = 30)

let () =
  read_write_read (Sys.opaque_identity { u = #{ ix = 1; iy = 2 }; tag = 7 })

(* Abstraction. The client only sees [M.u], an abstract type of layout
   [value & value], so it cannot tell that [u box] is a record with a mutable
   field. [unbox] must still read its current contents, and [box (unbox r)]
   must be a fresh copy. *)
module M : sig
  type u : value & value
  val make : int -> int -> u
  val c : u -> int
  val set_c : u box -> int -> unit
end = struct
  type t = { mutable c : int; d : int }
  type u = t#
  let make c d = #{ c; d }
  let c (#{ c; d = _ } : u) = c
  (* [u box] does not reduce to [t] through the alias, so annotate with [t] *)
  let set_c (r : t) v = r.c <- v
end

let[@inline never] read_set_read r =
  let before = M.c (unbox r) in
  M.set_c r 2;
  let after = M.c (unbox r) in
  let copy = box (unbox r) in
  M.set_c copy 3;
  assert (before = 1 && after = 2 && M.c (unbox r) = 2)

let () = read_set_read (Sys.opaque_identity (box (M.make 1 0)))

(* Polymorphism. Likewise, [unbox] at ['a box] cannot tell that ['a] is the
   unboxed version of a record with a mutable field. *)
type t = { mutable c : int; d : int }

(* Inlined, so that [set] and [get] are known, but [unbox] is still compiled
   at ['a box] *)
let[@inline always] read_set_read_poly (r : ('a : value & value) box) set get =
  let before = get (unbox r) in
  set r;
  let after = get (unbox r) in
  assert (before = 1 && after = 2)

let[@inline never] read_set_read_t (r : t) =
  read_set_read_poly (r : t# box) (fun (r : t) -> r.c <- 2)
    (fun (u : t#) -> u.#c)

let () = read_set_read_t (Sys.opaque_identity { c = 1; d = 0 })
