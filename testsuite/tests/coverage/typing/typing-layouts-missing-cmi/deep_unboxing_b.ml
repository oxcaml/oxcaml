(* Types that take 101 steps of unboxing to reach a type of [Fallback_a]: one
   more than the compiler looks through. *)
type 'a w = { w : 'a } [@@unboxed]
type 'a w10 = 'a w w w w w w w w w w
type deep = Fallback_a.t w10 w10 w10 w10 w10 w10 w10 w10 w10 w10 w
type r = { d : deep; n : int }
type pr = { mutable pd : #(deep * float#); ps : string }

(* The same, for a product. *)
type ('a : value & float64) pw = #{ p : 'a }
type 'a pw10 = 'a pw pw pw pw pw pw pw pw pw pw
type deepp =
  Fallback_a.pair pw10 pw10 pw10 pw10 pw10 pw10 pw10 pw10 pw10 pw10 pw
type m = { dp : deepp; s : string }

(* A type whose layout is that of its argument, which is in [Fallback_a]. *)
type ('a : any) aw = { aw : 'a } [@@unboxed]
type ar = { ad : Fallback_a.t aw; an : int }
