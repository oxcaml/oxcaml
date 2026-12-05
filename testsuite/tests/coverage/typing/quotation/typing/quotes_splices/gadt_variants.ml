(* TEST
 flags = "-extension runtime_metaprogramming";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/quotation/typing/quotes_splices/gadt_variants.ml, an expect test. *)

#syntax quotations on

(* In a pattern of a later stage, an equation between types of an earlier
   stage is not added to the environment: the pattern below is accepted
   although its types are incompatible, and gives no equation. (Quotes are
   only type-checked, in [module type of], so that no code using them is
   compiled.) *)

type va = [`A]
[%%expect.type {|
type va = [ `A ]
|}]
type vb = [`B]
[%%expect.type {|
type vb = [ `B ]
|}]


module type S = module type of struct
  let g () = <[ fun (Stdlib.Type.Equal : ($va, $vb) Stdlib.Type.eq) -> () ]>
end
[%%expect.type {|
module type S =
  sig
    val g : unit -> <[($(va), $(vb)) Type.eq -> unit]> expr @@ stateless
  end
|}]


module type S = module type of struct
  let g (type a b) (Equal : (a, [`A]) Type.eq) (Equal : (b, [`B]) Type.eq) () =
    <[ fun (Stdlib.Type.Equal : ($a, $b) Stdlib.Type.eq) -> () ]>
end
[%%expect.type {|
module type S =
  sig
    val g :
      ('a, [ `A ]) Type.eq ->
      ('b, [ `B ]) Type.eq -> unit -> <[($('a), $('b)) Type.eq -> unit]> expr
      @@ stateless
  end
|}]


module type S = module type of struct
  let g () = <[ fun (Stdlib.Type.Equal : ($([`A]), $([`B])) Stdlib.Type.eq) -> () ]>
end
[%%expect.type {|
module type S =
  sig
    val g : unit -> <[($([ `A ]), $([ `B ])) Type.eq -> unit]> expr @@
      stateless
  end
|}]

