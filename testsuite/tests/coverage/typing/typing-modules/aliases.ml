(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-modules/aliases.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(* Counter example: why we need to be careful with PR#6307 *)
module Int = struct type t = int let compare = compare end
[%%expect.type {|
module Int : sig type t = int val compare : 'a -> 'a -> int end
|}]
module SInt = Set.Make(Int)
[%%expect.type {|
module SInt :
  sig
    type elt = Int.t
    type t = Set.Make(Int).t
    val empty : t
    val add : elt -> t -> t
    val singleton : elt -> t
    val remove : elt -> t -> t
    val union : t -> t -> t
    val inter : t -> t -> t
    val disjoint : t -> t -> bool
    val diff : t -> t -> t
    val cardinal : t -> int
    val elements : t -> elt list
    val min_elt : t -> elt
    val min_elt_opt : t -> elt option
    val max_elt : t -> elt
    val max_elt_opt : t -> elt option
    val choose : t -> elt
    val choose_opt : t -> elt option
    val find : elt -> t -> elt
    val find_opt : elt -> t -> elt option
    val find_first : (elt -> bool) -> t -> elt
    val find_first_opt : (elt -> bool) -> t -> elt option
    val find_last : (elt -> bool) -> t -> elt
    val find_last_opt : (elt -> bool) -> t -> elt option
    val iter : (elt -> unit) -> t -> unit
    val fold : (elt -> 'acc -> 'acc) -> t -> 'acc -> 'acc
    val map : (elt -> elt) -> t -> t
    val filter : (elt -> bool) -> t -> t
    val filter_map : (elt -> elt option) -> t -> t
    val partition : (elt -> bool) -> t -> t * t
    val split : elt -> t -> t * bool * t
    val is_empty : t -> bool
    val mem : elt -> t -> bool
    val equal : t -> t -> bool
    val compare : t -> t -> int
    val subset : t -> t -> bool
    val for_all : (elt -> bool) -> t -> bool
    val exists : (elt -> bool) -> t -> bool
    val to_list : t -> elt list
    val of_list : elt list -> t
    val to_seq_from : elt -> t -> elt Seq.t
    val to_seq : t -> elt Seq.t
    val to_rev_seq : t -> elt Seq.t
    val add_seq : elt Seq.t -> t -> t
    val of_seq : elt Seq.t -> t
  end
|}]
type (_,_) eq = Eq : ('a,'a) eq
[%%expect.type {|
type (_, _) eq = Eq : ('a, 'a) eq
|}]
type wrap = W of (SInt.t, SInt.t) eq
[%%expect.type {|
type wrap = W of (SInt.t, SInt.t) eq
|}]

module M = struct
  module I = Int
  type wrap' = wrap = W of (Set.Make(Int).t, Set.Make(I).t) eq
end
[%%expect.type {|
module M :
  sig
    module I = Int @@ portable
    type wrap' = wrap = W of (Set.Make(Int).t, Set.Make(I).t) eq
  end
|}]
module type S = module type of M [@remove_aliases]
[%%expect.type {|
module type S =
  sig
    module I = Int @@ portable
    type wrap' = wrap = W of (Set.Make(Int).t, Set.Make(I).t) eq
  end
|}]

module Int2 = struct type t = int let compare x y = compare y x end
[%%expect.type {|
module Int2 : sig type t = int val compare : 'a -> 'a -> int end
|}]
module type S' = sig
  module I = Int2
  include S with module I := I
end
[%%expect.error {|
File "_", line 2, characters 10-30:
Error: In this with constraint, the new definition of I
       does not match its original definition in the constrained signature:
       Modules do not match: (module Int2) is not included in (module Int)
|}]
;;

(* CR zqian: the following should pass with module mode crossing *)
module X = struct module N = struct end end
[%%expect.type {|
module X : sig module N : sig end end
|}]
module Y : sig
  module type S = sig module N = X.N end
end = struct
  module type S = module type of struct include X end
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig module type S = sig module N = X.N @@ stateless end end
       is not included in
         sig module type S = sig module N = X.N end end
       Module type declarations do not match:
         module type S = sig module N = X.N @@ stateless end
       does not match
         module type S = sig module N = X.N end
       The second module type is not included in the first
       At position module type S = <here>
       Module types do not match:
         sig module N = X.N end
       is not equal to
         sig module N = X.N @@ stateless end
       At position module type S = <here>
       Modalities on N do not match:
       The second is stateless and the first is not.
|}]
;;
