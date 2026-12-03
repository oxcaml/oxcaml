(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-recmod/signature_items.ml, an expect test. *)

(* The signatures of recursive modules are first approximated, item by item,
   before they are checked. Each kind of signature item can appear in them:
   substitutions are removed, anonymous modules are dropped, and the other
   items are kept. *)
module type S = sig type t val x : t end
[%%expect.type {|
module type S = sig type t val x : t end
|}]

module rec M : sig
  type s := int
  module _ : S
  module L := List
  module rec A : sig type a end and B : sig type b = A.a end
  include S @@ portable
  module F : functor () (_ : S) -> S
  type u = s L.t * t
end = struct
  module _ = struct type t = int let x = 0 end
  module rec A : sig type a end = struct type a end
  and B : sig type b = A.a end = struct type b = A.a end
  type t = int
  let x = 0
  module F () (_ : S) = struct type t = int let x = 0 end
  type u = int list * t
end
[%%expect.type {|
module rec M :
  sig
    module rec A : sig type a end
    and B : sig type b = A.a end
    type t
    val x : t @@ portable
    module F : functor () -> S -> S
    type u = int List.t * t
  end
|}]


(* A module substitution by a module that is not an alias, and a destructive
   kind constraint after another item. *)
module P = struct type t end
[%%expect.type {|
module P : sig type t end
|}]
module rec R : sig
  module M := P
  type u = M.t
  module N : sig type t kind_ k end with kind_ k := value
end = R
[%%expect.type {|
module rec R : sig type u = P.t module N : sig type t end end
|}]

