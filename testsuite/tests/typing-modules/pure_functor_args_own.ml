(* TEST
 flags = "-pure-functor-args";
 expect;
*)

(* The result type of an impure functor loses the paths that apply functors
   to its own modules ([G(N)] for its submodule [N]): otherwise [F(A).u]
   could expand to [G(F(A).N).t], with the impure [F(A)] in a functor
   argument. The body is typed as usual. *)

module type S = sig type t end
module B = struct type t = int end
module G (X : S) = struct type t end [@@pure]
module GL (X : S) = struct type t = X.t list end [@@pure]
module Cmp (X : S) = struct type witness end [@@pure]
[%%expect{|
module type S = sig type t end
module B : sig type t = int end
module G : functor [@pure] (X : S) -> sig type t end
module GL : functor [@pure] (X : S) -> sig type t = X.t list end
module Cmp : functor [@pure] (X : S) -> sig type witness end
|}]

(* Inside the body, applications to local modules keep their paths *)
module H1 (X : S) = struct
  module T = struct type t = X.t let r = ref 0 end
  module C = Cmp (T)
  let same (x : C.witness) : C.witness = x
  type u = G(T).t
  type v = GL(T).t
  type w = T.t
end
[%%expect{|
module H1 :
  functor (X : S) ->
    sig
      module T : sig type t = X.t val r : int ref end
      module C : sig type witness end
      val same : C.witness -> C.witness
      type u
      type v = T.t list
      type w = T.t
    end
|}]

(* Nor does a value whose type mentions such an application, through the
   earlier [C] *)
module H1' (X : S) = struct
  module T = struct type t = X.t let r = ref 0 end
  module C = Cmp (T)
  let same (x : C.witness) : Cmp(T).witness = x
end
[%%expect{|
module H1' :
  functor (X : S) ->
    sig
      module T : sig type t = X.t val r : int ref end
      module C : sig type witness end
      val same : C.witness -> C.witness
      type nonrec Cmp(T).witness = C.witness
    end
|}]

(* Outside, [u] is abstract, [v] is expanded and [w] is unchanged *)
type t1 = H1(B).u
let f (x : t1) : int = x
[%%expect{|
type t1 = H1(B).u
Line 2, characters 23-24:
2 | let f (x : t1) : int = x
                           ^
Error: The value "x" has type "t1" = "H1(B).u"
       but an expression was expected of type "int"
|}]

let f (x : H1(B).v) : int list = x
let g (x : H1(B).w) : int = x
[%%expect{|
val f : H1(B).v -> int list = <fun>
val g : H1(B).w -> int = <fun>
|}]

(* Bindings of the application lose the equations too *)
module M = H1 (B)
let f (x : M.u) : G(M.T).t = x
[%%expect{|
module M :
  sig
    module T : sig type t = B.t val r : int ref end
    module C : sig type witness = H1(B).C.witness end
    val same : C.witness -> C.witness
    type u = H1(B).u
    type v = T.t list
    type w = T.t
  end
Line 2, characters 29-30:
2 | let f (x : M.u) : G(M.T).t = x
                                 ^
Error: The value "x" has type "M.u" = "H1(B).u"
       but an expression was expected of type "G(M.T).t"
|}]

(* The Comparable.Make(T) pattern: including an application to a local
   module works, and the included types become abstract outside *)
module Make (X : S) = struct
  type witness
  let compare (_ : X.t) (_ : X.t) = 0
end [@@pure]
module H10 (X : S) = struct
  module T = struct
    module Key = struct type t = X.t end
    type t = Key.t
    let r = ref 0
    include Make (Key)
  end
  include Make (T)
  let w : witness option = None
  let tw : T.witness option = None
end
module M10 = H10 (B)
let f (x : M10.witness option) = x = M10.w
[%%expect{|
module Make :
  functor [@pure] (X : S) ->
    sig type witness val compare : X.t -> X.t -> int end
module H10 :
  functor (X : S) ->
    sig
      module T :
        sig
          module Key : sig type t = X.t end
          type t = Key.t
          val r : int ref
          type witness
          val compare : Key.t -> Key.t -> int
        end
      type witness
      val compare : T.t -> T.t -> int
      val w : witness option
      val tw : T.witness option
    end
module M10 :
  sig
    module T :
      sig
        module Key : sig type t = B.t end
        type t = Key.t
        val r : int ref
        type witness = H10(B).T.witness
        val compare : Key.t -> Key.t -> int
      end
    type witness = H10(B).witness
    val compare : T.t -> T.t -> int
    val w : witness option
    val tw : T.witness option
  end
val f : M10.witness option -> bool = <fun>
|}]

(* Later occurrences of a removed path become an earlier own type defined as
   it (the first one), so that re-exports stay equal *)
module Make2 (X : S) (Y : S) = struct
  type t
  let v : t option = None
end [@@pure]
module H11 (X : S) = struct
  let r = ref 0
  module Raw = struct type t = X.t end
  module V = G (Raw)
  include V
  module W = G (Raw)
  module V2 = struct include V end
  let x : G(Raw).t option = None
  module Feed = struct type t = X.t end
  module Sub = Make2 (Feed) (B)
  module S2 = struct include Sub let extra = 1 end
end
module M11 = H11 (B)
let f (x : M11.t) : M11.V.t = x
let g (x : M11.W.t) : M11.V2.t = x
let h (x : M11.V.t option) = x = M11.x
let i (x : M11.S2.t option) = x = M11.Sub.v
[%%expect{|
module Make2 :
  functor [@pure] (X : S) (Y : S) -> sig type t val v : t option end
module H11 :
  functor (X : S) ->
    sig
      val r : int ref
      module Raw : sig type t = X.t end
      module V : sig type t end
      type t = V.t
      module W : sig type t = V.t type nonrec G(Raw).t = V.t end
      module V2 : sig type t = V.t type nonrec G(Raw).t = V.t end
      val x : V.t option
      module Feed : sig type t = X.t end
      module Sub : sig type t val v : t option end
      module S2 :
        sig
          type t = Sub.t
          val v : t option
          val extra : int
          type nonrec Make2(Feed)(B).t = Sub.t
        end
      type nonrec G(Raw).t = V.t
      type nonrec Make2(Feed)(B).t = Sub.t
    end
module M11 :
  sig
    val r : int ref
    module Raw : sig type t = B.t end
    module V : sig type t = H11(B).V.t end
    type t = V.t
    module W : sig type t = V.t type nonrec G(Raw).t = V.t end
    module V2 : sig type t = V.t type nonrec G(Raw).t = V.t end
    val x : V.t option
    module Feed : sig type t = B.t end
    module Sub : sig type t = H11(B).Sub.t val v : t option end
    module S2 :
      sig
        type t = Sub.t
        val v : t option
        val extra : int
        type nonrec Make2(Feed)(B).t = Sub.t
      end
    type nonrec G(Raw).t = V.t
    type nonrec Make2(Feed)(B).t = Sub.t
  end
val f : M11.t -> M11.V.t = <fun>
val g : M11.W.t -> M11.V2.t = <fun>
val h : M11.V.t option -> bool = <fun>
val i : M11.S2.t option -> bool = <fun>
|}]

(* Paths in submodules and inner functors, and aliases *)
module H12 (X : S) = struct
  let r = ref 0
  module A = struct
    module N = struct type t = X.t end
    module V = G (N)
  end
  type u = G(A.N).t
  module B2 = struct include A end
  module C = A.N
  type w = G(C).t
  module K (Y : S) = struct
    module Q = G (Y)
    type z = G(Y).t * G(A.N).t
  end
  type after = G(A.N).t
end
[%%expect{|
module H12 :
  functor (X : S) ->
    sig
      val r : int ref
      module A :
        sig module N : sig type t = X.t end module V : sig type t end end
      type u = A.V.t
      module B2 : sig module N = A.N module V = A.V end
      module C = A.N
      type w = A.V.t
      module K :
        functor [@pure] (Y : S) ->
          sig
            module Q : sig type t = G(Y).t end
            type z = G(Y).t * A.V.t
            type nonrec G(A.N).t = A.V.t
          end
      type after = A.V.t
      type nonrec G(A.N).t = A.V.t
    end
|}]

(* A module of the body defined as a parameter (a copy, not an alias) is
   that parameter, and one defined as a pure application of parameters is
   that application: they replace it instead *)
module Imp (X : S) = struct let r = ref 0 type t end
module HC (X : S) = struct
  let r = ref 0
  module P = X
  module GP = G (P)
  type u = G(P).t
  module Q = struct module P2 = X end
  type v = G(Q.P2).t
  module W = GL (X)
  type w = G(W).t
end
module MC = HC (B)
let f (x : MC.u) : G(B).t = x
let g (x : MC.v) : G(B).t = x
let h (x : MC.w) : G(GL(B)).t = x
let k (x : MC.GP.t) : G(B).t = x
[%%expect{|
module Imp : functor (X : S) -> sig val r : int ref type t end
module HC :
  functor (X : S) ->
    sig
      val r : int ref
      module P : sig type t = X.t end
      module GP : sig type t = G(X).t type nonrec G(P).t = G(X).t end
      type u = G(X).t
      module Q : sig module P2 : sig type t = X.t end end
      type v = G(X).t
      module W : sig type t = X.t list end
      type w = G(GL(X)).t
      type nonrec G(P).t = G(X).t
      type nonrec G(Q.P2).t = G(X).t
      type nonrec G(W).t = G(GL(X)).t
    end
module MC :
  sig
    val r : int ref
    module P : sig type t = B.t end
    module GP : sig type t = G(B).t type nonrec G(P).t = G(B).t end
    type u = G(B).t
    module Q : sig module P2 : sig type t = B.t end end
    type v = G(B).t
    module W : sig type t = B.t list end
    type w = G(GL(B)).t
    type nonrec G(P).t = G(B).t
    type nonrec G(Q.P2).t = G(B).t
    type nonrec G(W).t = G(GL(B)).t
  end
val f : MC.u -> G(B).t = <fun>
val g : MC.v -> G(B).t = <fun>
val h : MC.w -> G(GL(B)).t = <fun>
val k : MC.GP.t -> G(B).t = <fun>
|}]

(* But not sealed modules, impure applications, or modules of signatures,
   whose implementations may differ *)
module HC2 (X : S) = struct
  let r = ref 0
  module Sealed = (X : S)
  type s = G(Sealed).t
  module I = Imp (X)
  type i = G(I).t
end
module type FC =
  functor (X : S) -> sig module P : S with type t = X.t type u = G(P).t end
[%%expect{|
module HC2 :
  functor (X : S) ->
    sig
      val r : int ref
      module Sealed : S
      type s
      module I : sig val r : int ref type t = Imp(X).t end
      type i
    end
module type FC =
  functor (X : S) -> sig module P : sig type t = X.t end type u end
|}]

(* A type defined as a removed path to a private row type (strengthening
   drops row types) becomes a private row type again, with its own row type,
   so that it still matches the signature it came from *)
module type K = sig
  module Key : sig type t = private [> `A ] val to_string : t -> string end
end
module GK (X : S) : K = struct
  module Key = struct type t = [ `A | `B ] let to_string _ = "" end
end
module HK (X : S) = struct
  let r = ref 0
  module N = struct type t = X.t end
  include GK (N)
  type u = GK(N).Key.t
end
module HK' : functor (X : S) -> sig module N : S include K end = HK
[%%expect{|
module type K =
  sig
    module Key : sig type t = private [> `A ] val to_string : t -> string end
  end
module GK : functor [@pure] (X : S) -> K
module HK :
  functor (X : S) ->
    sig
      val r : int ref
      module N : sig type t = X.t end
      module Key :
        sig type t = private [> `A ] val to_string : t -> string end
      type u = Key.t
      type nonrec GK(N).Key.t = Key.t
    end
module HK' :
  functor (X : S) ->
    sig
      module N : S
      module Key :
        sig type t = private [> `A ] val to_string : t -> string end
    end
|}]

(* Copies through earlier copies, [include]s of paths, and modules inside
   copies *)
module type Arg = sig
  module Types : S
  module Reader : sig module Activity : S end
  type x = G(Types).t
end
module HI (M : Arg) = struct
  include M
  let r = ref 0
  module Activity = M.Reader.Activity
  module MT = G (Activity)
  type u = G(Reader.Activity).t
  module L = M.Types
  module W = GL (L)
  type w = G(W).t
end
module HI2 (E : Arg) = struct
  let r = ref 0
  module E' = E
  module D = G (E'.Types)
end
[%%expect{|
module type Arg =
  sig
    module Types : S
    module Reader : sig module Activity : S end
    type x = G(Types).t
  end
module HI :
  functor (M : Arg) ->
    sig
      module Types : sig type t = M.Types.t end
      module Reader :
        sig module Activity : sig type t = M.Reader.Activity.t end end
      type x = G(M.Types).t
      val r : int ref
      module Activity : sig type t = M.Reader.Activity.t end
      module MT :
        sig
          type t = G(M.Reader.Activity).t
          type nonrec G(Activity).t = G(M.Reader.Activity).t
        end
      type u = G(M.Reader.Activity).t
      module L : sig type t = M.Types.t end
      module W : sig type t = L.t list end
      type w = G(GL(M.Types)).t
      type nonrec G(Types).t = G(M.Types).t
      type nonrec G(Activity).t = G(M.Reader.Activity).t
      type nonrec G(Reader.Activity).t = G(M.Reader.Activity).t
      type nonrec G(W).t = G(GL(M.Types)).t
    end
module HI2 :
  functor (E : Arg) ->
    sig
      val r : int ref
      module E' :
        sig
          module Types : sig type t = E.Types.t end
          module Reader :
            sig module Activity : sig type t = E.Reader.Activity.t end end
          type x = G(E.Types).t
          type nonrec G(Types).t = G(E.Types).t
        end
      module D :
        sig
          type t = G(E.Types).t
          type nonrec G(E'.Types).t = G(E.Types).t
        end
      type nonrec G(E'.Types).t = G(E.Types).t
    end
|}]

(* The same with shadowing (the body is then wrapped in a constraint) *)
module type ArgP = sig
  module A : sig module Key : S module M : sig type t = G(Key).t end end
  module P : S
end
module HSh (M : ArgP) = struct
  include M
  module P = M.P
  module Arg = M
  let r = ref 0
end
[%%expect{|
module type ArgP =
  sig
    module A : sig module Key : S module M : sig type t = G(Key).t end end
    module P : S
  end
module HSh :
  functor (M : ArgP) ->
    sig
      module A :
        sig
          module Key : sig type t = M.A.Key.t end
          module M :
            sig type t = G(M.A.Key).t type nonrec G(Key).t = G(M.A.Key).t end
          type nonrec G(Key).t = G(M/2.A.Key).t
        end
      module P : sig type t = M.P.t end
      module Arg :
        sig
          module A :
            sig
              module Key : sig type t = M.A.Key.t end
              module M :
                sig
                  type t = G(M.A.Key).t
                  type nonrec G(Key).t = G(M.A.Key).t
                end
              type nonrec G(Key).t = G(M/2.A.Key).t
            end
          module P : sig type t = M.P.t end
          type nonrec G(A.Key).t = G(M.A.Key).t
        end
      val r : int ref
      type nonrec G(A.Key).t = G(M.A.Key).t
      type nonrec G(Arg.A.Key).t = G(M.A.Key).t
    end
|}]

(* Module types of submodules, through copies *)
module Ltl = struct
  module Make (M : S) = struct
    module Expression = struct
      module Open_on_rhs_intf = struct
        module type S = sig type t = M.t val y : G(M).t option end
      end
    end
  end [@@pure]
end
module HL (Field : sig module Message : S end) = struct
  let r = ref 0
  module Field = Field
  module Message = Field.Message
  module Open_on_rhs : Ltl.Make(Message).Expression.Open_on_rhs_intf.S =
    struct type t = Message.t let y = None end
end
[%%expect{|
module Ltl :
  sig
    module Make :
      functor [@pure] (M : S) ->
        sig
          module Expression :
            sig
              module Open_on_rhs_intf :
                sig
                  module type S = sig type t = M.t val y : G(M).t option end
                end
            end
        end
  end
module HL :
  functor (Field : sig module Message : S end) ->
    sig
      val r : int ref
      module Field :
        sig module Message : sig type t = Field.Message.t end end
      module Message = Field.Message
      module Open_on_rhs :
        Ltl.Make(Field/2.Message).Expression.Open_on_rhs_intf.S
      module type Ltl.Make(Field.Message).Expression.Open_on_rhs_intf.S =
        Ltl.Make(Field/2.Message).Expression.Open_on_rhs_intf.S
    end
|}]

(* Values and package types that can't be cleaned get a type or module type
   of their own, defined as the path *)
module Q (X : sig type 'a t end) = struct
  module type Sd = sig type 'a t = 'a X.t end
end [@@pure]
module HS (X : S) = struct
  let r = ref 0
  module N = struct type t = X.t end
  let x : G(N).t option = None
  module Single_level = struct type 'a t = 'a list end
  let f () : (module Q(Single_level).Sd) =
    (module struct type 'a t = 'a list end)
end
module MS = HS (B)
let same = MS.x == MS.x
[%%expect{|
module Q :
  functor [@pure] (X : sig type 'a t end) ->
    sig module type Sd = sig type 'a t = 'a X.t end end
module HS :
  functor (X : S) ->
    sig
      val r : int ref
      module N : sig type t = X.t end
      type nonrec G(N).t
      val x : G(N).t option
      module Single_level : sig type 'a t = 'a list end
      module type Q(Single_level).Sd = sig type 'a t = 'a Single_level.t end
      val f : unit -> (module Q(Single_level).Sd)
    end
module MS :
  sig
    val r : int ref
    module N : sig type t = B.t end
    type nonrec G(N).t = HS(B).G(N).t
    val x : G(N).t option
    module Single_level : sig type 'a t = 'a list end
    module type Q(Single_level).Sd = sig type 'a t = 'a Single_level.t end
    val f : unit -> (module Q(Single_level).Sd)
  end
val same : bool = true
|}]

(* Records whose fields can't be cleaned keep their representation, with
   types of their own for the paths in them *)
module LL (T : S) = struct type 'a t = { v : 'a; w : T.t } end [@@pure]
module MM (T : S) = struct
  module Lane_latch = LL (T)
  module type S = sig
    module O : sig
      type 'a t = { port_id : 'a; lane_latch : 'a Lane_latch.t }
    end
  end
end [@@pure]
module Cap (T : S) : MM(T).S = struct
  module O = struct
    type 'a t = { port_id : 'a; lane_latch : 'a MM(T).Lane_latch.t }
  end
end [@@pure]
module type MC = functor (X : S) -> sig
  module Tap : S
  module Capture : module type of Cap (Tap)
end
module FC : MC = functor (X : S) -> struct
  module Tap = struct type t = X.t let r = ref 0 end
  module Capture = Cap (Tap)
end
module C = FC (B)
let port (x : _ C.Capture.O.t) = x.port_id
[%%expect{|
module LL :
  functor [@pure] (T : S) -> sig type 'a t = { v : 'a; w : T.t; } end
module MM :
  functor [@pure] (T : S) ->
    sig
      module Lane_latch :
        sig type 'a t = 'a LL(T).t = { v : 'a; w : T.t; } end
      module type S =
        sig
          module O :
            sig
              type 'a t = { port_id : 'a; lane_latch : 'a Lane_latch.t; }
            end
        end
    end
module Cap : functor [@pure] (T : S) -> MM(T).S
module type MC =
  functor (X : S) ->
    sig
      module Tap : S
      module Capture :
        sig
          module O :
            sig
              type nonrec 'a LL(Tap).t = { v : 'a; w : Tap.t; }
              type 'a t = { port_id : 'a; lane_latch : 'a LL(Tap).t; }
            end
        end
    end
module FC : MC
module C :
  sig
    module Tap : sig type t = FC(B).Tap.t end
    module Capture :
      sig
        module O :
          sig
            type nonrec 'a LL(Tap).t =
              'a FC(B).Capture.O.LL(Tap).t = {
              v : 'a;
              w : Tap.t;
            }
            type 'a t =
              'a FC(B).Capture.O.t = {
              port_id : 'a;
              lane_latch : 'a LL(Tap).t;
            }
          end
      end
  end
val port : 'a C.Capture.O.t -> 'a = <fun>
|}]

(* Replaced paths get items too, so that an implementation that replaces a
   path with one of its own modules matches an interface without that module,
   where the path gets a type of its own *)
module PT : sig
  module Make_capture (X : S) : sig
    module Tap : S
    module Capture : module type of Cap (Tap)
  end
end = struct
  module Make_capture (X : S) = struct
    module Tap = struct type t = X.t let r = ref 0 end
    module Lane_latch = LL (Tap)
    module Capture = Cap (Tap)
  end
end
module PC = PT.Make_capture (B)
let port (x : _ PC.Capture.O.t) = x.port_id
[%%expect{|
module PT :
  sig
    module Make_capture :
      functor (X : S) ->
        sig
          module Tap : S
          module Capture :
            sig
              module O :
                sig
                  type nonrec 'a LL(Tap).t = { v : 'a; w : Tap.t; }
                  type 'a t = { port_id : 'a; lane_latch : 'a LL(Tap).t; }
                end
            end
        end
  end
module PC :
  sig
    module Tap : sig type t = PT.Make_capture(B).Tap.t end
    module Capture :
      sig
        module O :
          sig
            type nonrec 'a LL(Tap).t =
              'a PT.Make_capture(B).Capture.O.LL(Tap).t = {
              v : 'a;
              w : Tap.t;
            }
            type 'a t =
              'a PT.Make_capture(B).Capture.O.t = {
              port_id : 'a;
              lane_latch : 'a LL(Tap).t;
            }
          end
      end
  end
val port : 'a PC.Capture.O.t -> 'a = <fun>
|}]

(* Unboxed versions of replaced types are those of their replacements, and
   get no items of their own *)
module GR (X : S) = struct type t = { a : int; b : X.t } end [@@pure]
module HU (X : S) = struct
  let r = ref 0
  module N = struct type t = X.t end
  module V = GR (N)
  module W = struct include V let g (x : GR(N).t#) = x end
  let f (x : GR(N).t#) = x
end
module MU = HU (B)
let k (y : MU.W.t#) = MU.W.g y
[%%expect{|
module GR : functor [@pure] (X : S) -> sig type t = { a : int; b : X.t; } end
module HU :
  functor (X : S) ->
    sig
      val r : int ref
      module N : sig type t = X.t end
      module V : sig type t = { a : int; b : N.t; } end
      module W :
        sig
          type t = V.t = { a : int; b : N.t; }
          val g : V.t# -> V.t#
          type nonrec GR(N).t = V.t = { a : int; b : N.t; }
        end
      val f : V.t# -> V.t#
      type nonrec GR(N).t = V.t = { a : int; b : N.t; }
    end
module MU :
  sig
    val r : int ref
    module N : sig type t = B.t end
    module V : sig type t = HU(B).V.t = { a : int; b : N.t; } end
    module W :
      sig
        type t = V.t = { a : int; b : N.t; }
        val g : V.t# -> V.t#
        type nonrec GR(N).t = V.t = { a : int; b : N.t; }
      end
    val f : V.t# -> V.t#
    type nonrec GR(N).t = V.t = { a : int; b : N.t; }
  end
val k : MU.W.t# -> MU.V.t# = <fun>
|}]

(* The same for paths replaced through copies, and for module types *)
module NFA : sig
  module Opt (A : S) (B : S) : sig type t = A.t * B.t option end
  module Make (State : S) (I : S) : sig type t end
  module Q (State : S) : sig module type T = sig val x : State.t end end
  module Compile (State : S) (I : S) : sig
    val compile_naive : ?alphabet:I.t -> Make(State)(I).t -> int
    val with_q : (module Q(State).T) -> int
  end
  module Builder (I : S) : sig
    val r : int ref
    module Build_with_names (Name : S) : sig
      module Optional_name : module type of Opt (B) (Name)
      module Nfa : module type of Make (Optional_name) (I)
      module Compiler : module type of Compile (Optional_name) (I)
    end
  end
end = struct
  module Opt (A : S) (B : S) = struct type t = A.t * B.t option end
  module Make (State : S) (I : S) = struct type t = State.t list end
  module Q (State : S) = struct module type T = sig val x : State.t end end
  module Compile (State : S) (I : S) = struct
    let compile_naive ?alphabet:_ (_ : Make(State)(I).t) = 0
    let with_q (_ : (module Q(State).T)) = 0
  end
  module Builder (I : S) = struct
    let r = ref 0
    module Build_with_names (Name : S) = struct
      let q = ref 0
      module Optional_name = Opt (B) (Name)
      module Nfa = Make (Optional_name) (I)
      module Compiler = Compile (Optional_name) (I)
    end
  end
end
[%%expect{|
module NFA :
  sig
    module Opt : functor (A : S) (B : S) -> sig type t = A.t * B.t option end
    module Make : functor (State : S) (I : S) -> sig type t end
    module Q :
      functor (State : S) -> sig module type T = sig val x : State.t end end
    module Compile :
      functor (State : S) (I : S) ->
        sig
          val compile_naive : ?alphabet:I.t -> Make(State)(I).t -> int
          val with_q : (module Q(State).T) -> int
        end
    module Builder :
      functor (I : S) ->
        sig
          val r : int ref
          module Build_with_names :
            functor (Name : S) ->
              sig
                module Optional_name : sig type t = B.t * Name.t option end
                module Nfa : sig type t end
                module Compiler :
                  sig
                    val compile_naive : ?alphabet:I.t -> Nfa.t -> int
                    module type Q(Optional_name).T =
                      sig val x : Optional_name.t end
                    val with_q : (module Q(Optional_name).T) -> int
                    type nonrec Make(Optional_name)(I).t = Nfa.t
                  end
                type nonrec Make(Optional_name)(I).t = Nfa.t
              end
        end
  end
|}]

(* The same where the implementation replaces the path with a type of a
   submodule that the interface doesn't have *)
module NFA2 : sig
  module Make (State : S) (I : S) : sig type t end
  module Compile (State : S) (I : S) : sig
    val compile_naive : ?alphabet:I.t -> Make(State)(I).t -> int
  end
  module Builder (I : S) : sig
    val r : int ref
    module Build_with_names (Name : S) : sig
      module Optional_name : module type of NFA.Opt (B) (Name)
      module Nfa : module type of Make (Optional_name) (I)
      module Compiler : module type of Compile (Optional_name) (I)
    end
  end
end = struct
  module Make (State : S) (I : S) = struct type t = { s : State.t list } end
  module Compile (State : S) (I : S) = struct
    module Nfa = Make (State) (I)
    let compile_naive ?alphabet:_ (_ : Nfa.t) = 0
  end
  module Builder (I : S) = struct
    let r = ref 0
    module Build_with_names (Name : S) = struct
      module Optional_name = NFA.Opt (B) (Name)
      module Nfa = Make (Optional_name) (I)
      module Compiler = Compile (Optional_name) (I)
    end
  end
end
[%%expect{|
module NFA2 :
  sig
    module Make : functor (State : S) (I : S) -> sig type t end
    module Compile :
      functor (State : S) (I : S) ->
        sig val compile_naive : ?alphabet:I.t -> Make(State)(I).t -> int end
    module Builder :
      functor (I : S) ->
        sig
          val r : int ref
          module Build_with_names :
            functor (Name : S) ->
              sig
                module Optional_name : sig type t = B.t * Name.t option end
                module Nfa : sig type t end
                module Compiler :
                  sig
                    val compile_naive : ?alphabet:I.t -> Nfa.t -> int
                    type nonrec Make(Optional_name)(I).t = Nfa.t
                  end
                type nonrec Make(Optional_name)(I).t = Nfa.t
              end
        end
  end
|}]

(* Types defined in inner functors are not used for later occurrences *)
module H13 (X : S) = struct
  let r = ref 0
  module N = struct type t = X.t end
  module K (Y : S) = struct module Q = G (N) end
  type after = G(N).t
end
[%%expect{|
module H13 :
  functor (X : S) ->
    sig
      val r : int ref
      module N : sig type t = X.t end
      module K : functor [@pure] (Y : S) -> sig module Q : sig type t end end
      type after
    end
|}]

(* Modules bound in the result of a generative functor are reached through
   the name it is bound to, as [F()] is not a path *)
module type Arg = sig module N : S val x : G(N).t end
module type GF = functor (A : S) () -> Arg
module GH (A : S) () = struct
  let r = ref 0
  module N = struct type t = A.t end
  let x : G(N).t option = None
end
[%%expect{|
module type Arg = sig module N : S val x : G(N).t end
module type GF = functor (A : S) () -> Arg
module GH :
  functor [@pure] (A : S) () ->
    sig
      val r : int ref
      module N : sig type t = A.t end
      val x : G(N).t option
    end
|}]

(* But not those bound after it: [M(A).N] for [module M = GH' ()] *)
module type GF' = functor () (A : S) -> Arg
[%%expect{|
module type GF' =
  functor () (A : S) ->
    sig module N : S type nonrec G(N).t val x : G(N).t end
|}]

module GH' () (A : S) = struct
  let r = ref 0
  module N = struct type t = A.t end
  let x : G(N).t option = None
end
[%%expect{|
module GH' :
  functor () (A : S) ->
    sig
      val r : int ref
      module N : sig type t = A.t end
      type nonrec G(N).t
      val x : G(N).t option
    end
|}]

(* Nor those bound before it: [F(A).N] *)
module GH2 (A : S) = struct
  let r = ref 0
  module N = struct type t = A.t end
  module K () = struct let x : G(N).t option = None end
end
[%%expect{|
module GH2 :
  functor (A : S) ->
    sig
      val r : int ref
      module N : sig type t = A.t end
      module K :
        functor () -> sig type nonrec G(N).t val x : G(N).t option end
    end
|}]

(* Submodules and inner functors *)
module H2 (X : S) = struct
  let r = ref 0
  module N = struct module M = struct type t = X.t end end
  type u = G(N.M).t
  module K (Y : S) = struct
    module P = struct type t = Y.t end
    type v = G(P).t
  end
end
[%%expect{|
module H2 :
  functor (X : S) ->
    sig
      val r : int ref
      module N : sig module M : sig type t = X.t end end
      type u
      module K :
        functor [@pure] (Y : S) ->
          sig module P : sig type t = Y.t end type v end
    end
|}]

(* [include], [open] and first-class modules *)
module H3 (X : S) = struct
  let r = ref 0
  include struct module N = struct type t = X.t end end
  type u = G(N).t
  open struct module O = struct type t = X.t end end
  type v = G(O).t
  let m = (module N : S)
end
[%%expect{|
module H3 :
  functor (X : S) ->
    sig
      val r : int ref
      module N : sig type t = X.t end
      type u
      type v
      val m : (module S)
    end
|}]

(* Named module types are expanded where needed *)
module type R = sig module N : S type u = G(N).t end
module H4 (X : S) : R = struct
  module N = struct type t = X.t let r = ref 0 end
  type u = G(N).t
end
[%%expect{|
module type R = sig module N : S type u = G(N).t end
module H4 : functor (X : S) -> sig module N : S type u end
|}]

(* Module types whose definitions can't be cleaned become abstract *)
module H5 (X : S) = struct
  module N = struct type t = X.t let r = ref 0 end
  module type MT = sig val x : G(N).t end
end
[%%expect{|
module H5 :
  functor (X : S) ->
    sig module N : sig type t = X.t val r : int ref end module type MT end
|}]

module H14 (X : S) = struct
  module N = struct type t = X.t let r = ref 0 end
  module type MT = sig type u = G(N).t val f : u -> u end
  let m : (module MT) = (module struct type u = G(N).t let f x = x end)
end
module M14 = H14 (B)
let same : (module M14.MT) -> (module H14(B).MT) = fun x -> x
let _ = same M14.m
[%%expect{|
module H14 :
  functor (X : S) ->
    sig
      module N : sig type t = X.t val r : int ref end
      module type MT
      val m : (module MT)
    end
module M14 :
  sig
    module N : sig type t = B.t val r : int ref end
    module type MT = H14(B).MT
    val m : (module MT)
  end
val same : (module M14.MT) -> (module H14(B).MT) = <fun>
- : (module H14(B).MT) = <module>
|}]

(* Outside, the module type is abstract *)
let g (module P : M14.MT) = P.f
[%%expect{|
Line 1, characters 28-29:
1 | let g (module P : M14.MT) = P.f
                                ^
Error: The module "P" is of abstract type "H14(B).MT", it cannot have any components
|}]

module type MT14 = sig type u = G(M14.N).t val f : u -> u end
let bad : (module M14.MT) -> (module MT14) = fun x -> x
[%%expect{|
module type MT14 = sig type u = G(M14.N).t val f : u -> u end
Line 2, characters 54-55:
2 | let bad : (module M14.MT) -> (module MT14) = fun x -> x
                                                          ^
Error: The value "x" has type "(module M14.MT)"
       but an expression was expected of type "(module MT14)"
       Modules do not match: M14.MT is not included in MT14
|}]

(* Declared functor types are cleaned the same way, so they match *)
module H14' :
  functor (X : S) -> sig
    module N : S
    module type MT = sig type u = G(N).t val f : u -> u end
    val m : (module MT)
  end = H14
[%%expect{|
module H14' :
  functor (X : S) -> sig module N : S module type MT val m : (module MT) end
|}]

(* Module types of the result in functor parameters are not expanded *)
module H15 (X : S) = struct
  module N = struct type t = X.t let r = ref 0 end
  module type Arg = sig val x : G(N).t end
  module K (A : Arg) = struct end
end
[%%expect{|
module H15 :
  functor (X : S) ->
    sig
      module N : sig type t = X.t val r : int ref end
      module type Arg
      module K : functor [@pure] (A : Arg) -> sig end
    end
|}]

(* Paths in functor parameters get types of their own too *)
module H6 (X : S) = struct
  module N = struct type t = X.t let r = ref 0 end
  module K (Y : sig type u = G(N).t end) = struct end
end
[%%expect{|
module H6 :
  functor (X : S) ->
    sig
      module N : sig type t = X.t val r : int ref end
      type nonrec G(N).t
      module K : functor [@pure] (Y : sig type u = G(N).t end) -> sig end
    end
|}]

(* Module types defined in the result, and functor parameters, have their own
   modules: those are fine *)
module H7 (X : S) = struct
  let r = ref 0
  module type MT = sig module N : S type u = G(N).t end
  module K (Y : sig module N : S type u = G(N).t end) = struct end
end
[%%expect{|
module H7 :
  functor (X : S) ->
    sig
      val r : int ref
      module type MT = sig module N : S type u = G(N).t end
      module K :
        functor [@pure] (Y : sig module N : S type u = G(N).t end) -> sig end
    end
|}]

(* Functor types in signatures are cleaned in the same way, so that
   implementations and interfaces agree *)
module type FT = functor (X : S) -> sig module N : S type u = G(N).t end
[%%expect{|
module type FT = functor (X : S) -> sig module N : S type u end
|}]

module H8 : functor (X : S) -> sig module T : S type u = G(T).t end = H1
[%%expect{|
module H8 : functor (X : S) -> sig module T : S type u end
|}]

module type FT' =
  functor (X : S) -> sig module N : S module type MT = sig val x : G(N).t end end
[%%expect{|
module type FT' = functor (X : S) -> sig module N : S module type MT end
|}]

(* Pure functors and applications to the parameter are unchanged *)
module P (X : S) = struct
  module N = struct type t = X.t end
  type u = G(N).t
end
module type PT = functor [@pure] (X : S) -> sig module N : S type u = G(N).t end
module H9 (X : S) = struct
  let r = ref 0
  type u = G(X).t
end
[%%expect{|
module P :
  functor [@pure] (X : S) ->
    sig module N : sig type t = X.t end type u = G(N).t end
module type PT =
  functor [@pure] (X : S) -> sig module N : S type u = G(N).t end
module H9 : functor (X : S) -> sig val r : int ref type u = G(X).t end
|}]

(* Generated items are named after paths with module aliases expanded, so
   an interface referring to a module through an alias agrees with its
   implementation *)
module Cfg = struct type t = int end
module Ddr (C : S) = struct type t = C.t list end [@@pure]
module Pbu (C : S) (D : S) (U : sig type u end) = struct
  module Word = struct type t = { w : C.t; d : D.t; u : U.u } end
end [@@pure]
module Mk (C : S) (D : S) = struct
  module U = struct type u = int end
  module type S = sig
    module U : sig type u = U.u end
    module O : sig type t = { word : Pbu(C)(D)(U).Word.t } end
  end
end [@@pure]
module Make (C : S) (D : S) : Mk(C)(D).S = struct
  module U = struct type u = int end
  module O = struct type t = { word : Pbu(C)(D)(U).Word.t } end
end [@@pure]
module Fa (X : S) = struct
  let r = ref 0
  module D = Ddr (X)
  module C = Cfg
  module A = Make (C) (D)
end
module Fa' : functor (X : S) -> sig
  val r : int ref
  module C = Cfg
  module D : module type of Ddr (X)
  module A : Mk(C)(D).S
end = Fa
[%%expect{|
module Cfg : sig type t = int end
module Ddr : functor [@pure] (C : S) -> sig type t = C.t list end
module Pbu :
  functor [@pure] (C : S) (D : S) (U : sig type u end) ->
    sig module Word : sig type t = { w : C.t; d : D.t; u : U.u; } end end
module Mk :
  functor [@pure] (C : S) (D : S) ->
    sig
      module U : sig type u = int end
      module type S =
        sig
          module U : sig type u = U.u end
          module O : sig type t = { word : Pbu(C)(D)(U).Word.t; } end
        end
    end
module Make : functor [@pure] (C : S) (D : S) -> Mk(C)(D).S
module Fa :
  functor (X : S) ->
    sig
      val r : int ref
      module D : sig type t = X.t list end
      module C = Cfg
      module A :
        sig
          module U :
            sig
              type u = Mk(Cfg)(Ddr(X)).U.u
              type nonrec Mk(Cfg)(D).U.u = Mk(Cfg)(Ddr(X)).U.u
            end
          module O :
            sig
              type t =
                Make(Cfg)(Ddr(X)).O.t = {
                word : Pbu(Cfg)(Ddr(X))(Make(Cfg)(Ddr(X)).U).Word.t;
              }
              type nonrec Pbu(Cfg)(D)(U).Word.t =
                Pbu(Cfg)(Ddr(X))(Make(Cfg)(Ddr(X)).U).Word.t = {
                w : Cfg.t;
                d : Ddr(X).t;
                u : Make(Cfg)(Ddr(X)).U.u;
              }
              type nonrec Make(Cfg)(D).O.t =
                Make(Cfg)(Ddr(X)).O.t = {
                word : Pbu(Cfg)(Ddr(X))(Make(Cfg)(Ddr(X)).U).Word.t;
              }
            end
          type nonrec Mk(Cfg)(D).U.u = Mk(Cfg)(Ddr(X)).U.u
          type nonrec Pbu(Cfg)(D)(U).Word.t =
            Pbu(Cfg)(Ddr(X))(Make(Cfg)(Ddr(X)).U).Word.t = {
            w : Cfg.t;
            d : Ddr(X).t;
            u : Make(Cfg)(Ddr(X)).U.u;
          }
          type nonrec Make(Cfg)(D).O.t =
            Make(Cfg)(Ddr(X)).O.t = {
            word : Pbu(Cfg)(Ddr(X))(Make(Cfg)(Ddr(X)).U).Word.t;
          }
        end
      type nonrec Mk(Cfg)(D).U.u = Mk(Cfg)(Ddr(X)).U.u
      type nonrec Pbu(Cfg)(D)(A.U).Word.t =
        Pbu(Cfg)(Ddr(X))(Make(Cfg)(Ddr(X)).U).Word.t = {
        w : Cfg.t;
        d : Ddr(X).t;
        u : Make(Cfg)(Ddr(X)).U.u;
      }
      type nonrec Make(Cfg)(D).O.t =
        Make(Cfg)(Ddr(X)).O.t = {
        word : Pbu(Cfg)(Ddr(X))(Make(Cfg)(Ddr(X)).U).Word.t;
      }
    end
module Fa' :
  functor (X : S) ->
    sig
      val r : int ref
      module C = Cfg
      module D : sig type t = X.t list end
      module A :
        sig
          module U : sig type u = int end
          module O :
            sig
              type nonrec Pbu(Cfg)(D)(U).Word.t = {
                w : Cfg.t;
                d : D.t;
                u : U.u;
              }
              type t = { word : Pbu(Cfg)(D)(U).Word.t; }
            end
        end
    end
|}]

(* Items generated in the result of a functor that isn't pure are named
   after its parameters: applying it renames them after the arguments, so
   that they agree with an interface using the module type directly *)
module Mk2 (C : S) (D : S) = struct
  module type S = sig
    module U : sig type u end
    module O : sig type t = { word : Pbu(C)(D)(U).Word.t } end
  end
end [@@pure]
module Make2 (C : S) (D : S) : Mk2(C)(D).S = struct
  let _r = ref 0
  module U = struct type u = int end
  module O = struct type t = { word : Pbu(C)(D)(U).Word.t } end
end
module Fb (X : S) = struct
  let r = ref 0
  module D = Ddr (X)
  module C = Cfg
  module A = Make2 (C) (D)
end
module Fb' : functor (X : S) -> sig
  val r : int ref
  module C = Cfg
  module D : module type of Ddr (X)
  module A : Mk2(C)(D).S
end = Fb
[%%expect{|
module Mk2 :
  functor [@pure] (C : S) (D : S) ->
    sig
      module type S =
        sig
          module U : sig type u end
          module O : sig type t = { word : Pbu(C)(D)(U).Word.t; } end
        end
    end
module Make2 :
  functor (C : S) (D : S) ->
    sig
      module U : sig type u end
      module O :
        sig
          type nonrec Pbu(C)(D)(U).Word.t = { w : C.t; d : D.t; u : U.u; }
          type t = { word : Pbu(C)(D)(U).Word.t; }
        end
    end
module Fb :
  functor (X : S) ->
    sig
      val r : int ref
      module D : sig type t = X.t list end
      module C = Cfg
      module A :
        sig
          module U :
            sig
              type u = Make2(Cfg)(Ddr(X)).U.u
              type nonrec Make2(Cfg)(D).U.u = Make2(Cfg)(Ddr(X)).U.u
            end
          module O :
            sig
              type nonrec Pbu(Cfg)(D)(U).Word.t =
                Make2(Cfg)(Ddr(X)).O.Pbu(Cfg)(Ddr(X))(U).Word.t = {
                w : C.t;
                d : D.t;
                u : U.u;
              }
              type t =
                Make2(Cfg)(Ddr(X)).O.t = {
                word : Pbu(Cfg)(D)(U).Word.t;
              }
              type nonrec Make2(Cfg)(D).O.Pbu(Cfg)(D)(U).Word.t =
                Make2(Cfg)(Ddr(X)).O.Pbu(Cfg)(Ddr(X))(U).Word.t = {
                w : Cfg.t;
                d : Ddr(X).t;
                u : Make2(Cfg)(Ddr(X)).U.u;
              }
              type nonrec Make2(Cfg)(D).O.t =
                Make2(Cfg)(Ddr(X)).O.t = {
                word : Make2(Cfg)(Ddr(X)).O.Pbu(Cfg)(Ddr(X))(U).Word.t;
              }
            end
          type nonrec Make2(Cfg)(D).U.u = Make2(Cfg)(Ddr(X)).U.u
          type nonrec Make2(Cfg)(D).O.Pbu(Cfg)(D)(U).Word.t =
            Make2(Cfg)(Ddr(X)).O.Pbu(Cfg)(Ddr(X))(U).Word.t = {
            w : Cfg.t;
            d : Ddr(X).t;
            u : Make2(Cfg)(Ddr(X)).U.u;
          }
          type nonrec Make2(Cfg)(D).O.t =
            Make2(Cfg)(Ddr(X)).O.t = {
            word : Make2(Cfg)(Ddr(X)).O.Pbu(Cfg)(Ddr(X))(U).Word.t;
          }
        end
      type nonrec Make2(Cfg)(D).U.u = Make2(Cfg)(Ddr(X)).U.u
      type nonrec Make2(Cfg)(D).O.Pbu(Cfg)(D)(U).Word.t =
        Make2(Cfg)(Ddr(X)).O.Pbu(Cfg)(Ddr(X))(U).Word.t = {
        w : Cfg.t;
        d : Ddr(X).t;
        u : Make2(Cfg)(Ddr(X)).U.u;
      }
      type nonrec Make2(Cfg)(D).O.t =
        Make2(Cfg)(Ddr(X)).O.t = {
        word : Make2(Cfg)(Ddr(X)).O.Pbu(Cfg)(Ddr(X))(U).Word.t;
      }
    end
module Fb' :
  functor (X : S) ->
    sig
      val r : int ref
      module C = Cfg
      module D : sig type t = X.t list end
      module A :
        sig
          module U : sig type u end
          module O :
            sig
              type nonrec Pbu(Cfg)(D)(U).Word.t = {
                w : Cfg.t;
                d : D.t;
                u : U.u;
              }
              type t = { word : Pbu(Cfg)(D)(U).Word.t; }
            end
        end
    end
|}]
