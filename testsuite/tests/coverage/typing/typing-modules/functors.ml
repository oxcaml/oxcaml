(* TEST
 flags += " -w -53";
 oxpect;
*)

(* From testsuite/tests/typing-modules/functors.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

module type a
[%%expect.type {|
module type a
|}]
module type b
module type c

module type x = sig type x end
module type y = sig type y end
[%%expect.type {|
module type y = sig type y end
|}]
module type z = sig type z end
[%%expect.type {|
module type z = sig type z end
|}]
module type w = sig type w end
[%%expect.type {|
module type w = sig type w end
|}]

module type empty = sig end
[%%expect.type {|
module type empty = sig end
|}]
module Empty = struct end
[%%expect.type {|
module Empty : sig end
|}]

module X: x = struct type x end
[%%expect.type {|
module X : x
|}]
module Y: y = struct type y end
[%%expect.type {|
module Y : y
|}]
module Z: z = struct type z end
[%%expect.type {|
module Z : z
|}]
module W: w = struct type w end
[%%expect.type {|
module W : w
|}]
module F(X:x)(Y:y)(Z:z) = struct end
[%%expect.type {|
module F : functor (X : x) (Y : y) (Z : z) -> sig end
|}]

module M = F(X)(Z)
[%%expect.error {|
File "_", line 1, characters 11-18:
Error: This application of the functor F is ill-typed.
       These arguments:
         X Z
       do not match these parameters:
         (X : x) (Y : y) (Z : z) -> ...
       1. Module X matches the expected module type x
       2. An argument appears to be missing with module type y
       3. Module Z matches the expected module type z
|}]

module M = F(W)
[%%expect.error {|
File "_", line 1, characters 11-15:
Error: Modules do not match: sig type w = W.w end is not included in 
       x
     The type x is required but not provided
     File "<phrase_3>", line 1, characters 20-26: Expected declaration
|}]

(** Module type equalities *)

module M: sig
  module type S = sig type t end
end = struct
  module type S = sig type s type t end
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig module type S = sig type s type t end end
       is not included in
         sig module type S = sig type t end end
       Module type declarations do not match:
         module type S = sig type s type t end
       does not match
         module type S = sig type t end
       The second module type is not included in the first
       At position module type S = <here>
       Module types do not match:
         sig type t end
       is not equal to
         sig type s type t end
       At position module type S = <here>
       The type s is required but not provided
       File "<phrase_17>", line 3, characters 22-28: Expected declaration
|}]

module M: sig
  module type S = sig type t type u end
end = struct
  module type S = sig type t end
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig module type S = sig type t end end
       is not included in
         sig module type S = sig type t type u end end
       Module type declarations do not match:
         module type S = sig type t end
       does not match
         module type S = sig type t type u end
       The first module type is not included in the second
       At position module type S = <here>
       Module types do not match:
         sig type t end
       is not equal to
         sig type t type u end
       At position module type S = <here>
       The type u is required but not provided
       File "<phrase_18>", line 1, characters 29-35: Expected declaration
|}]

(** Name collision test *)

module F(X:x)(B:b)(Y:y) = struct type t end
[%%expect.type {|
module F : functor (X : x) (B : b) (Y : y) -> sig type t end
|}]
module M = struct
  module type b
  module G(P: sig module B:b end) = struct
    open P
    module U = F(struct type x end)(B)(struct type w end)
  end
end
[%%expect.error {|
File "_", line 4, characters 15-57:
Error: This application of the functor F is ill-typed.
       These arguments:
         $S1 P.B $S3
       do not match these parameters:
         (X : x) (B : b/2) (Y : y) -> ...
       1. Module $S1 matches the expected module type x
       2. Modules do not match: P.B : b/1 is not included in b/2
       3. Modules do not match: $S3 : sig type w end is not included in y
File "<phrase_21>", line 1, characters 2-15:
  Definition of module type b/1
File "<phrase_1>", line 1, characters 0-13:
  Definition of module type b/2
|}]

module X: functor ( X: sig end) -> sig end = functor(X: Set.OrderedType) -> struct end
[%%expect.error {|
File "_", line 1, characters 52-86:
Error: Signature mismatch:
       Modules do not match:
         (X : Set.OrderedType) -> ...
       is not included in
         (X : sig end) -> ...
       Module types do not match:
         Set.OrderedType
       does not include
         sig end
       The type t is required but not provided
       File "set.mli", line 57, characters 4-10: Expected declaration
       The value compare is required but not provided
       File "set.mli", line 60, characters 4-31: Expected declaration
|}]

(** Deeply nested errors *)

module M: sig
  module F: functor
      (X:
         functor(A: sig type xa end)(B:sig type xz end) -> sig end
      )
      (Y:
         functor(A: sig type ya end)(B:sig type yb end) -> sig end
      )
      (Z:
         functor(A: sig type za end)(B:sig type zb end) -> sig end
      ) -> sig end
end = struct
  module F
      (X:
         functor (A: sig type xa end)(B:sig type xz end) -> sig end
      )
      (Y:
         functor (A: sig type ya end)(B:sig type ybb end) -> sig end
      )
      (Z:
         functor (A: sig type za end)(B:sig type zbb end) -> sig end
      )
  = struct end
end
[%%expect.error {|
File "_", lines 11-23, characters 6-3:
Error: Signature mismatch:
       ...
       In module F:
       Modules do not match:
         (X : $S1) (Y : $S2) (Z : $S3) -> ...
       is not included in
         (X : $T1) (Y : $T2) (Z : $T3) -> ...
       1. Module types $S1 and $T1 match
       2. Module types do not match:
            $S2 =
            functor (A : sig type ya end) (B : sig type ybb end) -> sig end
          does not include
            $T2 =
            functor (A : sig type ya end) (B : sig type yb end) -> sig end
          Modules do not match:
            (A : $S1) (B : $S2) -> ...
          is not included in
            (A : $T1) (B : $T2) -> ...
          1. Module types $S1 and $T1 match 
          2. Module types do not match:
               $S2 = sig type yb end
             does not include
               $T2 = sig type ybb end
             The type yb is required but not provided
             File "<phrase_24>", line 6, characters 43-50:
               Expected declaration
       3. Module types do not match:
            $S3 =
            functor (A : sig type za end) (B : sig type zbb end) -> sig end
          does not include
            $T3 =
            functor (A : sig type za end) (B : sig type zb end) -> sig end
          Modules do not match:
            (A : $S1) (B : $S2) -> ...
          is not included in
            (A : $T1) (B : $T2) -> ...
|}]

module A: sig
  module B: sig
    module C: sig
      module D: sig
        module E: sig
          module F: sig type x end -> sig type y end
          -> sig type z end -> sig type w end -> sig end
        end
      end
    end
  end
end = struct
  module B = struct
    module C = struct
      module D = struct
        module E = struct
          module F(X:sig type x end)(Y:sig type y' end)
            (W:sig type w end) = struct end
        end
      end
    end
  end
end
[%%expect.error {|
File "_", lines 11-22, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig
           module B :
             sig
               module C : sig module D : sig module E : sig ... end end end
             end
         end
       is not included in
         sig
           module B :
             sig
               module C : sig module D : sig module E : sig ... end end end
             end
         end
       In module B:
       Modules do not match:
         sig module C = B.C end
       is not included in
         sig
           module C :
             sig
               module D :
                 sig
                   module E :
                     sig
                       module F :
                         sig ... end ->
                           sig ... end ->
                             sig ... end -> sig ... end -> sig end
                     end
                 end
             end
         end
       In module B.C:
       Modules do not match:
         sig module D = B.C.D end
       is not included in
         sig
           module D :
             sig
               module E :
                 sig
                   module F :
                     sig type x end ->
                       sig type y end ->
                         sig type z end -> sig type w end -> sig end
                 end
             end
         end
       In module B.C.D:
       Modules do not match:
         sig module E = B.C.D.E end
       is not included in
         sig
           module E :
             sig
               module F :
                 sig type x end ->
                   sig type y end ->
                     sig type z end -> sig type w end -> sig end
             end
         end
       In module B.C.D.E:
       Modules do not match:
         sig module F = B.C.D.E.F end
       is not included in
         sig
           module F :
             sig type x end ->
               sig type y end -> sig type z end -> sig type w end -> sig end
         end
       In module B.C.D.E.F:
       Modules do not match:
         (X : $S1) (Y : $S2) (W : $S4) -> ...
       is not included in
         $T1 $T2 $T3 $T4 -> ...
       1. Module types $S1 and $T1 match
       2. Module types do not match:
            $S2 = sig type y' end
          does not include
            $T2 = sig type y end
          The type y' is required but not provided
          File "<phrase_25>", line 16, characters 43-50: Expected declaration
       3. An argument appears to be missing with module type
              $T3 = sig type z end
       4. Module types $S4 and $T4 match
|}]

(** Ugly cases *)

module type Arg = sig
    module type A
    module type Honorificabilitudinitatibus
    module X:   Honorificabilitudinitatibus
    module Y:   A
end
[%%expect.type {|
module type Arg =
  sig
    module type A
    module type Honorificabilitudinitatibus
    module X : Honorificabilitudinitatibus
    module Y : A
  end
|}]

module F(A:Arg)
= struct
  open A
  module G(X:A)(Y:A)(_:A)(Z:A) = struct end
  type u = G(X)(Y)(X)(Y)(X).t
end
[%%expect.error {|
File "_", line 4, characters 11-27:
Error: The functor application G(X)(Y)(X)(Y)(X) is ill-typed.
       These arguments:
         A.X A.Y A.X A.Y A.X
       do not match these parameters:
         (X : A.A) (Y : A.A) A.A (Z : A.A) -> ...
       1. Modules do not match:
            A.X : A.Honorificabilitudinitatibus
          is not included in
            A.A
       2. Module A.Y matches the expected module type A.A
       3. Modules do not match:
            A.X : A.Honorificabilitudinitatibus
          is not included in
            A.A
       4. Module A.Y matches the expected module type A.A
       5. The following extra argument is provided
              A.X : A.Honorificabilitudinitatibus
|}]

(** Abstract module type woes *)

module F(X:sig type witness module type t module M:t end) = X.M
[%%expect.type {|
module F :
  functor (X : sig type witness module type t module M : t end) ->
    (X.t with X.M)
|}]

module PF = struct
  type witness
  module type t = module type of F
  module M = F
end
[%%expect.type {|
module PF :
  sig
    type witness
    module type t =
      functor (X : sig type witness module type t module M : t end) ->
        (X.t with X.M)
    module M = F
  end
|}]

module U = F(PF)(PF)(PF)
[%%expect.type {|
module U :
  functor (X : sig type witness module type t module M : t end) ->
    (X.t with X.M)
|}]

module W = F(PF)(PF)(PF)(PF)(PF)(F)
[%%expect.error {|
File "_", line 1, characters 11-35:
Error: This application of the functor F is ill-typed.
       These arguments:
         PF PF PF PF PF F
       do not match these parameters:
         (X : ...) (X : ...) (X : ...) (X : ...) (X : ...) (X : $T6) -> ...
       1. Module PF matches the expected module type
       2. Module PF matches the expected module type
       3. Module PF matches the expected module type
       4. Module PF matches the expected module type
       5. Module PF matches the expected module type
       6. Modules do not match:
            F :
            functor (X : sig type witness module type t module M : t end) ->
              (X.t with X.M)
          is not included in
            $T6 = sig type witness module type t module M : t end
          This module should not be a functor, a structure was expected.
          Moreover, the type of the functor body is incompatible with the
          expected module type.
|}]

module M: sig
  module F(X: sig
      module type T
      module type t = T -> T -> T
      module M: t
    end
          )(_:X.T)(_:X.T): X.T
end = struct
  module F (Wrong: sig type wrong end)
      (X: sig
         module type t
         module M: t
       end)  = (X.M : X.t)
end
[%%expect.error {|
File "_", lines 7-13, characters 6-3:
Error: Signature mismatch:
       ...
       In module F:
       Modules do not match:
         (Wrong : $S1) (X : $S2) X.T X.T -> ...
       is not included in
         (X : $T2) X.T X.T -> ...
       1. An extra argument is provided of module type
              $S1 = sig type wrong end
       2. Module types $S2 and $T2 match
       3. Module types X/3.T and X/2.T match
       4. Module types X/3.T and X/2.T match
File "<phrase_9>", line 1, characters 0-31:
  Definition of module X/1
|}]

module M: sig
  module F(_:sig end)(X:
           sig
             module type T
             module type inner = sig
               module type t
               module M: t
             end
             module F(X: inner)(_:T -> T->T):
             sig module type res = X.t end
             module Y: sig
               module type t = T -> T -> T
               module M(X:T)(Y:T): T
             end
           end):
    X.F(X.Y)(X.Y.M).res
end = struct
  module F(_:sig type wrong end) (X:
             sig  module type T end
          )(Res: X.T)(Res: X.T)(Res: X.T) = Res
end
[%%expect.error {|
File "_", lines 16-20, characters 6-3:
Error: Signature mismatch:
       ...
       In module F:
       Modules do not match:
         (Arg : $S1) (X : $S2) (Res : X.T) (Res : X.T) (Res : X.T) -> ...
       is not included in
         (sig end) (X : $T2) X.T X.T -> ...
       1. Module types do not match:
            $S1 = sig type wrong end
          does not include
            sig end
          The type wrong is required but not provided
          File "<phrase_35>", line 17, characters 17-27: Expected declaration
       2. Module types $S2 and $T2 match
       3. Module types X/2.T and X/2.T match
       4. Module types X/2.T and X/2.T match
       5. An extra argument is provided of module type X/2.T
File "<phrase_9>", line 1, characters 0-31:
  Definition of module X/1
|}]

(** The price of Gluttony: gready update of environment leads to a non-optimal edit distance. *)

module F(X:sig type t end)(Y:sig type t = Y of X.t end)(Z:sig type t = Z of X.t end) = struct end
[%%expect.type {|
module F :
  functor (X : sig type t end) (Y : sig type t = Y of X.t end)
    (Z : sig type t = Z of X.t end) -> sig end
|}]

module X = struct type t = U end
[%%expect.type {|
module X : sig type t = U end
|}]
module Y = struct type t = Y of int end
[%%expect.type {|
module Y : sig type t = Y of int end
|}]
module Z = struct type t = Z of int end
[%%expect.type {|
module Z : sig type t = Z of int end
|}]

module Error=F(X)(struct type t = int end)(Y)(Z)
[%%expect.error {|
File "_", line 1, characters 13-48:
Error: This application of the functor F is ill-typed.
       These arguments:
         X $S2 Y Z
       do not match these parameters:
         (X : ...) (Y : $T2) (Z : $T3) -> ...
       1. Module X matches the expected module type
       2. Modules do not match:
            $S2 : sig type t = int end
          is not included in
            $T2 = sig type t = Y of X/2.t end
          Type declarations do not match:
            type t = int
          is not included in
            type t = Y of X.t
          The first is abstract, but the second is a variant.
          File "<phrase_37>", line 1, characters 33-50: Expected declaration
          File "<phrase_41>", line 1, characters 25-37: Actual declaration
       3. Modules do not match:
            Y : sig type t = Y.t = Y of int end
          is not included in
            $T3 = sig type t = Z of X/2.t end
          Type declarations do not match:
            type t = Y/2.t = Y of int
          is not included in
            type t = Z of X.t
          Constructors have different names, Y and Z.
          File "<phrase_37>", line 1, characters 62-79: Expected declaration
          File "<phrase_39>", line 1, characters 18-35: Actual declaration
       4. The following extra argument is provided
              Z : sig type t = Z.t = Z of int end
File "<phrase_38>", line 1, characters 0-32:
  Definition of module X/1
|}]

(** Final state in the presence of extensions
    Test provided by Leo White in
    https://github.com/ocaml/ocaml/pull/9331#pullrequestreview-492359720
*)

module type A = sig type a end
[%%expect.type {|
module type A = sig type a end
|}]
module A = struct type a end
[%%expect.type {|
module A : sig type a end
|}]
module type B = sig type b end
[%%expect.type {|
module type B = sig type b end
|}]
module B = struct type b end
[%%expect.type {|
module B : sig type b end
|}]

module type ty = sig type t end
[%%expect.type {|
module type ty = sig type t end
|}]
module TY = struct type t end
[%%expect.type {|
module TY : sig type t end
|}]

module type Ext = sig module type T module X : T end
[%%expect.type {|
module type Ext = sig module type T module X : T end
|}]

module AExt = struct module type T = A module X = A end
[%%expect.type {|
module AExt : sig module type T = A module X = A end
|}]
module FiveArgsExt = struct
  module type T = ty -> ty -> ty -> ty -> ty -> sig end
  module X : T =
    functor (_ : ty) (_ : ty) (_ : ty) (_ : ty) (_ : ty) -> struct end
end
[%%expect.type {|
module FiveArgsExt :
  sig module type T = ty -> ty -> ty -> ty -> ty -> sig end module X : T end
|}]

module Bar (W : A) (X : Ext) (Y : B) (Z : Ext) = Z.X
[%%expect.type {|
module Bar : functor (W : A) (X : Ext) (Y : B) (Z : Ext) -> (Z.T with Z.X)
|}]

type fine = Bar(A)(FiveArgsExt)(B)(AExt).a
[%%expect.type {|
type fine = Bar(A)(FiveArgsExt)(B)(AExt).a
|}]

module F()(X:empty)()(Y:A) = struct end
[%%expect.type {|
module F : functor () (X : empty) () (Y : A) -> sig end
|}]
module R =
  F(struct end[@warning "-73"])(struct end)(struct end[@warning "-73"])()
[%%expect.error {|
File "_", line 1, characters 2-73:
Error: This application of the functor F is ill-typed.
       These arguments:
         (struct end) (struct end) (struct end) ()
       do not match these parameters:
         () (X : empty) () (Y : A) -> ...
       1. Module (struct end) matches the expected module type
       2. Module (struct end) matches the expected module type empty
       3. Module (struct end) matches the expected module type
       4. The functor was expected to be applicative at this position
File "_none_", line 1:
  Definition of module Y/1
File "<phrase_39>", line 1, characters 0-39:
  Definition of module Y/2
|}]

module F(X:empty) = struct end
[%%expect.type {|
module F : functor (X : empty) -> sig end
|}]
module R =
  F(struct end)()
[%%expect.error {|
File "_", line 1, characters 2-17:
Error: This application of the functor F is ill-typed.
       These arguments:
         (struct end) ()
       do not match these parameters:
         (X : empty) -> ...
       1. Module (struct end) matches the expected module type empty
       2. The following extra argument is provided ()
|}]

(** Application of non-functor *)

module K = List(A)(B)
[%%expect.error {|
File "_", line 1, characters 11-21:
Error: The module List is not a functor, it cannot be applied.
|}]

module Error = (struct end)(B)
[%%expect.error {|
File "_", line 1, characters 15-30:
Error: This module is not a functor, it cannot be applied.
|}]

module F(X:a -> a): a = X
[%%expect.error {|
File "_", line 1, characters 24-25:
Error: Signature mismatch:
       This module should not be a functor, a module with an abstract module
       type was expected.
       Hint: Did you forget to apply the functor?
|}]

module F(X:empty -> empty) = Empty
[%%expect.type {|
module F : functor (X : empty -> empty) -> sig end
|}]
module G(X:empty) = Empty
[%%expect.type {|
module G : functor (X : empty) -> sig end
|}]
module A = F(Empty)
[%%expect.error {|
File "_", line 1, characters 11-19:
Error: Modules do not match: sig end is not included in empty -> empty
     This module should not be a structure, a functor was expected.
|}]
