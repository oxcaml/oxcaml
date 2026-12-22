  $ cat > test.ml <<EOF
  > module type T = sig type t end
  > module type Empty = sig end
  > module F (X : sig type t end) = struct type u = X.t end
  > module FT (X : T) = struct type u = X.t end
  > module F2 (X : T) (Y : T) = struct type v = X.t * Y.t end
  > module FC (X : T) = struct type c = int end
  > module F2C (X : T) (Y : T) = struct type c = int end
  > module W = struct type w end
  > module E = struct type t = int end
  > module A : sig type t val x : t end = struct type t = int end
  > module G = FC (struct type w end)
  > module H = FT (W)
  > module K = F2 (E) (W)
  > module K' = F2C (struct type t end) (struct type w end)
  > module U = FC (struct end)
  > module D = F (struct end)
  > type a = F(W).u
  > module N : sig module I : sig type t val v : t end end = struct
  >   module I = struct type t = int end
  > end
  > let () =
  >   let module FE (X : Empty) = struct end in
  >   let module M @ local = struct end in
  >   let module _ = FE (M) in
  >   ()
  > let z : A.t = A.x
  > open A
  > include N
  > module S = struct include G include H include D end
  > type h = H.u
  > type d = D.u
  > let y = I.v
  > let x : int = "not an int"
  > EOF

  $ $MERLIN single errors -filename test.ml < test.ml \
  >   | revert-newlines \
  >   | jq -r '.value | map("\(.start.line):\(.start.col) "
  >       + (([.message] + (.sub | map(.message))) | join("\n")))
  >     | join("\n---\n")'
  10:38 Signature mismatch:
  Modules do not match:
    sig type t = int end
  is not included in
    sig type t val x : t end
  The value x is required but not provided
  File "test.ml", line 10, characters 22-31: Expected declaration
  ---
  11:11 Modules do not match: sig type w end
  is not included in T
  The type t is required but not provided
  File "test.ml", line 1, characters 20-26: Expected declaration
  ---
  12:11 Modules do not match: sig type w = W.w end
  is not included in T
  The type t is required but not provided
  File "test.ml", line 1, characters 20-26: Expected declaration
  ---
  13:11 This application of the functor F2 is ill-typed.
  These arguments:
    E W
  do not match these parameters:
    (X : T) (Y : T) -> ...
  1. Module E matches the expected module type T
  2. Modules do not match:
       W : sig type w = W.w end
     is not included in
       T
     The type t is required but not provided
     File "test.ml", line 1, characters 20-26: Expected declaration
  ---
  14:12 This application of the functor F2C is ill-typed.
  These arguments:
    $S1 $S2
  do not match these parameters:
    (X : T) (Y : T) -> ...
  1. Module $S1 matches the expected module type T
  2. Modules do not match:
       $S2 : sig type w end
     is not included in
       T
     The type t is required but not provided
     File "test.ml", line 1, characters 20-26: Expected declaration
  ---
  15:11 Modules do not match: sig end
  is not included in T
  The type t is required but not provided
  File "test.ml", line 1, characters 20-26: Expected declaration
  ---
  16:11 Modules do not match: sig end
  is not included in sig type t end
  The type t is required but not provided
  File "test.ml", line 3, characters 18-24: Expected declaration
  ---
  17:9 Modules do not match: sig type w = W.w end
  is not included in sig type t end
  The type t is required but not provided
  File "test.ml", line 3, characters 18-24: Expected declaration
  ---
  18:57 Signature mismatch:
  Modules do not match:
    sig module I : sig type t = int end end
  is not included in
    sig module I : sig type t val v : t end end
  In module I:
  Modules do not match:
    sig type t = int end
  is not included in
    sig type t val v : t end
  In module I:
  The value v is required but not provided
  File "test.ml", line 18, characters 37-46: Expected declaration
  ---
  24:17 Modules do not match: sig end @ local
  is not included in Empty @ global Got local but expected global.
  ---
  33:14 This constant has type string but an expression was expected of type int

  $ $MERLIN single errors -short-paths -filename test.ml < test.ml \
  >   | revert-newlines \
  >   | jq -r '.value | map("\(.start.line):\(.start.col) "
  >       + (([.message] + (.sub | map(.message))) | join("\n")))
  >     | join("\n---\n")'
  10:38 Signature mismatch:
  Modules do not match:
    sig type t = int end
  is not included in
    sig type t val x : t end
  The value x is required but not provided
  File "test.ml", line 10, characters 22-31: Expected declaration
  ---
  11:11 Modules do not match: sig type w end
  is not included in T
  The type t is required but not provided
  File "test.ml", line 1, characters 20-26: Expected declaration
  ---
  12:11 Modules do not match: sig type w = W.w end
  is not included in T
  The type t is required but not provided
  File "test.ml", line 1, characters 20-26: Expected declaration
  ---
  13:11 This application of the functor F2 is ill-typed.
  These arguments:
    E W
  do not match these parameters:
    (X : T) (Y : T) -> ...
  1. Module E matches the expected module type T
  2. Modules do not match:
       W : sig type w = W.w end
     is not included in
       T
     The type t is required but not provided
     File "test.ml", line 1, characters 20-26: Expected declaration
  ---
  14:12 This application of the functor F2C is ill-typed.
  These arguments:
    $S1 $S2
  do not match these parameters:
    (X : T) (Y : T) -> ...
  1. Module $S1 matches the expected module type T
  2. Modules do not match:
       $S2 : sig type w end
     is not included in
       T
     The type t is required but not provided
     File "test.ml", line 1, characters 20-26: Expected declaration
  ---
  15:11 Modules do not match: sig end
  is not included in T
  The type t is required but not provided
  File "test.ml", line 1, characters 20-26: Expected declaration
  ---
  16:11 Modules do not match: sig end
  is not included in sig type t end
  The type t is required but not provided
  File "test.ml", line 3, characters 18-24: Expected declaration
  ---
  17:9 Modules do not match: sig type w = W.w end
  is not included in sig type t end
  The type t is required but not provided
  File "test.ml", line 3, characters 18-24: Expected declaration
  ---
  18:57 Signature mismatch:
  Modules do not match:
    sig module I : sig type t = int end end
  is not included in
    sig module I : sig type t val v : t end end
  In module I:
  Modules do not match:
    sig type t = int end
  is not included in
    sig type t val v : t end
  In module I:
  The value v is required but not provided
  File "test.ml", line 18, characters 37-46: Expected declaration
  ---
  24:17 Modules do not match: sig end @ local
  is not included in Empty @ global Got local but expected global.
  ---
  33:14 This constant has type string but an expression was expected of type int

  $ for pos in 10:8 11:8 12:8 13:8 14:8 15:8 16:8 18:8 29:8 26:4 32:4; do
  >   $MERLIN single type-enclosing -position $pos -filename test.ml < test.ml \
  >     | jq -r '.value[0].type'
  > done
  sig type t val x : t end
  sig type c = int end
  sig type u = W.t end
  sig type v = E.t * W.t end
  sig type c = int end
  sig type c = int end
  sig type u end
  sig module I : sig type t val v : t end end
  sig type c = int type u = D.u end
  A.t
  I.t

  $ cat > hole.ml <<EOF
  > module type T = sig type t end
  > module FT (X : T) = struct type u = X.t end
  > module F2 (X : T) (Y : T) = struct type v = X.t * Y.t end
  > module W = struct type w end
  > module Z = FT (_)
  > module Z2 : T = _
  > module Z3 = F2 (_) (W)
  > module Z4 = F2 (W) (_)
  > module Z5 : sig module I : sig type t val v : t end end = struct
  >   module I = _
  > end
  > let x : int = "not an int"
  > EOF

  $ $MERLIN single errors -filename hole.ml < hole.ml \
  >   | revert-newlines \
  >   | jq -r '.value | map("\(.start.line):\(.start.col) "
  >       + (([.message] + (.sub | map(.message))) | join("\n")))
  >     | join("\n---\n")'
  7:12 This application of the functor F2 is ill-typed.
  These arguments:
    _ W
  do not match these parameters:
    (X : T) (Y : T) -> ...
  1. Module _ matches the expected module type T
  2. Modules do not match:
       W : sig type w = W.w end
     is not included in
       T
     The type t is required but not provided
     File "hole.ml", line 1, characters 20-26: Expected declaration
  ---
  8:12 This application of the functor F2 is ill-typed.
  These arguments:
    W _
  do not match these parameters:
    (X : T) (Y : T) -> ...
  1. Modules do not match:
       W : sig type w = W.w end
     is not included in
       T
     The type t is required but not provided
     File "hole.ml", line 1, characters 20-26: Expected declaration
  2. Module _ matches the expected module type T
  ---
  9:58 Signature mismatch:
  Modules do not match:
    sig module I : _ end
  is not included in
    sig module I : sig type t val v : t end end
  In module I:
  Modules do not match: (_ with I) is not included in sig type t val v : t end
  ---
  12:14 This constant has type string but an expression was expected of type int

  $ for pos in 5:8 6:8 7:8 8:8 9:8; do
  >   $MERLIN single type-enclosing -position $pos -filename hole.ml < hole.ml \
  >     | jq -r '.value[0].type'
  > done
  sig type u end
  T
  sig type v : value non_float end
  sig type v : value non_float end
  sig module I : sig type t val v : t end end

  $ cat > recmod.ml <<EOF
  > module rec R : sig type 'a t end = struct type t end
  > let x : int = "not an int"
  > EOF

  $ $MERLIN single errors -filename recmod.ml < recmod.ml \
  >   | revert-newlines \
  >   | jq -r '.class, .value'
  error
  Modules do not match: sig type t end is not included in sig type 'a t end
  Type declarations do not match: type t is not included in type 'a t
  They have different arities.
  File "recmod.ml", line 1, characters 19-28: Expected declaration
  File "recmod.ml", line 1, characters 42-48: Actual declaration

  $ $MERLIN single type-enclosing -position 2:4 -filename recmod.ml < recmod.ml \
  >   | revert-newlines \
  >   | jq -r '.class'
  error
