  $ cat >test.ml <<'EOF'
  > module Deep : sig
  >   val x : bool * int
  > end = struct
  >   let x = (false, "")
  > end
  > 
  > let deep = snd Deep.x + 1
  > 
  > module Shadow = struct
  >   module type s
  >   type t = A
  >   module M : sig val f : (module s) -> t -> t end = struct
  >     module type s
  >     type t = B
  >     let f (module X : s) A = B
  >   end
  >   let g (x : (module s)) : t = M.f x A
  > end
  > 
  > type t = [ `A of int | `B of [ `BA | `BB of unit list ] | `C of unit ]
  > 
  > module Variants : sig
  >   val a : t -> t
  > end = struct
  >   let a = function
  >     | `A 1 -> `B `BA
  >     | _ -> `B (`BB [1; 2; 3])
  > end
  > 
  > let variants : t = Variants.a (`C ())
  > 
  > class c = object method m = 0 end
  > 
  > module Objects : sig
  >   val f : #c -> #c
  > end = struct
  >   let f (x : #c) = x
  > end
  > 
  > let objects = (Objects.f (new c))#m
  > 
  > module Recursive : sig
  >   val f : < m : 'b. 'b * ('b * < m : 'c. 'c * 'bar > as 'bar) > -> unit
  > end = struct
  >   let f (x : < m : 'a. 'a * ('a * 'foo) > as 'foo) = ()
  > end
  > 
  > let recursive = Recursive.f
  > 
  > let pair = List.hd [fun (_ : int * 'a) -> ()]
  > 
  > module Tuple : sig
  >   val f : string * float -> unit
  > end = struct
  >   let f = pair
  > end
  > 
  > let () = Tuple.f ("", 0.)
  > let () = pair (1, object method m = [ `A ] end)
  > 
  > let spine = ref []
  > let hidden = ref None
  > 
  > module Shared : sig
  >   val f : 'a option -> int -> unit
  > end = struct
  >   let f l h = spine := l; hidden := Some h
  > end
  > 
  > let () = hidden := Some !spine
  > let () = spine := [object method m = !hidden end]
  > let shared = (spine, hidden, Shared.f)
  > 
  > module Long = struct
  >   module Path = struct
  >     type 'a u = U of 'a
  >   end
  > end
  > 
  > type 'a short = 'a Long.Path.u
  > 
  > module Short_paths : sig
  >   val f : int Long.Path.u -> string Long.Path.u
  > end = struct
  >   let f (Long.Path.U x) = Long.Path.U (x + 1)
  > end
  > 
  > let short_paths = Short_paths.f (Long.Path.U 0)
  > 
  > let x : int = "not an int"
  > EOF

  $ errors() {
  >   $MERLIN single errors -filename test.ml "$@" < test.ml | revert-newlines \
  >     | jq -r '.value[] | "\(.start.line):\(.start.col)-\(.end.line):\(.end.col)\n\(.message)"'
  > }

  $ errors
  3:6-5:3
  Signature mismatch:
  Modules do not match:
    sig val x : bool * string end
  is not included in
    sig val x : bool * int end
  Values do not match:
    val x : bool * string
  is not included in
    val x : bool * int
  The type bool * string is not compatible with the type bool * int
  Type string is not compatible with type int
  File "test.ml", line 2, characters 2-20: Expected declaration
  File "test.ml", line 4, characters 6-7: Actual declaration
  12:52-16:5
  Signature mismatch:
  Modules do not match:
    sig module type s type t = B val f : (module s) -> t/2 -> t/1 end
  is not included in
    sig val f : (module s) -> t -> t end
  Values do not match:
    val f : (module s/1) -> t/2 -> t/1
  is not included in
    val f : (module s/2) -> t/2 -> t/2
  The type (module s/1) -> t/2 -> t/1 is not compatible with the type
    (module s/2) -> t/2 -> t/2
  Modules do not match: s/1 is not included in s/2
  File "test.ml", line 14, characters 4-14:
    Definition of type t/1
  File "test.ml", line 11, characters 2-12:
    Definition of type t/2
  File "test.ml", line 13, characters 4-17:
    Definition of module type s/1
  File "test.ml", line 10, characters 2-15:
    Definition of module type s/2
  File "test.ml", line 12, characters 17-45: Expected declaration
  File "test.ml", line 15, characters 8-9: Actual declaration
  24:6-28:3
  Signature mismatch:
  Modules do not match:
    sig val a : [> `A of int ] -> [> `B of [> `BA | `BB of int list ] ] end
  is not included in
    sig val a : t -> t end
  Values do not match:
    val a : [> `A of int ] -> [> `B of [> `BA | `BB of int list ] ]
  is not included in
    val a : t -> t
  The type
    [ `A of int | `B of [ `BA | `BB of unit list ] | `C of unit ] ->
    [> `B of [> `BA | `BB of int list ] ]
  is not compatible with the type t -> t
  Type [> `B of [> `BA | `BB of int list ] ] is not compatible with type
    t = [ `A of int | `B of [ `BA | `BB of unit list ] | `C of unit ]
  Types for tag `BB are incompatible
  File "test.ml", line 23, characters 2-16: Expected declaration
  File "test.ml", line 25, characters 6-7: Actual declaration
  36:6-38:3
  Signature mismatch:
  Modules do not match:
    sig val f : (#c as 'a) -> 'a end
  is not included in
    sig val f : #c -> #c end
  Values do not match:
    val f : (#c as 'a) -> 'a
  is not included in
    val f : #c -> #c
  The type (#c as 'a) -> 'a is not compatible with the type #c -> #c
  Type #c as 'a = < m : int; .. > is not compatible with type
    #c as 'b = < m : int; .. >
  Type 'a is not compatible with type 'b
  File "test.ml", line 35, characters 2-18: Expected declaration
  File "test.ml", line 37, characters 6-7: Actual declaration
  44:6-46:3
  Signature mismatch:
  Modules do not match:
    sig val f : (< m : 'a. 'a * ('a * 'b) > as 'b) -> unit end
  is not included in
    sig val f : < m : 'b. 'b * ('b * < m : 'c. 'c * 'a > as 'a) > -> unit end
  Values do not match:
    val f : (< m : 'a. 'a * ('a * 'b) > as 'b) -> unit
  is not included in
    val f : < m : 'b. 'b * ('b * < m : 'c. 'c * 'a > as 'a) > -> unit
  The type (< m : 'a. 'a * ('a * 'd) > as 'd) -> unit
  is not compatible with the type
    < m : 'b. 'b * ('b * < m : 'c. 'c * 'e > as 'e) > -> unit
  The method m has type 'a. 'a * ('a * < m : 'a. 'f >) as 'f,
  but the expected method type was 'c. 'c * ('b * < m : 'c. 'g >) as 'g
  The universal variable 'b would escape its scope
  File "test.ml", line 43, characters 2-71: Expected declaration
  File "test.ml", line 45, characters 6-7: Actual declaration
  54:6-56:3
  Signature mismatch:
  Modules do not match:
    sig val f : int * < m : ([> `A ] as '_weak1) list > -> unit end
  is not included in
    sig val f : string * float -> unit end
  Values do not match:
    val f : int * < m : ([> `A ] as '_weak1) list > -> unit
  is not included in
    val f : string * float -> unit
  The type int * < m : ([> `A ] as '_weak1) list > -> unit
  is not compatible with the type string * float -> unit
  Type int is not compatible with type string
  File "test.ml", line 53, characters 2-32: Expected declaration
  File "test.ml", line 55, characters 6-7: Actual declaration
  66:6-68:3
  Signature mismatch:
  Modules do not match:
    sig val f : (< m : ('a list as 'b) option > as 'a) list -> 'b -> unit end
  is not included in
    sig val f : 'a option -> int -> unit end
  Values do not match:
    val f : (< m : ('a list as 'b) option > as 'a) list -> 'b -> unit
  is not included in
    val f : 'a option -> int -> unit
  The type (< m : ('a list as 'b) option > as 'a) list -> 'b -> unit
  is not compatible with the type 'c option -> int -> unit
  Type (< m : 'a list option > as 'a) list is not compatible with type
    'c option
  File "test.ml", line 65, characters 2-34: Expected declaration
  File "test.ml", line 67, characters 6-7: Actual declaration
  84:6-86:3
  Signature mismatch:
  Modules do not match:
    sig val f : int Long.Path.u -> int Long.Path.u end
  is not included in
    sig val f : int Long.Path.u -> string Long.Path.u end
  Values do not match:
    val f : int Long.Path.u -> int Long.Path.u
  is not included in
    val f : int Long.Path.u -> string Long.Path.u
  The type int Long.Path.u -> int Long.Path.u is not compatible with the type
    int Long.Path.u -> string Long.Path.u
  Type int is not compatible with type string
  File "test.ml", line 83, characters 2-47: Expected declaration
  File "test.ml", line 85, characters 6-7: Actual declaration
  90:14-90:26
  This constant has type string but an expression was expected of type int

  $ errors -short-paths
  3:6-5:3
  Signature mismatch:
  Modules do not match:
    sig val x : bool * string end
  is not included in
    sig val x : bool * int end
  Values do not match:
    val x : bool * string
  is not included in
    val x : bool * int
  The type bool * string is not compatible with the type bool * int
  Type string is not compatible with type int
  File "test.ml", line 2, characters 2-20: Expected declaration
  File "test.ml", line 4, characters 6-7: Actual declaration
  12:52-16:5
  Signature mismatch:
  Modules do not match:
    sig module type s type t = B val f : (module s) -> t/2 -> t/1 end
  is not included in
    sig val f : (module s) -> t -> t end
  Values do not match:
    val f : (module s/1) -> t/2 -> t/1
  is not included in
    val f : (module s/2) -> t/2 -> t/2
  The type (module s/1) -> t/2 -> t/1 is not compatible with the type
    (module s/2) -> t/2 -> t/2
  Modules do not match: s/1 is not included in s/2
  File "test.ml", line 14, characters 4-14:
    Definition of type t/1
  File "test.ml", line 11, characters 2-12:
    Definition of type t/2
  File "test.ml", line 13, characters 4-17:
    Definition of module type s/1
  File "test.ml", line 10, characters 2-15:
    Definition of module type s/2
  File "test.ml", line 12, characters 17-45: Expected declaration
  File "test.ml", line 15, characters 8-9: Actual declaration
  24:6-28:3
  Signature mismatch:
  Modules do not match:
    sig val a : [> `A of int ] -> [> `B of [> `BA | `BB of int list ] ] end
  is not included in
    sig val a : t -> t end
  Values do not match:
    val a : [> `A of int ] -> [> `B of [> `BA | `BB of int list ] ]
  is not included in
    val a : t -> t
  The type
    [ `A of int | `B of [ `BA | `BB of unit list ] | `C of unit ] ->
    [> `B of [> `BA | `BB of int list ] ]
  is not compatible with the type t -> t
  Type [> `B of [> `BA | `BB of int list ] ] is not compatible with type
    t = [ `A of int | `B of [ `BA | `BB of unit list ] | `C of unit ]
  Types for tag `BB are incompatible
  File "test.ml", line 23, characters 2-16: Expected declaration
  File "test.ml", line 25, characters 6-7: Actual declaration
  36:6-38:3
  Signature mismatch:
  Modules do not match:
    sig val f : (#c as 'a) -> 'a end
  is not included in
    sig val f : #c -> #c end
  Values do not match:
    val f : (#c as 'a) -> 'a
  is not included in
    val f : #c -> #c
  The type (#c as 'a) -> 'a is not compatible with the type #c -> #c
  Type #c as 'a = < m : int; .. > is not compatible with type
    #c as 'b = < m : int; .. >
  Type 'a is not compatible with type 'b
  File "test.ml", line 35, characters 2-18: Expected declaration
  File "test.ml", line 37, characters 6-7: Actual declaration
  44:6-46:3
  Signature mismatch:
  Modules do not match:
    sig val f : (< m : 'a. 'a * ('a * 'b) > as 'b) -> unit end
  is not included in
    sig val f : < m : 'b. 'b * ('b * < m : 'c. 'c * 'a > as 'a) > -> unit end
  Values do not match:
    val f : (< m : 'a. 'a * ('a * 'b) > as 'b) -> unit
  is not included in
    val f : < m : 'b. 'b * ('b * < m : 'c. 'c * 'a > as 'a) > -> unit
  The type (< m : 'a. 'a * ('a * 'd) > as 'd) -> unit
  is not compatible with the type
    < m : 'b. 'b * ('b * < m : 'c. 'c * 'e > as 'e) > -> unit
  The method m has type 'a. 'a * ('a * < m : 'a. 'f >) as 'f,
  but the expected method type was 'c. 'c * ('b * < m : 'c. 'g >) as 'g
  The universal variable 'b would escape its scope
  File "test.ml", line 43, characters 2-71: Expected declaration
  File "test.ml", line 45, characters 6-7: Actual declaration
  54:6-56:3
  Signature mismatch:
  Modules do not match:
    sig val f : int * < m : ([> `A ] as '_weak1) list > -> unit end
  is not included in
    sig val f : string * float -> unit end
  Values do not match:
    val f : int * < m : ([> `A ] as '_weak1) list > -> unit
  is not included in
    val f : string * float -> unit
  The type int * < m : ([> `A ] as '_weak1) list > -> unit
  is not compatible with the type string * float -> unit
  Type int is not compatible with type string
  File "test.ml", line 53, characters 2-32: Expected declaration
  File "test.ml", line 55, characters 6-7: Actual declaration
  66:6-68:3
  Signature mismatch:
  Modules do not match:
    sig val f : (< m : ('a list as 'b) option > as 'a) list -> 'b -> unit end
  is not included in
    sig val f : 'a option -> int -> unit end
  Values do not match:
    val f : (< m : ('a list as 'b) option > as 'a) list -> 'b -> unit
  is not included in
    val f : 'a option -> int -> unit
  The type (< m : ('a list as 'b) option > as 'a) list -> 'b -> unit
  is not compatible with the type 'c option -> int -> unit
  Type (< m : 'a list option > as 'a) list is not compatible with type
    'c option
  File "test.ml", line 65, characters 2-34: Expected declaration
  File "test.ml", line 67, characters 6-7: Actual declaration
  84:6-86:3
  Signature mismatch:
  Modules do not match:
    sig val f : int short -> int short end
  is not included in
    sig val f : int short -> string short end
  Values do not match:
    val f : int short -> int short
  is not included in
    val f : int short -> string short
  The type int short -> int short is not compatible with the type
    int short -> string short
  Type int is not compatible with type string
  File "test.ml", line 83, characters 2-47: Expected declaration
  File "test.ml", line 85, characters 6-7: Actual declaration
  90:14-90:26
  This constant has type string but an expression was expected of type int

  $ type_at() {
  >   $MERLIN single type-enclosing -position "$1" -index 0 -filename test.ml \
  >     "${@:2}" < test.ml | revert-newlines | jq -r '.value[0].type'
  > }

  $ type_at 7:20
  bool * int

  $ type_at 4:6
  bool * string

  $ type_at 30:28
  t -> t

  $ type_at 25:6
  [> `A of int ] -> [> `B of [> `BA | `BB of int list ] ]

  $ type_at 40:23
  #c -> #c

  $ type_at 37:6
  (#c as 'a) -> 'a

  $ type_at 48:26
  < m : 'b. 'b * ('b * < m : 'c. 'c * 'a > as 'a) > -> unit

  $ type_at 45:6
  (< m : 'a. 'a * ('a * 'b) > as 'b) -> unit

  $ type_at 58:15
  string * float -> unit

  $ type_at 55:6
  int * < m : ([> `A ] as '_weak1) list > -> unit

  $ type_at 59:9
  int * < m : ([> `A ] as '_weak1) list > -> unit

  $ type_at 72:36
  'a option -> int -> unit

  $ type_at 67:6
  (< m : ('a list as 'b) option > as 'a) list -> 'b -> unit

  $ type_at 72:14
  (< m : 'a list option > as 'a) list ref

  $ type_at 72:21
  (< m : 'a option > list as 'a) option ref

  $ type_at 88:30 -short-paths
  int short -> string short

  $ type_at 85:6 -short-paths
  int short -> int short
