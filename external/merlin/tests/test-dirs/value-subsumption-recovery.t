  $ cat > test.ml <<'EOF'
  > module Plain : sig val f : int -> float end = struct let f x = x end
  > let plain = Plain.f 1
  > module Any : sig val f : ('a : any). 'a -> 'a end = struct let f x = x end
  > let any = Any.f
  > module type Id = sig val poly_ id : 'a -> 'a end
  > module Not_poly : Id = struct let id x = x end
  > let not_poly = Not_poly.id
  > module F_bits64_gen (M : sig val f : ('a : bits64). 'a -> 'a end) : sig
  >   val f : layout_ x. ('a : x). 'a -> 'a
  > end = M
  > module Eq = struct
  >   let poly_ k x y =
  >     let ignore _ = () in
  >     ignore x; ignore y;
  >     x
  > end
  > module type Id_prod = module type of struct
  >   let poly_ id x =
  >     let _ = (fun a b -> Eq.k #(a, b) x) in
  >     x
  > end
  > module Prod : Id_prod = struct let id x = x end
  > let prod = Prod.id
  > module Portable : sig val f : unit -> unit @@ portable end = struct
  >   let r = ref 0
  >   let f () = incr r
  > end
  > let portable = Portable.f
  > module Apply (X : sig val f : int -> int end) = struct let g = X.f end
  > module Applied = Apply (struct let f x = x +. 1. end)
  > let applied = Applied.g 1
  > let r = ref []
  > module Weak : sig val x : 'a list ref end = struct let x = r end
  > let () = r := [1]
  > let weak = Weak.x
  > let weak_fixed y =
  >   let module M : Id = struct let id = y end in
  >   ignore (y : float# -> float#)
  > let weak_any (y : ('a : any) -> 'a) =
  >   let module M : Id = struct let id = y end in
  >   ()
  > let poly_ weak_sort y =
  >   let module M : sig val f : ('a : bits64). 'a -> 'a end = struct let f = y end in
  >   ()
  > let poly_ weak_sort_result x =
  >   let module M : sig val f : ('a : bits64). 'a -> 'a end = struct let f _ = x end in
  >   x
  > let t : string = 10
  > EOF

  $ errors () {
  >   mode=$1
  >   shift
  >   $MERLIN "$mode" errors -filename test.ml "$@" < test.ml | revert-newlines \
  >     | jq -r '.value[] | "\(.start.line):\(.start.col)-\(.end.line):\(.end.col) \(.type)\n\(.message)\n"'
  > }

  $ enclosing () {
  >   line=$(echo "$2" | cut -d ':' -f 1)
  >   col=$(echo "$2" | cut -d ':' -f 2)
  >   sed -n "${line}p" test.ml
  >   printf "%*s^\n" "$(expr $col - 1)" ''
  >   $MERLIN "$1" type-enclosing -position "$2" -verbosity 0 -filename test.ml \
  >     < test.ml | revert-newlines | jq -r '.value[0].type'
  > }

  $ errors single
  1:46-1:68 typer
  Signature mismatch:
  Modules do not match:
    sig val f : 'a -> 'a end
  is not included in
    sig val f : int -> float end
  Values do not match: val f : 'a -> 'a is not included in val f : int -> float
  The type int -> int is not compatible with the type int -> float
  Type int is not compatible with type float
  File "test.ml", line 1, characters 19-39: Expected declaration
  File "test.ml", line 1, characters 57-58: Actual declaration
  
  3:52-3:74 typer
  Signature mismatch:
  Modules do not match:
    sig val f : 'a -> 'a end
  is not included in
    sig val f : ('a : any). 'a -> 'a end
  Values do not match:
    val f : 'a -> 'a
  is not included in
    val f : ('a : any). 'a -> 'a
  The type 'a -> 'a is not compatible with the type 'b -> 'b
  The layout of 'a is any
    because of the definition of f at file "test.ml", line 3, characters 17-45.
  But the layout of 'a must be representable
    because of the definition of f at file "test.ml", line 3, characters 65-70.
  File "test.ml", line 3, characters 17-45: Expected declaration
  File "test.ml", line 3, characters 63-64: Actual declaration
  
  6:23-6:46 typer
  Signature mismatch:
  Modules do not match: sig val id : 'a -> 'a end is not included in Id
  Values do not match:
    val id : 'a -> 'a
  is not included in
    val poly_ id : 'a -> 'a
  The type 'a -> 'a is not compatible with the type 'b -> 'b
  The type 'b is layout polymorphic, 
  but 'a is not layout polymorphic.
  File "test.ml", line 5, characters 21-44: Expected declaration
  File "test.ml", line 6, characters 34-36: Actual declaration
  
  10:6-10:7 typer
  Signature mismatch:
  Modules do not match:
    sig val f : ('a : bits64). 'a -> 'a end
  is not included in
    sig val poly_ f : 'a -> 'a end
  Values do not match:
    val f : ('a : bits64). 'a -> 'a
  is not included in
    val poly_ f : 'a -> 'a
  The type 'a -> 'a is not compatible with the type 'b -> 'b
  The kind of 'a is bits64
    because of the definition of f at file "test.ml", line 9, characters 2-39.
  But the kind of 'a must be a subkind of bits64
    because of the definition of f at file "test.ml", line 8, characters 29-60.
  File "test.ml", line 9, characters 2-39: Expected declaration
  File "test.ml", line 8, characters 29-60: Actual declaration
  
  22:24-22:47 typer
  Signature mismatch:
  Modules do not match: sig val id : 'a -> 'a end is not included in Id_prod
  Values do not match:
    val id : 'a -> 'a
  is not included in
    val id : layout_ l l0. ('a : l & l0). 'a -> 'a @@ stateless
  The type 'a -> 'a is not compatible with the type 'b -> 'b
  The type 'b is layout polymorphic, 
  but 'a is not layout polymorphic.
  File "test.ml", line 18, characters 12-14: Expected declaration
  File "test.ml", line 22, characters 35-37: Actual declaration
  
  24:61-27:3 typer
  Signature mismatch:
  Modules do not match:
    sig val r : int ref val f : unit -> unit end @ nonportable
  is not included in
    sig val f : unit -> unit @@ portable end @ nonportable
  Values do not match:
    val f : unit -> unit (* in a structure at nonportable *)
  is not included in
    val f : unit -> unit @@ portable (* in a structure at nonportable *)
  The first is nonportable
    because it contains a usage (of the value r at file "test.ml", line 26, characters 18-19)
    which is expected to be uncontended.
  However, the second is portable.
  File "test.ml", line 24, characters 22-54: Expected declaration
  File "test.ml", line 26, characters 6-7: Actual declaration
  
  30:17-30:53 typer
  Modules do not match: sig val f : float -> float end
  is not included in sig val f : int -> int end
  Values do not match:
  val f : float -> float
  is not included in
  val f : int -> int
  The type float -> float is not compatible with the type int -> int
  Type float is not compatible with type int
  File "test.ml", line 29, characters 22-40: Expected declaration
  File "test.ml", line 30, characters 35-36: Actual declaration
  
  33:44-33:64 typer
  Signature mismatch:
  Modules do not match:
    sig val x : int list ref end
  is not included in
    sig val x : 'a list ref end
  Values do not match:
    val x : int list ref
  is not included in
    val x : 'a list ref
  The type int list ref is not compatible with the type 'a list ref
  Type int is not compatible with type 'a
  File "test.ml", line 33, characters 18-37: Expected declaration
  File "test.ml", line 33, characters 55-56: Actual declaration
  
  37:22-37:43 typer
  Signature mismatch:
  Modules do not match: sig val id : float# -> float# end is not included in Id
  Values do not match:
    val id : float# -> float#
  is not included in
    val poly_ id : 'a -> 'a
  The type float# -> float# is not compatible with the type 'a -> 'a
  File "test.ml", line 5, characters 21-44: Expected declaration
  File "test.ml", line 37, characters 33-35: Actual declaration
  
  40:22-40:43 typer
  Signature mismatch:
  Modules do not match:
    sig val id : ('a : any). 'a -> 'a end
  is not included in
    Id
  Values do not match:
    val id : ('a : any). 'a -> 'a
  is not included in
    val poly_ id : 'a -> 'a
  The type 'a -> 'a is not compatible with the type 'b -> 'b
  Type 'a is not compatible with type 'b
  File "test.ml", line 5, characters 21-44: Expected declaration
  File "test.ml", line 40, characters 33-35: Actual declaration
  
  43:59-43:79 typer
  Signature mismatch:
  Modules do not match:
    sig val f : ('a : <genvar>). 'a end
  is not included in
    sig val f : ('a : bits64). 'a -> 'a end
  Values do not match:
    val f : ('a : <genvar>). 'a
  is not included in
    val f : ('a : bits64). 'a -> 'a
  The type 'a is not compatible with the type 'b -> 'b
  File "test.ml", line 43, characters 21-52: Expected declaration
  File "test.ml", line 43, characters 70-71: Actual declaration
  
  46:59-46:81 typer
  Signature mismatch:
  Modules do not match:
    sig val f : ('a : bits64) ('b : <genvar>). 'a -> 'b end
  is not included in
    sig val f : ('a : bits64). 'a -> 'a end
  Values do not match:
    val f : ('a : bits64) ('b : <genvar>). 'a -> 'b
  is not included in
    val f : ('a : bits64). 'a -> 'a
  The type 'a -> 'b is not compatible with the type 'a -> 'a
  Type 'b is not compatible with type 'a
  File "test.ml", line 46, characters 21-52: Expected declaration
  File "test.ml", line 46, characters 70-71: Actual declaration
  
  48:17-48:19 typer
  The constant 10 has type int but an expression was expected of type string
  

  $ errors single -short-paths
  1:46-1:68 typer
  Signature mismatch:
  Modules do not match:
    sig val f : 'a -> 'a end
  is not included in
    sig val f : int -> float end
  Values do not match: val f : 'a -> 'a is not included in val f : int -> float
  The type int -> int is not compatible with the type int -> float
  Type int is not compatible with type float
  File "test.ml", line 1, characters 19-39: Expected declaration
  File "test.ml", line 1, characters 57-58: Actual declaration
  
  3:52-3:74 typer
  Signature mismatch:
  Modules do not match:
    sig val f : 'a -> 'a end
  is not included in
    sig val f : ('a : any). 'a -> 'a end
  Values do not match:
    val f : 'a -> 'a
  is not included in
    val f : ('a : any). 'a -> 'a
  The type 'a -> 'a is not compatible with the type 'b -> 'b
  The layout of 'a is any
    because of the definition of f at file "test.ml", line 3, characters 17-45.
  But the layout of 'a must be representable
    because of the definition of f at file "test.ml", line 3, characters 65-70.
  File "test.ml", line 3, characters 17-45: Expected declaration
  File "test.ml", line 3, characters 63-64: Actual declaration
  
  6:23-6:46 typer
  Signature mismatch:
  Modules do not match: sig val id : 'a -> 'a end is not included in Id
  Values do not match:
    val id : 'a -> 'a
  is not included in
    val poly_ id : 'a -> 'a
  The type 'a -> 'a is not compatible with the type 'b -> 'b
  The type 'b is layout polymorphic, 
  but 'a is not layout polymorphic.
  File "test.ml", line 5, characters 21-44: Expected declaration
  File "test.ml", line 6, characters 34-36: Actual declaration
  
  10:6-10:7 typer
  Signature mismatch:
  Modules do not match:
    sig val f : ('a : bits64). 'a -> 'a end
  is not included in
    sig val poly_ f : 'a -> 'a end
  Values do not match:
    val f : ('a : bits64). 'a -> 'a
  is not included in
    val poly_ f : 'a -> 'a
  The type 'a -> 'a is not compatible with the type 'b -> 'b
  The kind of 'a is bits64
    because of the definition of f at file "test.ml", line 9, characters 2-39.
  But the kind of 'a must be a subkind of bits64
    because of the definition of f at file "test.ml", line 8, characters 29-60.
  File "test.ml", line 9, characters 2-39: Expected declaration
  File "test.ml", line 8, characters 29-60: Actual declaration
  
  22:24-22:47 typer
  Signature mismatch:
  Modules do not match: sig val id : 'a -> 'a end is not included in Id_prod
  Values do not match:
    val id : 'a -> 'a
  is not included in
    val id : layout_ l l0. ('a : l & l0). 'a -> 'a @@ stateless
  The type 'a -> 'a is not compatible with the type 'b -> 'b
  The type 'b is layout polymorphic, 
  but 'a is not layout polymorphic.
  File "test.ml", line 18, characters 12-14: Expected declaration
  File "test.ml", line 22, characters 35-37: Actual declaration
  
  24:61-27:3 typer
  Signature mismatch:
  Modules do not match:
    sig val r : int ref val f : unit -> unit end @ nonportable
  is not included in
    sig val f : unit -> unit @@ portable end @ nonportable
  Values do not match:
    val f : unit -> unit (* in a structure at nonportable *)
  is not included in
    val f : unit -> unit @@ portable (* in a structure at nonportable *)
  The first is nonportable
    because it contains a usage (of the value r at file "test.ml", line 26, characters 18-19)
    which is expected to be uncontended.
  However, the second is portable.
  File "test.ml", line 24, characters 22-54: Expected declaration
  File "test.ml", line 26, characters 6-7: Actual declaration
  
  30:17-30:53 typer
  Modules do not match: sig val f : float -> float end
  is not included in sig val f : int -> int end
  Values do not match:
  val f : float -> float
  is not included in
  val f : int -> int
  The type float -> float is not compatible with the type int -> int
  Type float is not compatible with type int
  File "test.ml", line 29, characters 22-40: Expected declaration
  File "test.ml", line 30, characters 35-36: Actual declaration
  
  33:44-33:64 typer
  Signature mismatch:
  Modules do not match:
    sig val x : int list ref end
  is not included in
    sig val x : 'a list ref end
  Values do not match:
    val x : int list ref
  is not included in
    val x : 'a list ref
  The type int list ref is not compatible with the type 'a list ref
  Type int is not compatible with type 'a
  File "test.ml", line 33, characters 18-37: Expected declaration
  File "test.ml", line 33, characters 55-56: Actual declaration
  
  37:22-37:43 typer
  Signature mismatch:
  Modules do not match: sig val id : float# -> float# end is not included in Id
  Values do not match:
    val id : float# -> float#
  is not included in
    val poly_ id : 'a -> 'a
  The type float# -> float# is not compatible with the type 'a -> 'a
  File "test.ml", line 5, characters 21-44: Expected declaration
  File "test.ml", line 37, characters 33-35: Actual declaration
  
  40:22-40:43 typer
  Signature mismatch:
  Modules do not match:
    sig val id : ('a : any). 'a -> 'a end
  is not included in
    Id
  Values do not match:
    val id : ('a : any). 'a -> 'a
  is not included in
    val poly_ id : 'a -> 'a
  The type 'a -> 'a is not compatible with the type 'b -> 'b
  Type 'a is not compatible with type 'b
  File "test.ml", line 5, characters 21-44: Expected declaration
  File "test.ml", line 40, characters 33-35: Actual declaration
  
  43:59-43:79 typer
  Signature mismatch:
  Modules do not match:
    sig val f : ('a : <genvar>). 'a end
  is not included in
    sig val f : ('a : bits64). 'a -> 'a end
  Values do not match:
    val f : ('a : <genvar>). 'a
  is not included in
    val f : ('a : bits64). 'a -> 'a
  The type 'a is not compatible with the type 'b -> 'b
  File "test.ml", line 43, characters 21-52: Expected declaration
  File "test.ml", line 43, characters 70-71: Actual declaration
  
  46:59-46:81 typer
  Signature mismatch:
  Modules do not match:
    sig val f : ('a : bits64) ('b : <genvar>). 'a -> 'b end
  is not included in
    sig val f : ('a : bits64). 'a -> 'a end
  Values do not match:
    val f : ('a : bits64) ('b : <genvar>). 'a -> 'b
  is not included in
    val f : ('a : bits64). 'a -> 'a
  The type 'a -> 'b is not compatible with the type 'a -> 'a
  Type 'b is not compatible with type 'a
  File "test.ml", line 46, characters 21-52: Expected declaration
  File "test.ml", line 46, characters 70-71: Actual declaration
  
  48:17-48:19 typer
  The constant 10 has type int but an expression was expected of type string
  

  $ for pos in 1:58 2:19 3:64 4:15 6:35 7:25 22:36 23:17 28:25 30:36 31:23 \
  >   33:60 34:10 35:17 37:39 38:11 40:39 42:11 43:75 45:11 46:71; do
  >   enclosing single "$pos"
  > done
  module Plain : sig val f : int -> float end = struct let f x = x end
                                                           ^
  'a -> 'a
  let plain = Plain.f 1
                    ^
  int -> float
  module Any : sig val f : ('a : any). 'a -> 'a end = struct let f x = x end
                                                                 ^
  'a -> 'a
  let any = Any.f
                ^
  'a -> 'a
  module Not_poly : Id = struct let id x = x end
                                    ^
  'a -> 'a
  let not_poly = Not_poly.id
                          ^
  'a -> 'a
  module Prod : Id_prod = struct let id x = x end
                                     ^
  'a -> 'a
  let prod = Prod.id
                  ^
  'a -> 'a
  let portable = Portable.f
                          ^
  unit -> unit
  module Applied = Apply (struct let f x = x +. 1. end)
                                     ^
  float -> float
  let applied = Applied.g 1
                        ^
  int -> int
  module Weak : sig val x : 'a list ref end = struct let x = r end
                                                             ^
  int list ref
  let () = r := [1]
           ^
  int list ref
  let weak = Weak.x
                  ^
  'a list ref
    let module M : Id = struct let id = y end in
                                        ^
  float# -> float#
    ignore (y : float# -> float#)
            ^
  float# -> float#
    let module M : Id = struct let id = y end in
                                        ^
  'a -> 'a
  let poly_ weak_sort y =
            ^
  'a -> unit
    let module M : sig val f : ('a : bits64). 'a -> 'a end = struct let f = y end in
                                                                            ^
  'a
  let poly_ weak_sort_result x =
            ^
  'a -> 'a
    let module M : sig val f : ('a : bits64). 'a -> 'a end = struct let f _ = x end in
                                                                        ^
  'a -> 'b
