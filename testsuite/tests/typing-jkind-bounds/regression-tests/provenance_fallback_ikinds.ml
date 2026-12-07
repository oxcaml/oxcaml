(* TEST
   oxpect;
*)

(* Immutable record fields used to contribute an untracked [immediate] to the
   provenance residual, suppressing the error for the one bound it obstructs. *)

type t : value mod dynamic = { mutable x : int }
[%%expect.error {|
File "_", line 1, characters 0-48:
Error: This type definition does not satisfy its kind annotation
         value mod dynamic,
       because
       - boxed records are not mod dynamic
       - mutable fields are not mod dynamic
|}]
[%%expect.type {|
|}]

type t : value mod dynamic = { mutable x : int; y : int }
[%%expect.error {|
File "_", line 1, characters 0-57:
Error: This type definition does not satisfy its kind annotation
         value mod dynamic,
       because
       - boxed records are not mod dynamic
       - mutable fields are not mod dynamic
       - int is not mod dynamic
|}]
[%%expect.type {|
|}]

type t : value mod dynamic = { x : int }
[%%expect.error {|
File "_", line 1, characters 0-40:
Error: This type definition does not satisfy its kind annotation
         value mod dynamic,
       because
       - boxed records are not mod dynamic
       - int is not mod dynamic
|}]
[%%expect.type {|
|}]

type t : value mod dynamic = #{ x : int }
[%%expect.error {|
File "_", line 1, characters 0-41:
Error: This type definition does not satisfy its kind annotation
         value mod dynamic,
       because
       - unboxed records are not mod dynamic
       - int is not mod dynamic
|}]
[%%expect.type {|
|}]

type t : value mod dynamic = A of int
[%%expect.error {|
File "_", line 1, characters 0-37:
Error: This type definition does not satisfy its kind annotation
         value mod dynamic,
       because
       - boxed variants are not mod dynamic
       - int is not mod dynamic
|}]
[%%expect.type {|
|}]

type t : value mod dynamic = A of { x : int }
[%%expect.error {|
File "_", line 1, characters 0-45:
Error: This type definition does not satisfy its kind annotation
         value mod dynamic,
       because
       - boxed variants are not mod dynamic
       - int is not mod dynamic
|}]
[%%expect.type {|
|}]

type t : value mod dynamic = A of { mutable x : int }
[%%expect.error {|
File "_", line 1, characters 0-53:
Error: This type definition does not satisfy its kind annotation
         value mod dynamic,
       because
       - boxed variants are not mod dynamic
       - mutable fields are not mod dynamic
|}]
[%%expect.type {|
|}]

type t : value mod contended = { mutable x : int; y : int }
[%%expect.error {|
File "_", line 1, characters 0-59:
Error: This type definition does not satisfy its kind annotation
         value mod contended,
       because mutable fields are not mod contended.
|}]
[%%expect.type {|
|}]

(* Each base value has its own wording; these all pick [immediate]. *)

type t : value mod dynamic = { x : int } [@@unboxed]
[%%expect.error {|
File "_", line 1, characters 0-52:
Error: This type definition does not satisfy its kind annotation
         value mod dynamic,
       because
       - unboxed records are not mod dynamic
       - int is not mod dynamic
|}]
[%%expect.type {|
|}]

type t : value mod dynamic = A of int [@@unboxed]
[%%expect.error {|
File "_", line 1, characters 0-49:
Error: This type definition does not satisfy its kind annotation
         value mod dynamic,
       because
       - unboxed variants are not mod dynamic
       - int is not mod dynamic
|}]
[%%expect.type {|
|}]

type t : value mod dynamic = A | B
[%%expect.error {|
File "_", line 1, characters 0-34:
Error: This type definition does not satisfy its kind annotation
         value mod dynamic,
       because enumeration variants are not mod dynamic.
|}]
[%%expect.type {|
|}]

type void_t : void
type t : value mod dynamic = A of void_t [@immediate_all_void_constructor]
[%%expect.error {|
File "_", line 1, characters 0-74:
Error: This type definition does not satisfy its kind annotation
         value mod dynamic,
       because
       - enumeration variants are not mod dynamic
       - void_t is not mod dynamic
|}]
[%%expect.type {|
|}]

(* A manifest with a plain mod-bounds annotation still bypasses provenance:
   [narrow_to_manifest_jkind] routes it through [constrain_type_jkind]. *)

type t : value mod dynamic = int * int
[%%expect.error {|
File "_", line 1, characters 0-38:
Error: The kind of type int * int is immutable_data
         because it's a tuple type.
       But the kind of type int * int must be a subkind of value mod dynamic
         because of the definition of t at file "<phrase_13>", line 1, characters 0-38.
|}]
[%%expect.type {|
|}]

type t : value mod contended = int ref
[%%expect.error {|
File "_", line 1, characters 0-38:
Error: The kind of type int ref is mutable_data.
       But the kind of type int ref must be a subkind of value mod contended
         because of the definition of t at file "<phrase_14>", line 1, characters 0-38.
|}]
[%%expect.type {|
|}]

(* A with-bounds annotation takes the ikind route. *)
type 'a t : immutable_data with 'a = 'a ref
[%%expect.error {|
File "_", line 1, characters 0-43:
Error: This type definition does not satisfy its kind annotation
         immutable_data with 'a,
       because ref is not mod immutable.
|}]
[%%expect.type {|
|}]
