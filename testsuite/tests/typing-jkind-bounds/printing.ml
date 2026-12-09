(* TEST
    flags = "-extension layouts_alpha -no-ikinds";
    oxpect;
*)

(* Test printing errors *)

type t : immediate = A of int
[%%expect.error {|
File "_", line 1, characters 0-29:
Error: The layout of type t is value non_float
         because it's a boxed variant type.
       But the layout of type t must be a sublayout of value non_pointer
         because of the annotation on the declaration of the type t.
       Note: The layout of immediate is value non_pointer.
       Note: The kinds mutable_data, immutable_data, and sync_data have
       the layout value non_float.
|}]
[%%expect.type {|
|}]

type 'a t : immutable_data = A of 'a
[%%expect.error {|
File "_", line 1, characters 0-36:
Error: The kind of type t is immutable_data with 'a
         because it's a boxed variant type.
       But the kind of type t must be a subkind of immutable_data
         because of the annotation on the declaration of the type t.
|}]
[%%expect.type {|
|}]

type ('a, 'b) t : immutable_data with 'a = { a : 'a; b : 'b }
[%%expect.error {|
File "_", line 1, characters 0-61:
Error: The kind of type t is immutable_data with 'a with 'b
         because it's a boxed record type.
       But the kind of type t must be a subkind of immutable_data with 'a
         because of the annotation on the declaration of the type t.
|}]
[%%expect.type {|
|}]

type 'a t : immutable_data = Foo of 'a @@ portable
[%%expect.error {|
File "_", line 1, characters 0-50:
Error: The kind of type t is immutable_data with 'a @@ portable
         because it's a boxed variant type.
       But the kind of type t must be a subkind of immutable_data
         because of the annotation on the declaration of the type t.
       
       The first mode-crosses less than the second along:
         linearity: mod many with 'a ≰ mod many
         contention: mod contended with 'a ≰ mod contended
         forkable: mod forkable with 'a ≰ mod forkable
         yielding: mod unyielding with 'a ≰ mod unyielding
         statefulness: mod stateless with 'a ≰ mod stateless
         visibility: mod immutable with 'a ≰ mod immutable
|}]
[%%expect.type {|
|}]

type 'a shared_direct : value mod shared with 'a
type 'a shareable_direct : value mod shareable with 'a
type 'a reading_direct : value mod reading with 'a
type 'a read_direct : value mod read with 'a
[%%expect.type {|
type 'a read_direct : value mod read with 'a
|}]

type middle_payload
type shared_with : immutable_data with middle_payload @@ shared
type corrupted_with : immutable_data with middle_payload @@ corrupted
type shareable_with : immutable_data with middle_payload @@ shareable
type corruptible_with : immutable_data with middle_payload @@ corruptible
type read_with : immutable_data with middle_payload @@ read
type write_with : immutable_data with middle_payload @@ write
type reading_with : immutable_data with middle_payload @@ reading
type writing_with : immutable_data with middle_payload @@ writing
[%%expect.type {|
type writing_with : immutable_data with middle_payload @@ writing
|}]

module M : sig
  type t : immutable_data
end = struct
  type 'a t = Foo of 'a
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type 'a t = Foo of 'a end
       is not included in
         sig type t : immutable_data end
       Type declarations do not match:
         type 'a t = Foo of 'a
       is not included in
         type t : immutable_data
       They have different arities.
       File "<phrase_17>", line 1, characters 2-25: Expected declaration
       File "<phrase_17>", line 3, characters 2-23: Actual declaration
|}]
[%%expect.type {|
|}]

module M : sig
  type 'a t : immutable_data
end = struct
  type 'a t = Foo of 'a @@ contended many
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type 'a t = Foo of 'a @@ many contended end
       is not included in
         sig type 'a t : immutable_data end
       Type declarations do not match:
         type 'a t = Foo of 'a @@ many contended
       is not included in
         type 'a t : immutable_data
       The kind of the first is immutable_data with 'a @@ many contended
         because of the definition of t at file "<phrase_18>", line 3, characters 2-41.
       But the kind of the first must be a subkind of immutable_data
         because of the definition of t at file "<phrase_18>", line 1, characters 2-28.
       
       The first mode-crosses less than the second along:
         portability: mod portable with 'a ≰ mod portable
         forkable: mod forkable with 'a ≰ mod forkable
         yielding: mod unyielding with 'a ≰ mod unyielding
         statefulness: mod stateless with 'a ≰ mod stateless
         visibility: mod immutable with 'a ≰ mod immutable
       File "<phrase_18>", line 1, characters 2-28: Expected declaration
       File "<phrase_18>", line 3, characters 2-41: Actual declaration
|}]
[%%expect.type {|
|}]

module M : sig
  type a
  type t : immutable_data with a @@ portable
end = struct
    type a
    type t = Foo of a | Bar of a @@ contended
end
[%%expect.error {|
File "_", lines 3-6, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type a type t = Foo of a | Bar of a @@ contended end
       is not included in
         sig type a type t : immutable_data with a @@ portable end
       Type declarations do not match:
         type t = Foo of a | Bar of a @@ contended
       is not included in
         type t : immutable_data with a @@ portable
       The kind of the first is immutable_data with a
         because of the definition of t at file "<phrase_19>", line 5, characters 4-45.
       But the kind of the first must be a subkind of 
           immutable_data with a @@ portable
         because of the definition of t at file "<phrase_19>", line 2, characters 2-44.
       
       The first mode-crosses less than the second along:
         portability: mod portable with a ≰ mod portable
       File "<phrase_19>", line 2, characters 2-44: Expected declaration
       File "<phrase_19>", line 5, characters 4-45: Actual declaration
|}]
[%%expect.type {|
|}]

type a
type ('a : immutable_data) t
let f () : a t = failwith ""
[%%expect.error {|
File "_", line 1, characters 11-12:
Error: This type a should be an instance of type ('a : immutable_data)
       The layout of a is value
         because of the definition of a at file "<phrase_20>", line 1, characters 0-6.
       But the layout of a must be a sublayout of value non_float
         because of the definition of t at file "<phrase_21>", line 1, characters 0-28.
       Note: The kinds mutable_data, immutable_data, and sync_data have
       the layout value non_float.
|}]
[%%expect.type {|
|}]

type a = int ref
type ('a : immutable_data) t
let f () : a t = failwith ""
[%%expect.error {|
File "_", line 1, characters 11-12:
Error: This type a = int ref should be an instance of type
         ('a : immutable_data)
       The kind of a is mutable_data.
       But the kind of a must be a subkind of immutable_data
         because of the definition of t at file "<phrase_24>", line 1, characters 0-28.
|}]
[%%expect.type {|
|}]

type 'a u = Foo of 'a @@ portable
type ('a : immutable_data) t
let f () : (int -> int) u t = failwith ""
[%%expect.error {|
File "_", line 1, characters 11-25:
Error: This type (int -> int) u should be an instance of type
         ('a : immutable_data)
       The kind of (int -> int) u is value non_float mod immutable portable
         because of the definition of u at file "<phrase_26>", line 1, characters 0-33.
       But the kind of (int -> int) u must be a subkind of immutable_data
         because of the definition of t at file "<phrase_27>", line 1, characters 0-28.
|}]
[%%expect.type {|
|}]

module M : sig
  type t : value mod portable
end = struct
  type t : value mod contended
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t : value mod contended end
       is not included in
         sig type t : value mod portable end
       Type declarations do not match:
         type t : value mod contended
       is not included in
         type t : value mod portable
       The kind of the first is value mod contended
         because of the definition of t at file "<phrase_29>", line 3, characters 2-30.
       But the kind of the first must be a subkind of value mod portable
         because of the definition of t at file "<phrase_29>", line 1, characters 2-29.
       File "<phrase_29>", line 1, characters 2-29: Expected declaration
       File "<phrase_29>", line 3, characters 2-30: Actual declaration
|}]
[%%expect.type {|
|}]

module M : sig
  type 'a t : value mod portable with 'a
end = struct
  type 'a t : value mod contended with 'a
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type 'a t : value mod contended with 'a end
       is not included in
         sig type 'a t : value mod portable with 'a end
       Type declarations do not match:
         type 'a t : value mod contended with 'a
       is not included in
         type 'a t : value mod portable with 'a
       The kind of the first is value mod contended with 'a
         because of the definition of t at file "<phrase_30>", line 3, characters 2-41.
       But the kind of the first must be a subkind of 
           value mod portable with 'a
         because of the definition of t at file "<phrase_30>", line 1, characters 2-40.
       File "<phrase_30>", line 1, characters 2-40: Expected declaration
       File "<phrase_30>", line 3, characters 2-41: Actual declaration
|}]
[%%expect.type {|
|}]

module M : sig
  type 'a t : value mod portable contended with 'a
end = struct
  type 'a t : value mod contended with 'a
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type 'a t : value mod contended with 'a end
       is not included in
         sig type 'a t : value mod portable contended with 'a end
       Type declarations do not match:
         type 'a t : value mod contended with 'a
       is not included in
         type 'a t : value mod portable contended with 'a
       The kind of the first is value mod contended with 'a
         because of the definition of t at file "<phrase_31>", line 3, characters 2-41.
       But the kind of the first must be a subkind of 
           value mod portable contended with 'a
         because of the definition of t at file "<phrase_31>", line 1, characters 2-50.
       File "<phrase_31>", line 1, characters 2-50: Expected declaration
       File "<phrase_31>", line 3, characters 2-41: Actual declaration
|}]
[%%expect.type {|
|}]

module M : sig
  type 'a t : value mod portable with 'a @@ portable
end = struct
  type 'a t : value mod portable with 'a
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type 'a t : value mod portable with 'a end
       is not included in
         sig type 'a t : value mod portable end
       Type declarations do not match:
         type 'a t : value mod portable with 'a
       is not included in
         type 'a t : value mod portable
       The kind of the first is value mod portable with 'a
         because of the definition of t at file "<phrase_32>", line 3, characters 2-40.
       But the kind of the first must be a subkind of value mod portable
         because of the definition of t at file "<phrase_32>", line 1, characters 2-52.
       File "<phrase_32>", line 1, characters 2-52: Expected declaration
       File "<phrase_32>", line 3, characters 2-40: Actual declaration
|}]
[%%expect.type {|
|}]

module M : sig
  type 'a t : immutable_data with 'a ref
end = struct
  type 'a t : mutable_data with 'a
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type 'a t : mutable_data with 'a end
       is not included in
         sig type 'a t : mutable_data with 'a @@ forkable unyielding many end
       Type declarations do not match:
         type 'a t : mutable_data with 'a
       is not included in
         type 'a t : mutable_data with 'a @@ forkable unyielding many
       The kind of the first is mutable_data with 'a
         because of the definition of t at file "<phrase_33>", line 3, characters 2-34.
       But the kind of the first must be a subkind of 
           mutable_data with 'a @@ forkable unyielding many
         because of the definition of t at file "<phrase_33>", line 1, characters 2-40.
       
       The first mode-crosses less than the second along:
         linearity: mod many with 'a ≰ mod many
         forkable: mod forkable with 'a ≰ mod forkable
         yielding: mod unyielding with 'a ≰ mod unyielding
       File "<phrase_33>", line 1, characters 2-40: Expected declaration
       File "<phrase_33>", line 3, characters 2-34: Actual declaration
|}]
[%%expect.type {|
|}]

module M : sig
  type 'a t : value mod portable with 'a @@ portable
end = struct
  type 'a t : value mod portable with 'a @@ portable with 'a
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type 'a t : value mod portable with 'a end
       is not included in
         sig type 'a t : value mod portable end
       Type declarations do not match:
         type 'a t : value mod portable with 'a
       is not included in
         type 'a t : value mod portable
       The kind of the first is value mod portable with 'a
         because of the definition of t at file "<phrase_34>", line 3, characters 2-60.
       But the kind of the first must be a subkind of value mod portable
         because of the definition of t at file "<phrase_34>", line 1, characters 2-52.
       File "<phrase_34>", line 1, characters 2-52: Expected declaration
       File "<phrase_34>", line 3, characters 2-60: Actual declaration
|}]
[%%expect.type {|
|}]

type 'a t_mutable : mutable_data with 'a
module M : sig
  type 'a t : immutable_data with 'a list with 'a option
end = struct
  type 'a t : immutable_data with 'a t_mutable
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type 'a t : immutable_data with 'a t_mutable end
       is not included in
         sig type 'a t : immutable_data with 'a end
       Type declarations do not match:
         type 'a t : immutable_data with 'a t_mutable
       is not included in
         type 'a t : immutable_data with 'a
       The kind of the first is immutable_data with 'a t_mutable
         because of the definition of t at file "<phrase_36>", line 3, characters 2-46.
       But the kind of the first must be a subkind of immutable_data with 'a
         because of the definition of t at file "<phrase_36>", line 1, characters 2-56.
       File "<phrase_36>", line 1, characters 2-56: Expected declaration
       File "<phrase_36>", line 3, characters 2-46: Actual declaration
|}]
[%%expect.type {|
|}]

module M : sig
  type 'a t : immutable_data with 'a list with 'a option
end = struct
  type 'a t : immutable_data with 'a ref
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type 'a t : mutable_data with 'a @@ forkable unyielding many end
       is not included in
         sig type 'a t : immutable_data with 'a end
       Type declarations do not match:
         type 'a t : mutable_data with 'a @@ forkable unyielding many
       is not included in
         type 'a t : immutable_data with 'a
       The kind of the first is 
           mutable_data with 'a @@ forkable unyielding many
         because of the definition of t at file "<phrase_37>", line 3, characters 2-40.
       But the kind of the first must be a subkind of immutable_data with 'a
         because of the definition of t at file "<phrase_37>", line 1, characters 2-56.
       
       The first mode-crosses less than the second along:
         contention: mod uncontended ≰ mod contended with 'a
         visibility: mod read_write ≰ mod immutable with 'a
       File "<phrase_37>", line 1, characters 2-56: Expected declaration
       File "<phrase_37>", line 3, characters 2-40: Actual declaration
|}]
[%%expect.type {|
|}]
