(* TEST
 flags = "-kind-verbosity 2";
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

(* CR: We're failing to display top modal bounds and implied modal bounds. *)

(* CR: We should show non-top modal bounds first. *)

type t : value
[%%expect.type {|

type t
|}]

type t : immutable_data
[%%expect.type {|
type t
  : value non_float non_null
      mod forkable
          unyielding
          many
          stateless
          immutable
          portable
          contended
          local
          unique
          static
          internal
|}]

type t : immediate
[%%expect.type {|
type t
  : value non_pointer non_null
      mod global
          many
          stateless
          immutable
          forkable
          unyielding
          aliased
          portable
          contended
          external_
          static
|}]

type t : float64
[%%expect.type {|
type t
  : float64
      mod external_
          local
          unforkable
          yielding
          once
          unique
          stateful
          read_write
          nonportable
          uncontended
          static
|}]

type t : any
[%%expect.type {|
type t
  : any
      mod local
          unforkable
          yielding
          once
          unique
          stateful
          read_write
          nonportable
          uncontended
          static
          internal
|}]

type t : value mod portable
[%%expect.type {|
type t
  : value separable non_null
      mod portable
          local
          unforkable
          yielding
          once
          unique
          stateful
          read_write
          uncontended
          static
          internal
|}]

type t : value mod stateless
[%%expect.type {|
type t
  : value separable non_null
      mod stateless
          portable
          local
          unforkable
          yielding
          once
          unique
          read_write
          uncontended
          static
          internal
|}]

type 'a t : immutable_data with 'a
[%%expect.type {|
type 'a t
  : value non_float non_null
      mod forkable
          unyielding
          many
          stateless
          immutable
          portable
          contended
          local
          unique
          static
          internal
      with 'a
|}]

type ('a : immutable_data) t
[%%expect.type {|
type ('a
     : value non_float non_null
         mod forkable
             unyielding
             many
             stateless
             immutable
             portable
             contended
             local
             unique
             static
             internal)
     t
|}]

type ('a : value mod stateless) t
[%%expect.type {|
type ('a
     : value separable non_null
         mod stateless
             portable
             local
             unforkable
             yielding
             once
             unique
             read_write
             uncontended
             static
             internal)
     t
|}]

type 'a t : value mod portable external_ with 'a @@ external_
[%%expect.type {|
type 'a t
  : value separable non_null
      mod portable
          external_
          local
          unforkable
          yielding
          once
          unique
          stateful
          read_write
          uncontended
          static
      with 'a @@ external_
|}]

type 'a t : value mod external_ with 'a @@ external_
[%%expect.type {|
type 'a t
  : value separable non_null
      mod external_
          local
          unforkable
          yielding
          once
          unique
          stateful
          read_write
          nonportable
          uncontended
          static
|}]

type 'a t : immutable_data with 'a @@ external_
[%%expect.type {|
type 'a t
  : value non_float non_null
      mod forkable
          unyielding
          many
          stateless
          immutable
          portable
          contended
          local
          unique
          static
          internal
      with 'a
|}]
