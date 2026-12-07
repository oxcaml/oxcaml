(* TEST
 flags = "-kind-verbosity 1";
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

type t : value
[%%expect.type {|

type t
|}]

type t : immutable_data
[%%expect.type {|
type t : value non_float mod forkable unyielding many stateless immutable
|}]

type t : immediate
[%%expect.type {|
type t : value non_pointer mod global many stateless immutable
|}]

type t : float64
[%%expect.type {|
type t : float64
|}]

type t : any
[%%expect.type {|
type t : any
|}]

type t : value mod portable
[%%expect.type {|
type t : value mod portable
|}]

type t : value mod stateless
[%%expect.type {|
type t : value mod stateless
|}]

type 'a t : immutable_data with 'a
[%%expect.type {|
type 'a t
  : value non_float mod forkable unyielding many stateless immutable with 'a
|}]

type ('a : immutable_data) t
[%%expect.type {|
type ('a : value non_float mod forkable unyielding many stateless immutable)
     t
|}]

type ('a : value mod stateless) t
[%%expect.type {|
type ('a : value mod stateless) t
|}]

type 'a t : value mod portable external_ with 'a @@ external_
[%%expect.type {|
type 'a t : value mod portable external_ with 'a @@ external_
|}]

type 'a t : value mod external_ with 'a @@ external_
[%%expect.type {|
type 'a t : value mod external_
|}]

type 'a t : immutable_data with 'a @@ external_
[%%expect.type {|
type 'a t
  : value non_float mod forkable unyielding many stateless immutable with 'a
|}]
