(* TEST
    flags = "-extension layouts_alpha -no-ikinds";
    oxpect;
*)
[@@@oxpect.stop_after "lambda"]
let use_uncontended : 'a @ uncontended -> unit = fun _ -> ()
let use_portable : 'a @ portable -> unit = fun _ -> ()
let cross_contended : ('a : value mod contended) -> unit = fun _ -> ()
type ('a : value mod contended) require_contended
type ('a : value mod portable) require_portable
[%%expect.type {|
val use_uncontended : 'a -> unit
val use_portable : 'a @ portable -> unit
val cross_contended : ('a : value mod contended). 'a -> unit
type ('a : value mod contended) require_contended
type ('a : value mod portable) require_portable
|}]

type 'a t = { contended : 'a @@ contended }
[%%expect.type {|
type 'a t = { contended : 'a @@ contended; }
|}]

type t_test = int t require_contended
type t_test = int ref t require_contended
[%%expect.type {|
type t_test = int t require_contended
type t_test = int ref t require_contended
|}]

let foo (t : int ref t @ contended) = use_uncontended t
[%%expect.type {|
val foo : int ref t @ contended -> unit
|}]

let foo (t : int ref t @ contended) = use_uncontended t.contended
[%%expect.error {|
Line 1, characters 54-65:
1 | let foo (t : int ref t @ contended) = use_uncontended t.contended
                                                          ^^^^^^^^^^^
Error: This value is "contended"
         because it is the field "contended" (with some modality) of the record at line 1, characters 54-55.
       However, the highlighted expression is expected to be "uncontended".
|}]
[%%expect.type {|
|}]

let foo (t : int ref t @ contended) = cross_contended t
[%%expect.type {|
val foo : int ref t @ contended -> unit
|}]

let foo (t : int t @ nonportable) = use_portable t
[%%expect.type {|
val foo : int t -> unit
|}]

let foo (t : _ t @ nonportable) = use_portable t
[%%expect.error {|
Line 1, characters 47-48:
1 | let foo (t : _ t @ nonportable) = use_portable t
                                                   ^
Error: This value is "nonportable" but is expected to be "portable".
|}]
[%%expect.type {|
|}]

type 'a t : immutable_data with 'a @@ many = { x : 'a @@ many }
type 'a t : immutable_data with 'a @@ contended = { x : 'a @@ contended }
type 'a t : immutable_data with 'a @@ portable = { x : 'a @@ portable }
[%%expect.type {|
type 'a t = { x : 'a @@ many; }
type 'a t = { x : 'a @@ contended; }
type 'a t = { x : 'a @@ portable; }
|}]

(* Types with modalities cross even if the inner type doesn't, at deep levels of nesting *)

type 'a portable : value mod portable = { portable : 'a @@ portable }
[%%expect.type {|
type 'a portable = { portable : 'a @@ portable; }
|}]

let foo (x : (int -> int) ref portable @ nonportable) = use_portable x
[%%expect.type {|
val foo : (int -> int) ref portable -> unit
|}]

(* The portable modality works on arrow types *)

type t : value mod portable = { f : int -> int @@ portable }
type _foo = t require_portable
let foo (t : t @ nonportable) = use_portable t
[%%expect.type {|
type t = { f : int -> int @@ portable; }
type _foo = t require_portable
val foo : t -> unit
|}]

(* Product layouts *)

let use_global : ('a : value & value). 'a @ global -> unit = fun _ -> ()
let cross_global : ('a : value & value mod global). 'a -> unit = fun _ -> ()
let use_portable : ('a : value & value). 'a @ portable -> unit = fun _ -> ()
type 'a t = #{ x : 'a @@ global; y : 'a @@ global }

[%%expect.type {|
val use_global : ('a : value & value). 'a -> unit
val cross_global : ('a : value mod global & value mod global). 'a -> unit
val use_portable : ('a : value & value). 'a @ portable -> unit
type 'a t = #{ x : 'a @@ global; y : 'a @@ global; }
|}]

let foo (t : string t @ local) = use_global t

[%%expect.type {|
val foo : string t @ local -> unit
|}]

let foo (t : string t @ local) = cross_global t

[%%expect.type {|
val foo : string t @ local -> unit
|}]

let foo (t : string t @ nonportable) = use_portable t

[%%expect.type {|
val foo : string t -> unit
|}]

let foo (t : (string -> string) t @ nonportable) = use_portable t

[%%expect.error {|
Line 1, characters 64-65:
1 | let foo (t : (string -> string) t @ nonportable) = use_portable t
                                                                    ^
Error: This value is "nonportable" but is expected to be "portable".
|}]
[%%expect.type {|
|}]
