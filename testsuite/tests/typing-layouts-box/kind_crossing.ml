(* TEST
 {
   oxpect;
 }{
   flags = "-no-ikinds";
   oxpect;
 }
*)
[@@@oxpect.stop_after "lambda"]

(* Tests for the mode crossing of box kinds.

   [k box] crosses like [mutable_data with (type : k)]. *)

(**** [immediate box] crosses like [mutable_data] ****)

module M : sig
  type t : immediate box mod many forkable stateless unyielding
end = struct
  type t : immediate box
end
[%%expect.type {|
|}]

module M : sig
  type t : immediate box
end = struct
  type t : immediate box mod many forkable stateless unyielding
end
[%%expect.type {|
|}]

module Not_mod_contended : sig
  type t : immediate box mod contended
end = struct
  type t : immediate box
end
[%%expect.error {|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   type t : immediate box
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig type t : immediate box end
       is not included in
         sig type t : immediate box mod contended end
       Type declarations do not match:
         type t : immediate box
       is not included in
         type t : immediate box mod contended
       The kind of the first is immediate box
         because of the definition of t at line 4, characters 2-24.
       But the kind of the first must be a subkind of
           immediate box mod contended
         because of the definition of t at line 2, characters 2-38.
|}]
[%%expect.type {|
|}]

module Not_mod_external : sig
  type t : immediate box mod external_
end = struct
  type t : immediate box
end
[%%expect.error {|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   type t : immediate box
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig type t : immediate box end
       is not included in
         sig type t : immediate box mod external_ end
       Type declarations do not match:
         type t : immediate box
       is not included in
         type t : immediate box mod external_
       The kind of the first is immediate box
         because of the definition of t at line 4, characters 2-24.
       But the kind of the first must be a subkind of
           immediate box mod external_
         because of the definition of t at line 2, characters 2-38.
|}]
[%%expect.type {|
|}]

(**** Mod bounds beneath a box ****)

module M : sig
  type t : value box mod portable
end = struct
  type t : (value mod portable) box
end
[%%expect.type {|
|}]

module M : sig
  type t : (value mod portable) box
end = struct
  type t : value box mod portable
end
[%%expect.type {|
|}]

module M : sig
  type t : bits64 box mod many forkable stateless unyielding
end = struct
  type t : (bits64 mod everything) box
end
[%%expect.type {|
|}]

module M : sig
  type t : (bits64 mod everything) box
end = struct
  type t : bits64 box mod many forkable stateless unyielding
end
[%%expect.type {|
|}]

(**** Values of box kinds cross accordingly ****)

type t : immediate box
let cross (x : t @ nonportable) : _ @ portable = x
[%%expect.type {|
|}]

type u : value box
let no_cross (x : u @ nonportable) : _ @ portable = x
[%%expect.error {|
Line 1, characters 52-53:
1 | let no_cross (x : u @ nonportable) : _ @ portable = x
                                                        ^
Error: This value is "nonportable" but is expected to be "portable".
|}]
[%%expect.type {|
|}]

(**** With-bounds beneath a [box] ****)

type 'a t : (immutable_data with 'a) box
[%%expect.error {|
Line 1, characters 0-40:
1 | type 'a t : (immutable_data with 'a) box
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Illegal shadowing of included type "t/2" by "t/1".
Line 1, characters 0-22:
1 | type t : immediate box
    ^^^^^^^^^^^^^^^^^^^^^^
  Type "t/2" came from this include.
Line 1, characters 4-9:
1 | let cross (x : t @ nonportable) : _ @ portable = x
        ^^^^^
  The value "cross" has no valid type if "t/2" is shadowed.
|}]
[%%expect.type {|
|}]
