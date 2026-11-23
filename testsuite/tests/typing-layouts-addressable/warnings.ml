(* TEST
 expect;
*)

(**** Applying [addressable] to an already-addressable kind is redundant ****)

type t : value addressable
[%%expect{|
Line 1, characters 15-26:
1 | type t : value addressable
                   ^^^^^^^^^^^
Warning 183 [redundant-kind-modifier]: This kind modifier, or a stronger one,
  is already implied by the kind "value".

type t
|}]

type t : bits64 addressable
[%%expect{|
Line 1, characters 16-27:
1 | type t : bits64 addressable
                    ^^^^^^^^^^^
Warning 183 [redundant-kind-modifier]: This kind modifier, or a stronger one,
  is already implied by the kind "bits64".

type t : bits64
|}]

type t : (bits64 & word) addressable
[%%expect{|
Line 1, characters 25-36:
1 | type t : (bits64 & word) addressable
                             ^^^^^^^^^^^
Warning 183 [redundant-kind-modifier]: This kind modifier, or a stronger one,
  is already implied by the kind "bits64 & word".

type t : bits64 & word
|}]

type t : bits8 addressable addressable
[%%expect{|
Line 1, characters 27-38:
1 | type t : bits8 addressable addressable
                               ^^^^^^^^^^^
Warning 183 [redundant-kind-modifier]: This kind modifier, or a stronger one,
  is already implied by the kind "bits8 addressable".

type t : bits8 addressable
|}]

type t : (bits8 addressable & bits16 addressable) addressable
[%%expect{|
Line 1, characters 50-61:
1 | type t : (bits8 addressable & bits16 addressable) addressable
                                                      ^^^^^^^^^^^
Warning 183 [redundant-kind-modifier]: This kind modifier, or a stronger one,
  is already implied by the kind "bits8 addressable & bits16 addressable".

type t : bits8 & bits16
|}]

type t : (any mod portable) addressable addressable
[%%expect{|
Line 1, characters 40-51:
1 | type t : (any mod portable) addressable addressable
                                            ^^^^^^^^^^^
Warning 183 [redundant-kind-modifier]: This kind modifier, or a stronger one,
  is already implied by the kind "(any mod portable) addressable".

type t : any addressable mod portable
|}]

type t : (bits8 & bits16) addressable mod portable
[%%expect{|
Line 1, characters 26-37:
1 | type t : (bits8 & bits16) addressable mod portable
                              ^^^^^^^^^^^
Warning 183 [redundant-kind-modifier]: This kind modifier, or a stronger one,
  is already implied by the kind "bits8 & bits16".

type t : bits8 mod portable & bits16 mod portable
|}]

(**** Equalities: [k addressable = k] for addressable [k] ****)

module M : sig
  type t : bits64 addressable
end = struct
  type t : bits64
end
[%%expect{|
Line 2, characters 18-29:
2 |   type t : bits64 addressable
                      ^^^^^^^^^^^
Warning 183 [redundant-kind-modifier]: This kind modifier, or a stronger one,
  is already implied by the kind "bits64".

module M : sig type t : bits64 end
|}]

module M : sig
  type t : bits64
end = struct
  type t : bits64 addressable
end
[%%expect{|
Line 4, characters 18-29:
4 |   type t : bits64 addressable
                      ^^^^^^^^^^^
Warning 183 [redundant-kind-modifier]: This kind modifier, or a stronger one,
  is already implied by the kind "bits64".

module M : sig type t : bits64 end
|}]

module M : sig
  type t : value addressable
end = struct
  type t = string
end
[%%expect{|
Line 2, characters 17-28:
2 |   type t : value addressable
                     ^^^^^^^^^^^
Warning 183 [redundant-kind-modifier]: This kind modifier, or a stronger one,
  is already implied by the kind "value".

module M : sig type t end
|}]

module M : sig
  type t : word addressable
end = struct
  type t : word
end
[%%expect{|
Line 2, characters 16-27:
2 |   type t : word addressable
                    ^^^^^^^^^^^
Warning 183 [redundant-kind-modifier]: This kind modifier, or a stronger one,
  is already implied by the kind "word".

module M : sig type t : word end
|}]

module M : sig
  type t : vec128 addressable
end = struct
  type t : vec128
end
[%%expect{|
Line 2, characters 18-29:
2 |   type t : vec128 addressable
                      ^^^^^^^^^^^
Warning 183 [redundant-kind-modifier]: This kind modifier, or a stronger one,
  is already implied by the kind "vec128".

module M : sig type t : vec128 end
|}]

module M : sig
  type t : (bits64 & word) addressable
end = struct
  type t : bits64 & word
end
[%%expect{|
Line 2, characters 27-38:
2 |   type t : (bits64 & word) addressable
                               ^^^^^^^^^^^
Warning 183 [redundant-kind-modifier]: This kind modifier, or a stronger one,
  is already implied by the kind "bits64 & word".

module M : sig type t : bits64 & word end
|}]

(* A product is addressable: [&] makes its components addressable *)
module M : sig
  type t : (bits8 addressable & bits16 addressable) addressable
end = struct
  type t : bits8 addressable & bits16 addressable
end
[%%expect{|
Line 2, characters 52-63:
2 |   type t : (bits8 addressable & bits16 addressable) addressable
                                                        ^^^^^^^^^^^
Warning 183 [redundant-kind-modifier]: This kind modifier, or a stronger one,
  is already implied by the kind "bits8 addressable & bits16 addressable".

module M : sig type t : bits8 & bits16 end
|}]

module M : sig
  type t : bits8 addressable & bits16 addressable
end = struct
  type t : (bits8 addressable & bits16 addressable) addressable
end
[%%expect{|
Line 4, characters 52-63:
4 |   type t : (bits8 addressable & bits16 addressable) addressable
                                                        ^^^^^^^^^^^
Warning 183 [redundant-kind-modifier]: This kind modifier, or a stronger one,
  is already implied by the kind "bits8 addressable & bits16 addressable".

module M : sig type t : bits8 & bits16 end
|}]

(* ... also with a mix of intrinsically and made addressable components *)
module M : sig
  type t : (bits8 addressable & word) addressable
end = struct
  type t : bits8 addressable & word
end
[%%expect{|
Line 2, characters 38-49:
2 |   type t : (bits8 addressable & word) addressable
                                          ^^^^^^^^^^^
Warning 183 [redundant-kind-modifier]: This kind modifier, or a stronger one,
  is already implied by the kind "bits8 addressable & word".

module M : sig type t : bits8 & word end
|}]

(**** Interaction with scannable axes ****)

type t : value non_pointer addressable
[%%expect{|
Line 1, characters 27-38:
1 | type t : value non_pointer addressable
                               ^^^^^^^^^^^
Warning 183 [redundant-kind-modifier]: This kind modifier, or a stronger one,
  is already implied by the kind "value non_pointer".

type t : value non_pointer
|}]

(* The scannable-axis operator is ignored on a non-scannable kind, but
   [addressable] is not ignored *)
type t : bits8 addressable non_null
[%%expect{|
Line 1, characters 27-35:
1 | type t : bits8 addressable non_null
                               ^^^^^^^^
Warning 184 [ignored-kind-modifier]: The kind modifier "non_null" has no effect on the kind "bits8".

type t : bits8 addressable
|}]

type t : bits8 non_null addressable
[%%expect{|
Line 1, characters 15-23:
1 | type t : bits8 non_null addressable
                   ^^^^^^^^
Warning 184 [ignored-kind-modifier]: The kind modifier "non_null" has no effect on the kind "bits8".

type t : bits8 addressable
|}]

(**** Abstract kinds ****)

kind_ k
[%%expect{|
kind_ k
|}]

(* The operator is idempotent, so a second application is redundant *)
type t2 : k addressable addressable
[%%expect{|
Line 1, characters 24-35:
1 | type t2 : k addressable addressable
                            ^^^^^^^^^^^
Warning 183 [redundant-kind-modifier]: This kind modifier, or a stronger one,
  is already implied by the kind "k addressable".

type t2 : k addressable
|}]

kind_ ka = value addressable
[%%expect{|
Line 1, characters 17-28:
1 | kind_ ka = value addressable
                     ^^^^^^^^^^^
Warning 183 [redundant-kind-modifier]: This kind modifier, or a stronger one,
  is already implied by the kind "value".

kind_ ka = value
|}]

type t : ka
[%%expect{|
type t
|}]
