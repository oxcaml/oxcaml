(* TEST
 flags = "-no-ikinds";
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

module A1 : sig type t : value end = struct
  type t : value_or_null
end

[%%expect.error {|
Lines 1-3, characters 37-3:
1 | .....................................struct
2 |   type t : value_or_null
3 | end
Error: Signature mismatch:
       Modules do not match:
         sig type t : value_or_null end
       is not included in
         sig type t end
       Type declarations do not match:
         type t : value_or_null
       is not included in
         type t
       The layout of the first is value_or_null
         because of the definition of t at line 2, characters 2-24.
       But the layout of the first must be a sublayout of value
         because of the definition of t at line 1, characters 16-30.
|}]
[%%expect.type {|
|}]

module A2 : sig type t : any mod separable end = struct
  type t : any
end

[%%expect.error {|
Lines 1-3, characters 49-3:
1 | .................................................struct
2 |   type t : any
3 | end
Error: Signature mismatch:
       Modules do not match:
         sig type t : any end
       is not included in
         sig type t : any separable end
       Type declarations do not match:
         type t : any
       is not included in
         type t : any separable
       The layout of the first is any
         because of the definition of t at line 2, characters 2-14.
       But the layout of the first must be a sublayout of any separable
         because of the definition of t at line 1, characters 16-42.
|}]
[%%expect.type {|
|}]

(* value_or_null is not a sublayout of value (module inclusion) *)
module M1 (X : sig type t : value_or_null end) : sig type t : value end = X

[%%expect.error {|
Line 1, characters 74-75:
1 | module M1 (X : sig type t : value_or_null end) : sig type t : value end = X
                                                                              ^
Error: Signature mismatch:
       Modules do not match:
         sig type t = X.t end
       is not included in
         sig type t end
       Type declarations do not match: type t = X.t is not included in type t
       The layout of the first is value_or_null
         because of the definition of t at line 1, characters 19-41.
       But the layout of the first must be a sublayout of value
         because of the definition of t at line 1, characters 53-67.
|}]
[%%expect.type {|
|}]

(* any is not a sublayout of any mod separable (module inclusion) *)
module M2 (X : sig type t : any end) : sig type t : any mod separable end = X

[%%expect.error {|
Line 1, characters 76-77:
1 | module M2 (X : sig type t : any end) : sig type t : any mod separable end = X
                                                                                ^
Error: Signature mismatch:
       Modules do not match:
         sig type t = X.t end
       is not included in
         sig type t : any separable end
       Type declarations do not match:
         type t = X.t
       is not included in
         type t : any separable
       The layout of the first is any
         because of the definition of t at line 1, characters 19-31.
       But the layout of the first must be a sublayout of any separable
         because of the definition of t at line 1, characters 43-69.
|}]
[%%expect.type {|
|}]

(* value is not a subkind of value mod portable (module inclusion) *)
module M3 (X : sig type t : value end) : sig type t : value mod portable end = X
[%%expect.error {|
Line 1, characters 79-80:
1 | module M3 (X : sig type t : value end) : sig type t : value mod portable end = X
                                                                                   ^
Error: Signature mismatch:
       Modules do not match:
         sig type t = X.t end
       is not included in
         sig type t : value mod portable end
       Type declarations do not match:
         type t = X.t
       is not included in
         type t : value mod portable
       The kind of the first is value
         because of the definition of t at line 1, characters 19-33.
       But the kind of the first must be a subkind of value mod portable
         because of the definition of t at line 1, characters 45-72.
|}]
[%%expect.type {|
|}]
