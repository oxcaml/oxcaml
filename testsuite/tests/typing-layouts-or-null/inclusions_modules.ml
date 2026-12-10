(* TEST
 flags = "-no-ikinds";
 oxpect;
*)

module A1 : sig type t : value end = struct
  type t : value_or_null
end

[%%expect.error {|
File "_", lines 1-2, characters 37-3:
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
         because of the definition of t at file "<phrase_0>", line 1, characters 2-24.
       But the layout of the first must be a sublayout of value
         because of the definition of t at file "<phrase_0>", line 1, characters 16-30.
       File "<phrase_0>", line 1, characters 16-30: Expected declaration
       File "<phrase_0>", line 1, characters 2-24: Actual declaration
|}]
[%%expect.type {|
|}]

module A2 : sig type t : any mod separable end = struct
  type t : any
end

[%%expect.error {|
File "_", lines 1-2, characters 49-3:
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
         because of the definition of t at file "<phrase_1>", line 1, characters 2-14.
       But the layout of the first must be a sublayout of any separable
         because of the definition of t at file "<phrase_1>", line 1, characters 16-42.
       File "<phrase_1>", line 1, characters 16-42: Expected declaration
       File "<phrase_1>", line 1, characters 2-14: Actual declaration
|}]
[%%expect.type {|
|}]

(* value_or_null is not a sublayout of value (module inclusion) *)
module M1 (X : sig type t : value_or_null end) : sig type t : value end = X

[%%expect.error {|
File "_", line 1, characters 74-75:
Error: Signature mismatch:
       Modules do not match:
         sig type t = X.t end
       is not included in
         sig type t end
       Type declarations do not match: type t = X.t is not included in type t
       The layout of the first is value_or_null
         because of the definition of t at file "<phrase_2>", line 1, characters 19-41.
       But the layout of the first must be a sublayout of value
         because of the definition of t at file "<phrase_2>", line 1, characters 53-67.
       File "<phrase_2>", line 1, characters 53-67: Expected declaration
       File "<phrase_2>", line 1, characters 19-41: Actual declaration
|}]
[%%expect.type {|
|}]

(* any is not a sublayout of any mod separable (module inclusion) *)
module M2 (X : sig type t : any end) : sig type t : any mod separable end = X

[%%expect.error {|
File "_", line 1, characters 76-77:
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
         because of the definition of t at file "<phrase_3>", line 1, characters 19-31.
       But the layout of the first must be a sublayout of any separable
         because of the definition of t at file "<phrase_3>", line 1, characters 43-69.
       File "<phrase_3>", line 1, characters 43-69: Expected declaration
       File "<phrase_3>", line 1, characters 19-31: Actual declaration
|}]
[%%expect.type {|
|}]

(* value is not a subkind of value mod portable (module inclusion) *)
module M3 (X : sig type t : value end) : sig type t : value mod portable end = X
[%%expect.error {|
File "_", line 1, characters 79-80:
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
         because of the definition of t at file "<phrase_4>", line 1, characters 19-33.
       But the kind of the first must be a subkind of value mod portable
         because of the definition of t at file "<phrase_4>", line 1, characters 45-72.
       File "<phrase_4>", line 1, characters 45-72: Expected declaration
       File "<phrase_4>", line 1, characters 19-33: Actual declaration
|}]
[%%expect.type {|
|}]
