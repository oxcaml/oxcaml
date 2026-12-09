(* TEST
 oxpect;
*)

module M : sig
  val x : bool * int
end = struct
  let x = false , "not an int"
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig val x : bool * string end
       is not included in
         sig val x : bool * int end
       Values do not match:
         val x : bool * string
       is not included in
         val x : bool * int
       The type bool * string is not compatible with the type bool * int
       Type string is not compatible with type int
       File "<phrase_0>", line 1, characters 2-20: Expected declaration
       File "<phrase_0>", line 3, characters 6-7: Actual declaration
|}]
[%%expect.type {|
|}]

module T : sig
  val f : int -> (float * string option) list
end = struct
  let f x = x + List.length [0.0, Some true]
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig val f : int -> int end
       is not included in
         sig val f : int -> (float * string option) list end
       Values do not match:
         val f : int -> int
       is not included in
         val f : int -> (float * string option) list
       The type int -> int is not compatible with the type
         int -> (float * string option) list
       Type int is not compatible with type (float * string option) list
       File "<phrase_1>", line 1, characters 2-45: Expected declaration
       File "<phrase_1>", line 3, characters 6-7: Actual declaration
|}]
[%%expect.type {|
|}]

(* Alpha-equivalence *)
module T : sig
  val f : ('a list * 'b list -> int)
end = struct
  let f : ('c list * 'd option  -> int) = assert false
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig val f : ('c : any) ('d : any). 'c list * 'd option -> int end
       is not included in
         sig val f : 'a list * 'b list -> int end
       Values do not match:
         val f : ('c : any) ('d : any). 'c list * 'd option -> int
       is not included in
         val f : 'a list * 'b list -> int
       The type 'a list * 'b option -> int is not compatible with the type
         'a list * 'c list -> int
       Type 'b option is not compatible with type 'c list
       File "<phrase_2>", line 1, characters 2-36: Expected declaration
       File "<phrase_2>", line 3, characters 6-7: Actual declaration
|}]
[%%expect.type {|
|}]

module T : sig
  type t = int * float
end = struct
  type t = bool * float
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = bool * float end
       is not included in
         sig type t = int * float end
       Type declarations do not match:
         type t = bool * float
       is not included in
         type t = int * float
       The type bool * float is not equal to the type int * float
       Type bool is not equal to type int
       File "<phrase_3>", line 1, characters 2-22: Expected declaration
       File "<phrase_3>", line 3, characters 2-23: Actual declaration
|}]
[%%expect.type {|
|}]
