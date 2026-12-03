(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-misc/error_explanations.ml, an expect test. *)

(* Explanations at the end of type errors. *)

(* An optional argument is not a labelled one... *)
let f (g : ?x:int -> unit -> unit) = (g : x:int -> unit -> unit)
[%%expect.error {|
File "_", line 1, characters 38-39:
Error: The value g has type ?x:int -> unit -> unit
       but an expression was expected of type x:int -> unit -> unit
       The label ?x was expected to not be optional
|}]


(* ...and vice versa. *)
let f (g : x:int -> unit -> unit) = (g : ?x:int -> unit -> unit)
[%%expect.error {|
File "_", line 1, characters 37-38:
Error: The value g has type x:int -> unit -> unit
       but an expression was expected of type ?x:int -> unit -> unit
       The label x was expected to be optional
|}]


(* A type constraint on a parameter: the method types differ. *)
type 'a t = 'a constraint 'a = < m : int >
[%%expect.type {|
type 'a t = 'a constraint 'a = < m : int >
|}]
type u = < m : string > t
[%%expect.error {|
File "_", line 1, characters 9-23:
Error: This type < m : string > should be an instance of type < m : int >
       The method m has type string, but the expected method type was int
|}]


(* Kinds of [(type : k)] types differ. *)
module M : sig
  type t = (type : value)
end = struct
  type t = (type : float64)
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = (type : float64) end
       is not included in
         sig type t = (type : value) end
       Type declarations do not match:
         type t = (type : float64)
       is not included in
         type t = (type : value)
       The type (type : float64) is not equal to the type (type : value)
       because their kinds are different.
       The kind of the first is float64
         because of the annotation on the type at file "<phrase_4>", line 3, characters 11-27.
       The kind of the second is value
         because of the annotation on the type at file "<phrase_4>", line 1, characters 11-25.
       File "<phrase_4>", line 1, characters 2-25: Expected declaration
       File "<phrase_4>", line 3, characters 2-27: Actual declaration
|}]


(* A qualified label of another type than the expected one. When the
   expected type is an abbreviation, the error shows its expansion. *)
(* CR-someday: the expansion of [u] should be printed as ["u" = "t"]:
   [Errortrace_report.trees_of_type_path_expansion] prints the abbreviation
   twice instead of its expansion. *)
type t = { a : int }
[%%expect.type {|
type t = { a : int; }
|}]
type u = t
[%%expect.type {|
type u = t
|}]
module N = struct type v = { b : int } end
[%%expect.type {|
module N : sig type v = { b : int; } end
|}]
let f (x : u) = x.N.b
[%%expect.error {|
File "_", line 1, characters 18-21:
Error: The field N.b belongs to the record type N.v
       but a field was expected belonging to the record type u = u
|}]

