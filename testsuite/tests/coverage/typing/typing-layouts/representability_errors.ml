(* TEST
 flags += " -w -53";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-layouts/representability_errors.ml, an expect test. *)

(* Values whose representation must be known: arguments and results of
   applications, record functional updates, defaults of optional arguments
   and recursive definitions. *)

type t_any : any
[%%expect.type {|
type t_any : any
|}]


(* Applying a value whose type cannot be a function. *)
let f (g : ('a : float64)) = g 1
[%%expect.error {|
File "_", line 1, characters 29-32:
Error: This function application uses an expression with type 'a
       as a function, but that type has kind float64, which cannot
       be the kind of a function.
       (Functions always have kind value non_float mod aliased immutable.)
|}]


let f (g : int -> ('a : float64)) = g 1 2
[%%expect.error {|
File "_", line 1, characters 36-41:
Error: This function application uses an expression with type 'a
       as a function, but that type has kind float64, which cannot
       be the kind of a function.
       (Functions always have kind value non_float mod aliased immutable.)
       Hint: Perhaps you have over-applied the function or used an incorrect label.
|}]


(* Omitting a parameter builds a function returning the result. *)
let f (g : x:int -> int -> t_any) = g 1
[%%expect.error {|
File "_", line 1, characters 36-39:
Error: Function arguments and returns must be representable.
       The layout of t_any is any
         because of the definition of t_any at file "<phrase_0>", line 1, characters 0-16.
       But the layout of t_any must be representable
         because we must know concretely how to return a function result.
|}]


(* A passed optional argument is wrapped in [Some]. *)
let f (g : ?x:t_any -> unit -> unit) = g ~x:(assert false) ()
[%%expect.error {|
File "_", line 1, characters 44-58:
Error: Function arguments and returns must be representable.
       The layout of t_any is any
         because of the definition of t_any at file "<phrase_0>", line 1, characters 0-16.
       But the layout of t_any must be representable
         because we must know concretely how to pass a function argument.
|}]


(* The record of a functional update. *)
type ('a : any) u = { u : 'a } [@@unboxed]
[%%expect.type {|
type ('a : any) u = { u : 'a; } [@@unboxed]
|}]
let g () = { (assert false : t_any u) with u = assert false }
[%%expect.error {|
File "_", line 1, characters 11-61:
Error: Record expressions must be representable.
       The layout of 'a u is any
         because of the definition of u at file "<phrase_5>", line 1, characters 0-42.
       But the layout of 'a u must be representable
         because it's the record type used in a functional update.
|}]


(* The default of an optional argument. *)
let f : ?x:t_any -> unit -> unit = fun ?(x = assert false) () -> ()
[%%expect.error {|
File "_", line 1, characters 41-42:
Error: Optional arguments with defaults must be representable.
       The layout of t_any is any
         because of the definition of t_any at file "<phrase_0>", line 1, characters 0-16.
       But the layout of t_any must be representable
         because it's the type of an optional argument default.
|}]


(* Recursive definitions. *)
let rec x : float# = #1.0
[%%expect.error {|
File "_", line 1, characters 8-9:
Error: Variables bound in a "let rec" must have layout value.
       The layout of float# is float64
         because it is the unboxed version of the primitive type float.
       But the layout of float# must be a value layout
         because it's the type of the recursive variable x.
|}]


let rec x : ('a : float64) = x
[%%expect.error {|
File "_", line 1, characters 8-9:
Error: Variables bound in a "let rec" must have layout value.
       The layout of 'a is float64
         because of the annotation on the type variable 'a.
       But the layout of 'a must be a value layout
         because it's the type of the recursive variable x.
|}]

