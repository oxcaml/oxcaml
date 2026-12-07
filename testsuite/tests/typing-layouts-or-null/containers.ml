(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

(* Array type arguments are [any mod separable]: *)
type t_any : any

type should_fail = t_any array

[%%expect.error {|
Line 3, characters 19-24:
3 | type should_fail = t_any array
                       ^^^^^
Error: This type "t_any" should be an instance of type "('a : any separable)"
       The layout of t_any is any
         because of the definition of t_any at line 1, characters 0-16.
       But the layout of t_any must be a sublayout of any separable
         because it's the type argument to the array type.
|}]
[%%expect.type {|
type t_any : any
|}]

type t_value_or_null : value_or_null

type should_fail = t_value_or_null array

[%%expect.error {|
Line 3, characters 19-34:
3 | type should_fail = t_value_or_null array
                       ^^^^^^^^^^^^^^^
Error: This type "t_value_or_null" should be an instance of type
         "('a : any separable)"
       The layout of t_value_or_null is value_or_null
         because of the definition of t_value_or_null at line 1, characters 0-36.
       But the layout of t_value_or_null must be a sublayout of any separable
         because it's the type argument to the array type.
|}]
[%%expect.type {|
type t_value_or_null : value_or_null
|}]

type t_any_mod_separable : any mod separable

type should_work = t_any_mod_separable array

[%%expect.type {|
type t_any_mod_separable : any separable
type should_work = t_any_mod_separable array
|}]

type t_value : value

type should_work = t_value array

[%%expect.type {|
type t_value
type should_work = t_value array
|}]

(* Concrete types with [or_null] *)

type should_work = int or_null array

[%%expect.type {|
type should_work = int or_null array
|}]

type should_work = string or_null array

[%%expect.type {|
type should_work = string or_null array
|}]

type should_fail = float or_null array

[%%expect.error {|
Line 1, characters 19-32:
1 | type should_fail = float or_null array
                       ^^^^^^^^^^^^^
Error: This type "float or_null" should be an instance of type
         "('a : any separable)"
       The layout of float or_null is value_or_null
         because it is the primitive type or_null.
       But the layout of float or_null must be a sublayout of any separable
         because it's the type argument to the array type.
|}]
[%%expect.type {|
|}]

(* Test constructing arrays with [or_null] elements *)

let should_fail = [| Null; This 3.4 |]

[%%expect.error {|
Line 1, characters 32-35:
1 | let should_fail = [| Null; This 3.4 |]
                                    ^^^
Error: The constant "3.4" has type "float" but an expression was expected of type
         "('a : value non_float)"
       The layout of float is value
         because it is the primitive type float.
       But the layout of float must be a sublayout of value non_float
         because it's the type of an array element.
       Note: The kinds mutable_data, immutable_data, and sync_data have
       the layout value non_float.
|}]
[%%expect.type {|
|}]

type t_any : any

type should_fail = t_any iarray

[%%expect.error {|
Line 3, characters 19-24:
3 | type should_fail = t_any iarray
                       ^^^^^
Error: This type "t_any" should be an instance of type "('a : any separable)"
       The layout of t_any is any
         because of the definition of t_any at line 1, characters 0-16.
       But the layout of t_any must be a sublayout of any separable
         because it's the type argument to the array type.
|}]
[%%expect.type {|
type t_any : any
|}]

type t_value_or_null : value_or_null

type should_fail = t_value_or_null iarray

[%%expect.error {|
Line 3, characters 19-34:
3 | type should_fail = t_value_or_null iarray
                       ^^^^^^^^^^^^^^^
Error: This type "t_value_or_null" should be an instance of type
         "('a : any separable)"
       The layout of t_value_or_null is value_or_null
         because of the definition of t_value_or_null at line 1, characters 0-36.
       But the layout of t_value_or_null must be a sublayout of any separable
         because it's the type argument to the array type.
|}]
[%%expect.type {|
type t_value_or_null : value_or_null
|}]

type t_any_mod_separable : any mod separable

type should_work = t_any_mod_separable iarray

[%%expect.type {|
type t_any_mod_separable : any separable
type should_work = t_any_mod_separable iarray
|}]

type t_value : value

type should_work = t_value iarray

[%%expect.type {|
type t_value
type should_work = t_value iarray
|}]

(* Concrete types with [or_null] for [iarray]s *)

type should_work = int or_null iarray

[%%expect.type {|
type should_work = int or_null iarray
|}]

type should_work = string or_null iarray

[%%expect.type {|
type should_work = string or_null iarray
|}]

type should_fail = float or_null iarray

[%%expect.error {|
Line 1, characters 19-32:
1 | type should_fail = float or_null iarray
                       ^^^^^^^^^^^^^
Error: This type "float or_null" should be an instance of type
         "('a : any separable)"
       The layout of float or_null is value_or_null
         because it is the primitive type or_null.
       But the layout of float or_null must be a sublayout of any separable
         because it's the type argument to the array type.
|}]
[%%expect.type {|
|}]

(* Test constructing iarray with or_null elements *)
let should_fail_iarray = [: Null; This 3.4 :]

[%%expect.error {|
Line 1, characters 39-42:
1 | let should_fail_iarray = [: Null; This 3.4 :]
                                           ^^^
Error: The constant "3.4" has type "float" but an expression was expected of type
         "('a : value non_float)"
       The layout of float is value
         because it is the primitive type float.
       But the layout of float must be a sublayout of value non_float
         because it's the type of an array element.
       Note: The kinds mutable_data, immutable_data, and sync_data have
       the layout value non_float.
|}]
[%%expect.type {|
|}]

(* List type arguments are [any]: *)
type t_any : any

type should_work = t_any list

[%%expect.type {|
type t_any : any
type should_work = t_any list
|}]

type t_value_or_null : value_or_null

type should_work = t_value_or_null list

[%%expect.type {|
type t_value_or_null : value_or_null
type should_work = t_value_or_null list
|}]

type t_any_mod_separable : any mod separable

type should_work = t_any_mod_separable list

[%%expect.type {|
type t_any_mod_separable : any separable
type should_work = t_any_mod_separable list
|}]

type t_value : value

type should_work = t_value list

[%%expect.type {|
type t_value
type should_work = t_value list
|}]

let should_work_list = [ Null; This 3.4 ]

[%%expect.type {|
val should_work_list : float or_null list
|}]

let should_work_list_of_list = [ [This 1; Null]; []; [This 2; This 3] ]

[%%expect.type {|
val should_work_list_of_list : int or_null list list
|}]

(* Option type arguments are [any]: *)

type t_any : any

type should_work = t_any option

[%%expect.type {|
type t_any : any
type should_work = t_any option
|}]

type t_value_or_null : value_or_null

type should_work = t_value_or_null option

[%%expect.type {|
type t_value_or_null : value_or_null
type should_work = t_value_or_null option
|}]

type t_any_mod_separable : any mod separable

type should_work = t_any_mod_separable option

[%%expect.type {|
type t_any_mod_separable : any separable
type should_work = t_any_mod_separable option
|}]

type t_value : value

type should_work = t_value option

[%%expect.type {|
type t_value
type should_work = t_value option
|}]

let should_work_option1 = Some (This 3.4)
let should_work_option2 = Some Null
let should_work_option3 = None

[%%expect.type {|
val should_work_option1 : float or_null option
val should_work_option2 : ('a : value_maybe_separable). 'a or_null option
val should_work_option3 : ('a : any). 'a option
|}]

let should_work_list_option = [ Some (This 3.4); None; Some Null ]

[%%expect.type {|
val should_work_list_option : float or_null option list
|}]
