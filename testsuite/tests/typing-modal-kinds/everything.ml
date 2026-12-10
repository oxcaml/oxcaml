(* TEST
   oxpect;
*)

(* The kinds [value] and [float64] don't mode cross, but the kinds [value mod
   everything] and [float64 mod everything] cross everything (ignoring
   nullability and separability) *)
type t_value : value
type t_value_mod_e : value mod everything
type t_float64 : float64
type t_float64_mod_e : float64 mod everything
[%%expect.type {|
type t_float64_mod_e : float64 mod everything
|}]

(*** locality ***)
type bad : value mod global = t_value
[%%expect.error {|
File "_", line 1, characters 0-37:
Error: The kind of type t_value is value
         because of the definition of t_value at file "<phrase_0>", line 1, characters 0-20.
       But the kind of type t_value must be a subkind of value mod global
         because of the definition of bad at file "<phrase_4>", line 1, characters 0-37.
|}]
[%%expect.type {|
|}]

type good : value mod global = t_value_mod_e
[%%expect.type {|
type good = t_value_mod_e
|}]

type bad : float64 mod global = t_float64
[%%expect.error {|
File "_", line 1, characters 0-41:
Error: The kind of type t_float64 is float64
         because of the definition of t_float64 at file "<phrase_2>", line 1, characters 0-24.
       But the kind of type t_float64 must be a subkind of float64 mod global
         because of the definition of bad at file "<phrase_6>", line 1, characters 0-41.
|}]
[%%expect.type {|
|}]

type good : float64 mod global = t_float64_mod_e
[%%expect.type {|
type good = t_float64_mod_e
|}]

(*** linearity ***)
type bad : value mod many = t_value
[%%expect.error {|
File "_", line 1, characters 0-35:
Error: The kind of type t_value is value
         because of the definition of t_value at file "<phrase_0>", line 1, characters 0-20.
       But the kind of type t_value must be a subkind of value mod many
         because of the definition of bad at file "<phrase_8>", line 1, characters 0-35.
|}]
[%%expect.type {|
|}]

type good : value mod many = t_value_mod_e
[%%expect.type {|
type good = t_value_mod_e
|}]

type bad : float64 mod many = t_float64
[%%expect.error {|
File "_", line 1, characters 0-39:
Error: The kind of type t_float64 is float64
         because of the definition of t_float64 at file "<phrase_2>", line 1, characters 0-24.
       But the kind of type t_float64 must be a subkind of float64 mod many
         because of the definition of bad at file "<phrase_10>", line 1, characters 0-39.
|}]
[%%expect.type {|
|}]

type good : float64 mod many = t_float64_mod_e
[%%expect.type {|
type good = t_float64_mod_e
|}]

(*** uniqueness ***)
type bad : value mod aliased = t_value
[%%expect.error {|
File "_", line 1, characters 0-38:
Error: The kind of type t_value is value
         because of the definition of t_value at file "<phrase_0>", line 1, characters 0-20.
       But the kind of type t_value must be a subkind of value mod aliased
         because of the definition of bad at file "<phrase_12>", line 1, characters 0-38.
|}]
[%%expect.type {|
|}]

type good : value mod aliased = t_value_mod_e
[%%expect.type {|
type good = t_value_mod_e
|}]

type bad : float64 mod aliased = t_float64
[%%expect.error {|
File "_", line 1, characters 0-42:
Error: The kind of type t_float64 is float64
         because of the definition of t_float64 at file "<phrase_2>", line 1, characters 0-24.
       But the kind of type t_float64 must be a subkind of 
           float64 mod aliased
         because of the definition of bad at file "<phrase_14>", line 1, characters 0-42.
|}]
[%%expect.type {|
|}]

type good : float64 mod aliased = t_float64_mod_e
[%%expect.type {|
type good = t_float64_mod_e
|}]

(*** portability ***)
type bad : value mod portable = t_value
[%%expect.error {|
File "_", line 1, characters 0-39:
Error: The kind of type t_value is value
         because of the definition of t_value at file "<phrase_0>", line 1, characters 0-20.
       But the kind of type t_value must be a subkind of value mod portable
         because of the definition of bad at file "<phrase_16>", line 1, characters 0-39.
|}]
[%%expect.type {|
|}]

type good : value mod portable = t_value_mod_e
[%%expect.type {|
type good = t_value_mod_e
|}]

type bad : float64 mod portable = t_float64
[%%expect.error {|
File "_", line 1, characters 0-43:
Error: The kind of type t_float64 is float64
         because of the definition of t_float64 at file "<phrase_2>", line 1, characters 0-24.
       But the kind of type t_float64 must be a subkind of 
           float64 mod portable
         because of the definition of bad at file "<phrase_18>", line 1, characters 0-43.
|}]
[%%expect.type {|
|}]

type good : float64 mod portable = t_float64_mod_e
[%%expect.type {|
type good = t_float64_mod_e
|}]

(*** contention ***)
type bad : value mod contended = t_value
[%%expect.error {|
File "_", line 1, characters 0-40:
Error: The kind of type t_value is value
         because of the definition of t_value at file "<phrase_0>", line 1, characters 0-20.
       But the kind of type t_value must be a subkind of value mod contended
         because of the definition of bad at file "<phrase_20>", line 1, characters 0-40.
|}]
[%%expect.type {|
|}]

type good : value mod contended = t_value_mod_e
[%%expect.type {|
type good = t_value_mod_e
|}]

type bad : float64 mod contended = t_float64
[%%expect.error {|
File "_", line 1, characters 0-44:
Error: The kind of type t_float64 is float64
         because of the definition of t_float64 at file "<phrase_2>", line 1, characters 0-24.
       But the kind of type t_float64 must be a subkind of 
           float64 mod contended
         because of the definition of bad at file "<phrase_22>", line 1, characters 0-44.
|}]
[%%expect.type {|
|}]

type good : float64 mod contended = t_float64_mod_e
[%%expect.type {|
type good = t_float64_mod_e
|}]

(*** yielding ***)
type bad : value mod unyielding = t_value
[%%expect.error {|
File "_", line 1, characters 0-41:
Error: The kind of type t_value is value
         because of the definition of t_value at file "<phrase_0>", line 1, characters 0-20.
       But the kind of type t_value must be a subkind of value mod unyielding
         because of the definition of bad at file "<phrase_24>", line 1, characters 0-41.
|}]
[%%expect.type {|
|}]

type good : value mod unyielding = t_value_mod_e
[%%expect.type {|
type good = t_value_mod_e
|}]

type bad : float64 mod unyielding = t_float64
[%%expect.error {|
File "_", line 1, characters 0-45:
Error: The kind of type t_float64 is float64
         because of the definition of t_float64 at file "<phrase_2>", line 1, characters 0-24.
       But the kind of type t_float64 must be a subkind of 
           float64 mod unyielding
         because of the definition of bad at file "<phrase_26>", line 1, characters 0-45.
|}]
[%%expect.type {|
|}]

type good : float64 mod unyielding = t_float64_mod_e
[%%expect.type {|
type good = t_float64_mod_e
|}]

(*** external ***)
type bad : value mod external_ = t_value
[%%expect.error {|
File "_", line 1, characters 0-40:
Error: The kind of type t_value is value
         because of the definition of t_value at file "<phrase_0>", line 1, characters 0-20.
       But the kind of type t_value must be a subkind of value mod external_
         because of the definition of bad at file "<phrase_28>", line 1, characters 0-40.
|}]
[%%expect.type {|
|}]

type good : value mod external_ = t_value_mod_e
[%%expect.type {|
type good = t_value_mod_e
|}]

type bad : float64 = t_float64
[%%expect.type {|
type bad = t_float64
|}]

type good : float64 = t_float64_mod_e
[%%expect.type {|
type good = t_float64_mod_e
|}]

(* mod everything does not affect nullability *)
type t : value_or_null mod everything
type bad : value = t

[%%expect.error {|
File "_", line 1, characters 0-20:
Error: The layout of type t is value_or_null
         because of the definition of t at file "<phrase_32>", line 1, characters 0-37.
       But the layout of type t must be a sublayout of value
         because of the definition of bad at file "<phrase_33>", line 1, characters 0-20.
|}]
[%%expect.type {|
|}]

(* everything can not be written as a mode or modality *)
type t = int @ everything -> int

[%%expect.error {|
File "_", line 1, characters 15-25:
Error: Unrecognized mode everything.
|}]
[%%expect.type {|
|}]

type t = { x : int @@ everything }

[%%expect.error {|
File "_", line 1, characters 22-32:
Error: Unrecognized modality everything.
|}]
[%%expect.type {|
|}]

(* Printing *)
type t : immediate & immediate
[%%expect.type {|
type t : immediate & immediate
|}]

type t : value & float64 mod everything
[%%expect.type {|
type t : value mod everything & float64 mod everything
|}]

type t : value & (immediate & bits64) & float32 mod everything
[%%expect.type {|
type t
  : value mod everything
    & (immediate & bits64 mod everything)
    & float32 mod everything
|}]
