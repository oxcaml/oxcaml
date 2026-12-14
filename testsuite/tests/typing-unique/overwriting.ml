(* TEST
   flags += "-extension-universe alpha";
   expect;
*)

type record_update = { x : string; y : string }
[%%expect{|
type record_update = { x : string; y : string; }
|}]

let update (r : record_update @ unique) =
  let x = overwrite_ r with { x = "foo" } in
  x.x
[%%expect{|
Line 2, characters 10-41:
2 |   let x = overwrite_ r with { x = "foo" } in
              ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Alert Translcore: Overwrite not implemented.
>> Fatal error: Location.todo_overwrite_not_implemented
Uncaught exception: Misc.Fatal_error

|}]

let update (r : record_update @ unique) =
  let x = overwrite_ r with ({ x = "foo" } : record_update) in
  x.x
[%%expect{|
Line 2, characters 10-59:
2 |   let x = overwrite_ r with ({ x = "foo" } : record_update) in
              ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Alert Translcore: Overwrite not implemented.
>> Fatal error: Location.todo_overwrite_not_implemented
Uncaught exception: Misc.Fatal_error

|}]

(*************************************)
(* Checking uniqueness of overwrites *)

let use_aliased (x @ aliased) = x

let overwrite_shared (r : record_update) =
  let r = use_aliased r in
  let x = overwrite_ r with { x = "foo" } in
  x.x
[%%expect{|
val use_aliased : 'a -> 'a = <fun>
Line 5, characters 21-22:
5 |   let x = overwrite_ r with { x = "foo" } in
                         ^
Error: This value is "aliased" but is expected to be "unique".
|}]

let overwrite_shared (r : record_update) =
  let x = overwrite_ r with { x = "foo" } in
  x.x, r.x
[%%expect{|
Line 3, characters 7-8:
3 |   x.x, r.x
           ^
Error: This value is read from here,
       but it has already been used as unique at:
Line 2, characters 21-22:
2 |   let x = overwrite_ r with { x = "foo" } in
                         ^

|}]

(**************************************)
(* Checking regionality of overwrites *)

(* Only global values may be written during overwrites,
   since the GC does not allow heap-to-stack pointers.
   However, it is fine if there are local values (like y here)
   that are not overwritten. We test 2^3 configurations:
   - the overwritten value can be local/global
   - the resulting value can be local/global
   - the value written in the record can be local/global *)

let gc_soundness_bug (r @ local unique) (x @ local) =
  exclave_ overwrite_ r with { x }
[%%expect{|
Line 2, characters 31-32:
2 |   exclave_ overwrite_ r with { x }
                                   ^
Error: This value is "local"
       but is expected to be "global"
         because it is the field "x" of the record at line 2, characters 29-34
         which is expected to be "global".
|}]

let disallowed_by_locality (r @ local unique) (x @ local) =
  overwrite_ r with { x }
[%%expect{|
Line 2, characters 22-23:
2 |   overwrite_ r with { x }
                          ^
Error: This value is "local" to the parent region
       but is expected to be "global"
         because it is the field "x" of the record at line 2, characters 20-25
         which is expected to be "global".
|}]

let gc_soundness_bug (r @ unique) (x @ local) =
  exclave_ overwrite_ r with { x }
[%%expect{|
Line 2, characters 31-32:
2 |   exclave_ overwrite_ r with { x }
                                   ^
Error: This value is "local"
       but is expected to be "global"
         because it is the field "x" of the record at line 2, characters 29-34
         which is expected to be "global".
|}]

let disallowed_by_locality (r @ unique) (x @ local) =
  overwrite_ r with { x }
[%%expect{|
Line 2, characters 22-23:
2 |   overwrite_ r with { x }
                          ^
Error: This value is "local" to the parent region
       but is expected to be "global"
         because it is the field "x" of the record at line 2, characters 20-25
         which is expected to be "global".
|}]

let gc_soundness_no_bug (r @ local unique) x =
  exclave_ overwrite_ r with { x }
[%%expect{|
Line 2, characters 11-34:
2 |   exclave_ overwrite_ r with { x }
               ^^^^^^^^^^^^^^^^^^^^^^^
Alert Translcore: Overwrite not implemented.
>> Fatal error: Location.todo_overwrite_not_implemented
Uncaught exception: Misc.Fatal_error

|}]

(* This code should fail if we used a real allocation { r with x } here.
   But we don't: the overwritten record may be regional in this case since
   no allocation takes place. We check four related cases below. *)
let returning_regional (r @ local unique) x =
  overwrite_ r with { x }
[%%expect{|
Line 2, characters 2-25:
2 |   overwrite_ r with { x }
      ^^^^^^^^^^^^^^^^^^^^^^^
Alert Translcore: Overwrite not implemented.
>> Fatal error: Location.todo_overwrite_not_implemented
Uncaught exception: Misc.Fatal_error

|}]

let disallowed_by_locality () x =
  let r = stack_ { x = ""; y = "" } in
  overwrite_ r with { x }
[%%expect{|
Line 3, characters 13-14:
3 |   overwrite_ r with { x }
                 ^
Error: This value is "local" because it is "stack_"-allocated.
       However, the highlighted expression is expected to be "local" to the parent region or "global"
         because it is a function return value.
         Hint: Use exclave_ to return a local value.
|}]

let returning_regional () x =
  exclave_
    let r = stack_ { x = ""; y = "" } in
    overwrite_ r with { x }
[%%expect{|
Line 4, characters 4-27:
4 |     overwrite_ r with { x }
        ^^^^^^^^^^^^^^^^^^^^^^^
Alert Translcore: Overwrite not implemented.
>> Fatal error: Location.todo_overwrite_not_implemented
Uncaught exception: Misc.Fatal_error

|}]

let disallowed_by_locality () x =
  let r = stack_ { x = ""; y = "" } in
  exclave_ overwrite_ r with { x }
[%%expect{|
Line 3, characters 22-23:
3 |   exclave_ overwrite_ r with { x }
                          ^
Error: The value "r" is local, so it cannot be used inside an exclave_
|}]

let disallowed_by_regionality (r @ local unique) x =
  let r = overwrite_ r with { x } in
  let ref = ref r in
  ref
[%%expect{|
Line 3, characters 16-17:
3 |   let ref = ref r in
                    ^
Error: This value is "local" to the parent region but is expected to be "global".
|}]

let gc_soundness_no_bug (r @ unique) x =
  exclave_ overwrite_ r with { x }
[%%expect{|
Line 2, characters 11-34:
2 |   exclave_ overwrite_ r with { x }
               ^^^^^^^^^^^^^^^^^^^^^^^
Alert Translcore: Overwrite not implemented.
>> Fatal error: Location.todo_overwrite_not_implemented
Uncaught exception: Misc.Fatal_error

|}]

let gc_soundness_no_bug (r @ unique) x =
  overwrite_ r with { x }
[%%expect{|
Line 2, characters 2-25:
2 |   overwrite_ r with { x }
      ^^^^^^^^^^^^^^^^^^^^^^^
Alert Translcore: Overwrite not implemented.
>> Fatal error: Location.todo_overwrite_not_implemented
Uncaught exception: Misc.Fatal_error

|}]

(*******************************)
(* Type-checking strong update *)

type 'a eq = { eq0 : 'a; eq1 : 'a }
type 'a pair = 'a * 'a
[%%expect{|
type 'a eq = { eq0 : 'a; eq1 : 'a; }
type 'a pair = 'a * 'a
|}]

let update eq =
  overwrite_ eq with { eq0 = "foo" }
[%%expect{|
Line 2, characters 2-36:
2 |   overwrite_ eq with { eq0 = "foo" }
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Alert Translcore: Overwrite not implemented.
>> Fatal error: Location.todo_overwrite_not_implemented
Uncaught exception: Misc.Fatal_error

|}]

let update eq =
  overwrite_ eq with { eq0 = "foo"; eq1 = 1 }
[%%expect{|
Line 2, characters 42-43:
2 |   overwrite_ eq with { eq0 = "foo"; eq1 = 1 }
                                              ^
Error: The constant "1" has type "int" but an expression was expected of type
         "string"
|}]

let update =
  let eq = { eq0 = "foo" ; eq1 = "bar" } in
  { eq with eq0 = 1 }
[%%expect{|
Line 3, characters 2-21:
3 |   { eq with eq0 = 1 }
      ^^^^^^^^^^^^^^^^^^^
Error: This expression has type "int eq" but an expression was expected of type
         "string eq"
       Type "int" is not compatible with type "string"
|}]

let update =
  let eq = { eq0 = "foo" ; eq1 = "bar" } in
  overwrite_ eq with { eq0 = 1 }
[%%expect{|
Line 3, characters 21-32:
3 |   overwrite_ eq with { eq0 = 1 }
                         ^^^^^^^^^^^
Error: This expression has type "int eq" but an expression was expected of type
         "string eq"
       Type "int" is not compatible with type "string"
|}]

let update =
  let eq = { eq0 = "foo" ; eq1 = "bar" } in
  overwrite_ eq with { eq0 = 1; eq1 = 2 }
[%%expect{|
Line 3, characters 2-41:
3 |   overwrite_ eq with { eq0 = 1; eq1 = 2 }
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Alert Translcore: Overwrite not implemented.
>> Fatal error: Location.todo_overwrite_not_implemented
Uncaught exception: Misc.Fatal_error

|}]

let update : _ pair @ unique -> _ pair = function eq ->
  overwrite_ eq with ("foo", _)
[%%expect{|
Line 2, characters 2-31:
2 |   overwrite_ eq with ("foo", _)
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Alert Translcore: Overwrite not implemented.
>> Fatal error: Location.todo_overwrite_not_implemented
Uncaught exception: Misc.Fatal_error

|}]

let update : _ pair @ unique -> _ pair = function eq ->
  overwrite_ eq with ("foo", 1)
[%%expect{|
Line 2, characters 29-30:
2 |   overwrite_ eq with ("foo", 1)
                                 ^
Error: The constant "1" has type "int" but an expression was expected of type
         "string"
|}]

let update : unit -> _ pair = function eq ->
  let eq : string pair = ("foo", "bar") in
  overwrite_ eq with (1, _)
[%%expect{|
Line 3, characters 25-26:
3 |   overwrite_ eq with (1, _)
                             ^
Error: This expression has type "string" but an expression was expected of type
         "int"
|}]

let update : unit -> _ pair = function eq ->
  let eq : string pair = ("foo", "bar") in
  overwrite_ eq with (1, 2)
[%%expect{|
Line 3, characters 2-27:
3 |   overwrite_ eq with (1, 2)
      ^^^^^^^^^^^^^^^^^^^^^^^^^
Alert Translcore: Overwrite not implemented.
>> Fatal error: Location.todo_overwrite_not_implemented
Uncaught exception: Misc.Fatal_error

|}]

(*******************************)
(* Mode-checking strong update *)

type moded_record = { a : (int -> int) option; b : int -> int @@ portable }
[%%expect{|
type moded_record = { a : (int -> int) option; b : int -> int @@ portable; }
|}]

let update : moded_record @ unique once -> moded_record @ many =
  function mr ->
    let many_fun : (int -> int) @ many = function x -> x in
    overwrite_ mr with { a = None; b = many_fun }
[%%expect{|
Line 4, characters 4-49:
4 |     overwrite_ mr with { a = None; b = many_fun }
        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Alert Translcore: Overwrite not implemented.
>> Fatal error: Location.todo_overwrite_not_implemented
Uncaught exception: Misc.Fatal_error

|}]

let update : moded_record @ unique once -> moded_record @ many =
  function mr ->
    let once_fun : (int -> int) @ once = function x -> x in
    overwrite_ mr with { a = None; b = once_fun }
[%%expect{|
Line 4, characters 39-47:
4 |     overwrite_ mr with { a = None; b = once_fun }
                                           ^^^^^^^^
Error: This value is "once"
       but is expected to be "many"
         because it is the field "b" of the record at line 4, characters 23-49
         which is expected to be "many".
|}]

let update : moded_record @ unique once -> moded_record @ many =
  function mr ->
    overwrite_ mr with { a = None; b = _ }
[%%expect{|
Line 3, characters 39-40:
3 |     overwrite_ mr with { a = None; b = _ }
                                           ^
Error: This value is "once"
         because it is the field "b" of the record at line 3, characters 15-17
         which is "once".
       However, the highlighted expression is expected to be "many"
         because it is the field "b" of the record at line 3, characters 23-42
         which is expected to be "many".
|}]

(* Same as above, but omitting the [b = _]. *)
let update : moded_record @ unique once -> moded_record @ many =
  function mr ->
    overwrite_ mr with { a = None }
[%%expect{|
Line 3, characters 15-17:
3 |     overwrite_ mr with { a = None }
                   ^^
Error: This value is "once"
         because it is the field "b" of the record at line 3, characters 15-17
         which is "once".
       However, the highlighted expression is expected to be "many"
         because it is the field "b" of the record at line 3, characters 23-35
         which is expected to be "many".
|}]

let update : moded_record @ unique nonportable -> moded_record @ portable =
  function mr ->
    let portable_fun : (int -> int) @ portable = function x -> x in
    overwrite_ mr with { a = None; b = portable_fun }
[%%expect{|
Line 4, characters 4-53:
4 |     overwrite_ mr with { a = None; b = portable_fun }
        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Alert Translcore: Overwrite not implemented.
>> Fatal error: Location.todo_overwrite_not_implemented
Uncaught exception: Misc.Fatal_error

|}]

let update : moded_record @ unique nonportable -> moded_record @ portable =
  function mr ->
    let nonportable_fun : (int -> int) @ nonportable = function x -> x in
    overwrite_ mr with { a = None; b = nonportable_fun }
[%%expect{|
Line 4, characters 39-54:
4 |     overwrite_ mr with { a = None; b = nonportable_fun }
                                           ^^^^^^^^^^^^^^^
Error: This value is "nonportable"
       but is expected to be "portable"
         because it is the field "b" of the record at line 4, characters 23-56
         which is expected to be "portable".
|}]

let update : moded_record @ unique nonportable -> moded_record @ portable =
  function mr ->
    let portable_fun : (int -> int) @ portable = function x -> x in
    let nonportable_fun : (int -> int) @ nonportable = function x -> x in
    overwrite_ mr with { a = Some nonportable_fun; b = portable_fun }
[%%expect{|
Line 5, characters 34-49:
5 |     overwrite_ mr with { a = Some nonportable_fun; b = portable_fun }
                                      ^^^^^^^^^^^^^^^
Error: This value is "nonportable"
       but is expected to be "portable"
         because it is contained (via constructor "Some") in the value at line 5, characters 29-49
         which is expected to be "portable"
         because it is the field "a" of the record at line 5, characters 23-69
         which is expected to be "portable".
|}]

(* This works since the kept field has the portable modality: *)
let update : moded_record @ unique nonportable -> moded_record @ portable =
  function mr ->
    overwrite_ mr with { a = None; b = _ }
[%%expect{|
Line 3, characters 4-42:
3 |     overwrite_ mr with { a = None; b = _ }
        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Alert Translcore: Overwrite not implemented.
>> Fatal error: Location.todo_overwrite_not_implemented
Uncaught exception: Misc.Fatal_error

|}]

(* Same as above, but omitting the [b = _]. *)
let update : moded_record @ unique nonportable -> moded_record @ portable =
  function mr ->
    overwrite_ mr with { a = None }
[%%expect{|
Line 3, characters 4-35:
3 |     overwrite_ mr with { a = None }
        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Alert Translcore: Overwrite not implemented.
>> Fatal error: Location.todo_overwrite_not_implemented
Uncaught exception: Misc.Fatal_error

|}]

(*****************************************)
(* Disallowing overwriting unboxed types *)

type unboxed_record = { x : int } [@@unboxed]
[%%expect{|
type unboxed_record = { x : int; } [@@unboxed]
|}]

let update (r : unboxed_record) =
  overwrite_ r with { x = 4 }
[%%expect{|
Line 2, characters 20-29:
2 |   overwrite_ r with { x = 4 }
                        ^^^^^^^^^
Error: Overwriting is only supported on tuples, constructors and boxed records.
|}]

type unboxed_inlined_record = Mk of { x : int } [@@unboxed]
[%%expect{|
type unboxed_inlined_record = Mk of { x : int; } [@@unboxed]
|}]

let update (r : unboxed_inlined_record) = match r with
  | Mk _ -> overwrite_ r with Mk { x = 4 }
[%%expect{|
Line 2, characters 30-42:
2 |   | Mk _ -> overwrite_ r with Mk { x = 4 }
                                  ^^^^^^^^^^^^
Error: Overwriting is only supported on tuples, constructors and boxed records.
|}]

type unboxed_constructor = Mk of int [@@unboxed]
[%%expect{|
type unboxed_constructor = Mk of int [@@unboxed]
|}]

let update (r : unboxed_constructor) = match r with
  | Mk _ -> overwrite_ r with Mk 4
[%%expect{|
Line 2, characters 30-34:
2 |   | Mk _ -> overwrite_ r with Mk 4
                                  ^^^^
Error: Overwriting is only supported on tuples, constructors and boxed records.
|}]

type unboxed_tuple = #(int * int)
[%%expect{|
type unboxed_tuple = #(int * int)
|}]

let update (r : unboxed_tuple) =
  overwrite_ r with #(_, 3)
[%%expect{|
Line 2, characters 20-27:
2 |   overwrite_ r with #(_, 3)
                        ^^^^^^^
Error: Overwriting is only supported on tuples, constructors and boxed records.
|}]

(*************************************)
(* Other edge-cases of type checking *)

type constr = Constr1 of { x : string } | Constr2 of { x : int }

let update c =
  match c with
  | Constr1 _ -> overwrite_ c with Constr1 { x = "" }
  | Constr2 _ -> overwrite_ c with Constr2 { x = 2 }
[%%expect{|
type constr = Constr1 of { x : string; } | Constr2 of { x : int; }
Line 5, characters 17-53:
5 |   | Constr1 _ -> overwrite_ c with Constr1 { x = "" }
                     ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Alert Translcore: Overwrite not implemented.
>> Fatal error: Location.todo_overwrite_not_implemented
Uncaught exception: Misc.Fatal_error

|}]

type nested_record = Nested of { x : int }
[%%expect{|
type nested_record = Nested of { x : int; }
|}]

let nested_update (t : int * (string * int)) =
  overwrite_ t with (3, ("", _))
[%%expect{|
Line 2, characters 29-30:
2 |   overwrite_ t with (3, ("", _))
                                 ^
Error: wildcard "_" not expected.
|}]

let nested_update (t : int * record_update) =
  overwrite_ t with (3, {x = _; y = _})
[%%expect{|
Line 2, characters 29-30:
2 |   overwrite_ t with (3, {x = _; y = _})
                                 ^
Error: wildcard "_" not expected.
|}]

let nested_update t =
  overwrite_ t with Nested (_)
[%%expect{|
Line 2, characters 20-30:
2 |   overwrite_ t with Nested (_)
                        ^^^^^^^^^^
Error: This constructor expects an inlined record argument.
|}]

let update_hole (t : int * (string * int)) =
  overwrite_ t with _
[%%expect{|
Line 2, characters 20-21:
2 |   overwrite_ t with _
                        ^
Error: Overwriting is only supported on tuples, constructors and boxed records.
|}]

(***********************************)
(* Checking that tags don't change *)

type options = OptionA of string | OptionB of string
type options_record = { x : options }
[%%expect{|
type options = OptionA of string | OptionB of string
type options_record = { x : options; }
|}]

let id = function
  | OptionA s as v -> overwrite_ v with OptionA s
  | OptionB s as v -> overwrite_ v with OptionB s
[%%expect{|
Line 2, characters 22-49:
2 |   | OptionA s as v -> overwrite_ v with OptionA s
                          ^^^^^^^^^^^^^^^^^^^^^^^^^^^
Alert Translcore: Overwrite not implemented.
>> Fatal error: Location.todo_overwrite_not_implemented
Uncaught exception: Misc.Fatal_error

|}]

let id v =
  match v with
  | OptionA s -> overwrite_ v with OptionA s
  | OptionB s -> overwrite_ v with OptionB s
[%%expect{|
Line 3, characters 17-44:
3 |   | OptionA s -> overwrite_ v with OptionA s
                     ^^^^^^^^^^^^^^^^^^^^^^^^^^^
Alert Translcore: Overwrite not implemented.
>> Fatal error: Location.todo_overwrite_not_implemented
Uncaught exception: Misc.Fatal_error

|}]

let id v =
  match v with
  | OptionA _ ->
    (match v with
     | OptionA s -> overwrite_ v with OptionA s
     | OptionB s -> overwrite_ v with OptionB s)
  | OptionB s -> overwrite_ v with OptionB s
[%%expect{|
Line 5, characters 20-47:
5 |      | OptionA s -> overwrite_ v with OptionA s
                        ^^^^^^^^^^^^^^^^^^^^^^^^^^^
Alert Translcore: Overwrite not implemented.
>> Fatal error: Location.todo_overwrite_not_implemented
Uncaught exception: Misc.Fatal_error

|}]

let id v =
  match v with
  | OptionA s ->
    (match v with
     | OptionA _ -> overwrite_ v with OptionA s
     | OptionB _ -> overwrite_ v with OptionA s)
  | OptionB s -> overwrite_ v with OptionB s
[%%expect{|
Line 5, characters 20-47:
5 |      | OptionA _ -> overwrite_ v with OptionA s
                        ^^^^^^^^^^^^^^^^^^^^^^^^^^^
Alert Translcore: Overwrite not implemented.
>> Fatal error: Location.todo_overwrite_not_implemented
Uncaught exception: Misc.Fatal_error

|}]

let swap = function
  | OptionA s as v -> overwrite_ v with OptionB s
  | OptionB s as v -> overwrite_ v with OptionA s
[%%expect{|
Line 3, characters 40-47:
3 |   | OptionB s as v -> overwrite_ v with OptionA s
                                            ^^^^^^^
Error: Overwrite may not change the tag to OptionA.
Hint: The old tag of this allocation is OptionB.
|}]

let swap v =
  match v with
  | OptionA s -> overwrite_ v with OptionB s
  | OptionB s -> overwrite_ v with OptionA s
[%%expect{|
Line 4, characters 35-42:
4 |   | OptionB s -> overwrite_ v with OptionA s
                                       ^^^^^^^
Error: Overwrite may not change the tag to OptionA.
Hint: The old tag of this allocation is OptionB.
|}]

let choose_in_branch v =
  match v with
  | OptionA s ->
      if String.equal s ""
      then overwrite_ v with OptionA s
      else overwrite_ v with OptionB s
  | OptionB _ -> v
[%%expect{|
Line 6, characters 29-36:
6 |       else overwrite_ v with OptionB s
                                 ^^^^^^^
Error: Overwrite may not change the tag to OptionB.
Hint: The old tag of this allocation is OptionA.
|}]

let or_patterns_good = function
  | (OptionA "foo" | OptionA "bar") as v -> overwrite_ v with OptionA "baz"
  | v -> v
[%%expect{|
Line 2, characters 44-75:
2 |   | (OptionA "foo" | OptionA "bar") as v -> overwrite_ v with OptionA "baz"
                                                ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Alert Translcore: Overwrite not implemented.
>> Fatal error: Location.todo_overwrite_not_implemented
Uncaught exception: Misc.Fatal_error

|}]

let or_patterns_good = function
  | ((OptionA "foo" as v) | (OptionA "bar" as v)) -> overwrite_ v with OptionA "baz"
  | v -> v
[%%expect{|
Line 2, characters 53-84:
2 |   | ((OptionA "foo" as v) | (OptionA "bar" as v)) -> overwrite_ v with OptionA "baz"
                                                         ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Alert Translcore: Overwrite not implemented.
>> Fatal error: Location.todo_overwrite_not_implemented
Uncaught exception: Misc.Fatal_error

|}]

let or_patterns_bad = function
  | (OptionA s | OptionB s) as v -> overwrite_ v with OptionA s
[%%expect{|
Line 2, characters 54-61:
2 |   | (OptionA s | OptionB s) as v -> overwrite_ v with OptionA s
                                                          ^^^^^^^
Error: Overwrite may not change the tag to OptionA.
Hint: The old tag of this allocation is unknown.
|}]

let or_patterns_bad = function
  | ((OptionA s as v) | (OptionB s as v)) -> overwrite_ v with OptionA s
[%%expect{|
Line 2, characters 63-70:
2 |   | ((OptionA s as v) | (OptionB s as v)) -> overwrite_ v with OptionA s
                                                                   ^^^^^^^
Error: Overwrite may not change the tag to OptionA.
Hint: The old tag of this allocation is unknown.
|}]

let or_patterns_bad = function
  | ((OptionA _) | _) as v -> overwrite_ v with OptionA ""
[%%expect{|
Line 2, characters 48-55:
2 |   | ((OptionA _) | _) as v -> overwrite_ v with OptionA ""
                                                    ^^^^^^^
Error: Overwrite may not change the tag to OptionA.
Hint: The old tag of this allocation is unknown.
|}]

let or_patterns_bad = function
  | ({ x = (OptionA _) as v } | { x = v }) -> overwrite_ v with OptionA ""
[%%expect{|
Line 2, characters 64-71:
2 |   | ({ x = (OptionA _) as v } | { x = v }) -> overwrite_ v with OptionA ""
                                                                    ^^^^^^^
Error: Overwrite may not change the tag to OptionA.
Hint: The old tag of this allocation is unknown.
|}]

let is_option_a = function
  | OptionA _ -> true
  | OptionB _ -> false

let guards_good = function
  | OptionA _ as v ->
    begin match Some "" with
    | Some s when is_option_a (overwrite_ v with OptionA s) -> true
    | _ -> false
  end
  | OptionB _ -> false
[%%expect{|
val is_option_a : options -> bool = <fun>
Line 8, characters 30-59:
8 |     | Some s when is_option_a (overwrite_ v with OptionA s) -> true
                                  ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Alert Translcore: Overwrite not implemented.
>> Fatal error: Location.todo_overwrite_not_implemented
Uncaught exception: Misc.Fatal_error

|}]

let guards_bad = function
  | OptionA _ as v when is_option_a (overwrite_ v with OptionA "") -> true
  | _ -> false
[%%expect{|
Line 2, characters 48-49:
2 |   | OptionA _ as v when is_option_a (overwrite_ v with OptionA "") -> true
                                                    ^
Error: This value is used here as unique, but it is also being read from at:
Line 2, characters 4-13:
2 |   | OptionA _ as v when is_option_a (overwrite_ v with OptionA "") -> true
        ^^^^^^^^^

|}]

let nested_path_correct r =
  match r with
  | { x = OptionA s } -> overwrite_ r.x with OptionA s
  | _ -> OptionB ""
[%%expect{|
Line 3, characters 25-54:
3 |   | { x = OptionA s } -> overwrite_ r.x with OptionA s
                             ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Alert Translcore: Overwrite not implemented.
>> Fatal error: Location.todo_overwrite_not_implemented
Uncaught exception: Misc.Fatal_error

|}]

let nested_path_wrong r =
  match r with
  | { x = OptionA s } -> overwrite_ r.x with OptionB s
  | _ -> OptionB ""
[%%expect{|
Line 3, characters 45-52:
3 |   | { x = OptionA s } -> overwrite_ r.x with OptionB s
                                                 ^^^^^^^
Error: Overwrite may not change the tag to OptionB.
Hint: The old tag of this allocation is OptionA.
|}]

(* Unsupported *)
let let_bound_path =
  let r = { x = OptionA "foo" } in
  overwrite_ r.x with OptionA "bar"
[%%expect{|
Line 3, characters 22-29:
3 |   overwrite_ r.x with OptionA "bar"
                          ^^^^^^^
Error: Overwrite may not change the tag to OptionA.
Hint: The old tag of this allocation is unknown.
|}]

(*****************************)
(* Overwriting with mutation *)

(* Currently all tests in this section fail because mutable record fields
   are always aliased. But in the future, this will change!
   When mutable record fields can be unique, we have to ensure that users
   cannot change the tag using mutation before overwriting a cell with the
   knowledge of the old tag. We took that into account when designing this
   feature and all tests here should work correctly in that case.
   You can find the expected test outputs at PR3157. *)

type 'a mutable_record = { mutable m : 'a }

let mutable_field_aliased r =
  let y = OptionA "foo" in
  r.m <- y;
  (r : @ unique), y
[%%expect{|
type 'a mutable_record = { mutable m : 'a; }
val mutable_field_aliased :
  options mutable_record @ unique -> options mutable_record * options = <fun>
|}]

let mutable_field_aliased r =
  (r.m : @ unique)
[%%expect{|
Line 2, characters 3-6:
2 |   (r.m : @ unique)
       ^^^
Error: This value is "aliased"
         because it is the field "m" (with some modality) of the record at line 2, characters 3-4.
       However, the highlighted expression is expected to be "unique".
|}]

let tag_of_mutable_field r =
  match r with
  | { m = OptionA s } ->
    overwrite_ r.m with OptionA s
  | _ -> OptionB ""
[%%expect{|
Line 4, characters 15-18:
4 |     overwrite_ r.m with OptionA s
                   ^^^
Error: This value is "aliased"
         because it is the field "m" (with some modality) of the record at line 4, characters 15-16.
       However, the highlighted expression is expected to be "unique".
|}]

let mutating_tag_seq r =
  match r with
  | { m = OptionA s } ->
    r.m <- OptionB s;
    overwrite_ r.m with OptionA s
  | _ -> OptionB ""
[%%expect{|
Line 5, characters 15-18:
5 |     overwrite_ r.m with OptionA s
                   ^^^
Error: This value is "aliased"
         because it is the field "m" (with some modality) of the record at line 5, characters 15-16.
       However, the highlighted expression is expected to be "unique".
|}]

let mutating_tag_seq_same r =
  match r with
  | { m = OptionA s } ->
    r.m <- OptionA s;
    overwrite_ r.m with OptionA s
  | _ -> OptionB ""
[%%expect{|
Line 5, characters 15-18:
5 |     overwrite_ r.m with OptionA s
                   ^^^
Error: This value is "aliased"
         because it is the field "m" (with some modality) of the record at line 5, characters 15-16.
       However, the highlighted expression is expected to be "unique".
|}]

let mutating_tag_seq_parent r =
  match r with
  | { m = { x = OptionA s } } ->
    r.m <- { x = OptionB s };
    overwrite_ r.m.x with OptionA s
  | _ -> OptionB ""
[%%expect{|
Line 5, characters 15-20:
5 |     overwrite_ r.m.x with OptionA s
                   ^^^^^
Error: This value is "aliased"
         because it is the field "x" of the record at line 5, characters 15-18
         which is "aliased"
         because it is the field "m" (with some modality) of the record at line 5, characters 15-16.
       However, the highlighted expression is expected to be "unique".
|}]

let mutating_tag_par r =
  match r with
  | { m = OptionA s } ->
    (r.m <- OptionB s), overwrite_ r.m with OptionA s
  | _ -> (), OptionB ""
[%%expect{|
Line 4, characters 35-38:
4 |     (r.m <- OptionB s), overwrite_ r.m with OptionA s
                                       ^^^
Error: This value is "aliased"
         because it is the field "m" (with some modality) of the record at line 4, characters 35-36.
       However, the highlighted expression is expected to be "unique".
|}]

let mutating_tag_par_parent r =
  match r with
  | { m = { x = OptionA s } } ->
    (r.m <- { x = OptionB s }), overwrite_ r.m.x with OptionA s
  | _ -> (), OptionB ""
[%%expect{|
Line 4, characters 43-48:
4 |     (r.m <- { x = OptionB s }), overwrite_ r.m.x with OptionA s
                                               ^^^^^
Error: This value is "aliased"
         because it is the field "x" of the record at line 4, characters 43-46
         which is "aliased"
         because it is the field "m" (with some modality) of the record at line 4, characters 43-44.
       However, the highlighted expression is expected to be "unique".
|}]

let mutating_tag_choice r =
  match r with
  | { m = OptionA s } ->
    if true then (r.m <- OptionB s; r.m)
            else overwrite_ r.m with OptionA s
  | _ -> OptionB ""
[%%expect{|
Line 5, characters 28-31:
5 |             else overwrite_ r.m with OptionA s
                                ^^^
Error: This value is "aliased"
         because it is the field "m" (with some modality) of the record at line 5, characters 28-29.
       However, the highlighted expression is expected to be "unique".
|}]

let mutating_tag_choice_parent r =
  match r with
  | { m = { x = OptionA s } } ->
    if true then (r.m <- { x = OptionB s }; r.m.x)
    else overwrite_ r.m.x with OptionA s
  | _ -> OptionB ""
[%%expect{|
Line 5, characters 20-25:
5 |     else overwrite_ r.m.x with OptionA s
                        ^^^^^
Error: This value is "aliased"
         because it is the field "x" of the record at line 5, characters 20-23
         which is "aliased"
         because it is the field "m" (with some modality) of the record at line 5, characters 20-21.
       However, the highlighted expression is expected to be "unique".
|}]

let mutating_tag_choice_seq r =
  match r with
  | { m = OptionA s } ->
    (if true then r.m <- OptionB s else ());
    overwrite_ r.m with OptionA s
  | _ -> OptionB ""
[%%expect{|
Line 5, characters 15-18:
5 |     overwrite_ r.m with OptionA s
                   ^^^
Error: This value is "aliased"
         because it is the field "m" (with some modality) of the record at line 5, characters 15-16.
       However, the highlighted expression is expected to be "unique".
|}]

let mutating_tag_choice_seq_parent r =
  match r with
  | { m = { x = OptionA s } } ->
    (if true then r.m <- { x = OptionB s } else ());
    overwrite_ r.m.x with OptionA s
  | _ -> OptionB ""
[%%expect{|
Line 5, characters 15-20:
5 |     overwrite_ r.m.x with OptionA s
                   ^^^^^
Error: This value is "aliased"
         because it is the field "x" of the record at line 5, characters 15-18
         which is "aliased"
         because it is the field "m" (with some modality) of the record at line 5, characters 15-16.
       However, the highlighted expression is expected to be "unique".
|}]


let mutating_tag_rematch r =
  match r with
  | { m = OptionA s } ->
    r.m <- OptionB s;
    begin match r with
    | { m = OptionB s } ->
      overwrite_ r.m with OptionB s
    | _ -> OptionB ""
    end
  | _ -> OptionB ""
[%%expect{|
Line 7, characters 17-20:
7 |       overwrite_ r.m with OptionB s
                     ^^^
Error: This value is "aliased"
         because it is the field "m" (with some modality) of the record at line 7, characters 17-18.
       However, the highlighted expression is expected to be "unique".
|}]

(* Mutating a record invalidates the tags of its immutable fields too, which
   can be unique. A mutation in another branch must not hide an overwrite that
   changes the tag. Currently, it does: the second test is wrongly accepted. *)

type mutable_and_immutable = { mutable mut : int; imm : options }
[%%expect{|
type mutable_and_immutable = { mutable mut : int; imm : options; }
|}]

let mutating_tag_choice_other_field_same_tag r b =
  match r with
  | { imm = OptionA s } ->
    if b then r.mut <- 1 else ignore (overwrite_ r.imm with OptionA s)
  | _ -> ()
[%%expect{|
Line 4, characters 37-70:
4 |     if b then r.mut <- 1 else ignore (overwrite_ r.imm with OptionA s)
                                         ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Alert Translcore: Overwrite not implemented.
>> Fatal error: Location.todo_overwrite_not_implemented
Uncaught exception: Misc.Fatal_error

|}]

let mutating_tag_choice_other_field_changed_tag r b =
  match r with
  | { imm = OptionA s } ->
    if b then r.mut <- 1 else ignore (overwrite_ r.imm with OptionB s)
  | _ -> ()
[%%expect{|
Line 4, characters 37-70:
4 |     if b then r.mut <- 1 else ignore (overwrite_ r.imm with OptionB s)
                                         ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Alert Translcore: Overwrite not implemented.
>> Fatal error: Location.todo_overwrite_not_implemented
Uncaught exception: Misc.Fatal_error

|}]

(********************************)
(* Overwriting (labeled) tuples *)

type tuple_unlabeled = string * string
[%%expect{|
type tuple_unlabeled = string * string
|}]

let update (r : tuple_unlabeled @ unique) : tuple_unlabeled =
  let x = overwrite_ r with (_, _) in
  x
[%%expect{|
Line 2, characters 10-34:
2 |   let x = overwrite_ r with (_, _) in
              ^^^^^^^^^^^^^^^^^^^^^^^^
Alert Translcore: Overwrite not implemented.
>> Fatal error: Location.todo_overwrite_not_implemented
Uncaught exception: Misc.Fatal_error

|}]

let update (r : tuple_unlabeled @ unique) : tuple_unlabeled =
  let x = overwrite_ r with ("foo", _) in
  x
[%%expect{|
Line 2, characters 10-38:
2 |   let x = overwrite_ r with ("foo", _) in
              ^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Alert Translcore: Overwrite not implemented.
>> Fatal error: Location.todo_overwrite_not_implemented
Uncaught exception: Misc.Fatal_error

|}]

let update (r : tuple_unlabeled @ unique) : tuple_unlabeled =
  let x = overwrite_ r with ("foo", "bar") in
  x
[%%expect{|
Line 2, characters 10-42:
2 |   let x = overwrite_ r with ("foo", "bar") in
              ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Alert Translcore: Overwrite not implemented.
>> Fatal error: Location.todo_overwrite_not_implemented
Uncaught exception: Misc.Fatal_error

|}]

let update (r : tuple_unlabeled @ unique) : tuple_unlabeled =
  let x = overwrite_ r with ("foo", "bar", "baz") in
x
[%%expect{|
Line 2, characters 28-49:
2 |   let x = overwrite_ r with ("foo", "bar", "baz") in
                                ^^^^^^^^^^^^^^^^^^^^^
Error: This expression has type "'a * 'b * 'c"
       but an expression was expected of type
         "tuple_unlabeled" = "string * string"
|}]

type tuple_labeled = x:string * y:string
[%%expect{|
type tuple_labeled = x:string * y:string
|}]

let update (r : tuple_labeled @ unique) : tuple_labeled =
  let x = overwrite_ r with (~x:"foo", _) in
  x
[%%expect{|
Line 2, characters 28-41:
2 |   let x = overwrite_ r with (~x:"foo", _) in
                                ^^^^^^^^^^^^^
Error: This expression has type "x:string * 'a"
       but an expression was expected of type
         "tuple_labeled" = "x:string * y:string"
       A label "y" was expected
|}]

(* CR uniqueness: Would be good to support [~y:_], without the parentheses, if possible *)
let update (r : tuple_labeled @ unique) : tuple_labeled =
  let x = overwrite_ r with (~x:(_), ~y:(_)) in
  x
[%%expect{|
Line 2, characters 10-44:
2 |   let x = overwrite_ r with (~x:(_), ~y:(_)) in
              ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Alert Translcore: Overwrite not implemented.
>> Fatal error: Location.todo_overwrite_not_implemented
Uncaught exception: Misc.Fatal_error

|}]

let update (r : tuple_labeled @ unique) : tuple_labeled =
  let x = overwrite_ r with (~x:"foo", ~y:(_)) in
  x
[%%expect{|
Line 2, characters 10-46:
2 |   let x = overwrite_ r with (~x:"foo", ~y:(_)) in
              ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Alert Translcore: Overwrite not implemented.
>> Fatal error: Location.todo_overwrite_not_implemented
Uncaught exception: Misc.Fatal_error

|}]

let update (r : tuple_labeled @ unique) : tuple_labeled =
  let x = overwrite_ r with (~x:"foo", ~y:"bar") in
  x
[%%expect{|
Line 2, characters 10-48:
2 |   let x = overwrite_ r with (~x:"foo", ~y:"bar") in
              ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Alert Translcore: Overwrite not implemented.
>> Fatal error: Location.todo_overwrite_not_implemented
Uncaught exception: Misc.Fatal_error

|}]

(***********************************)
(* Syntax to be supported later on *)

(* CR uniqueness: It would be nice for one of these two pieces of syntax to work.
   Currently these are syntax errors. *)

(*
let update (r : tuple_labeled @ unique) : tuple_labeled =
  let x = overwrite_ r with (~x:"foo", ..) in
  x
[%%expect{|
|}]

let update (r : tuple_labeled @ unique) : tuple_labeled =
  let x = overwrite_ r with (~x:"foo") in
  x
[%%expect{|
|}]
*)

(*******************************)
(* Overwriting inlined records *)

type constructor_update = Con of { x : string; y : string }
[%%expect{|
type constructor_update = Con of { x : string; y : string; }
|}]

(* CR uniqueness: It would be nice if the analysis could figure out the tag
   of a constructor_update from its type (which only has one possible tag). *)

let update = function
  | (Con _ as c) ->
    let x = overwrite_ c with Con { x = "foo" } in
    x
[%%expect{|
Line 3, characters 12-47:
3 |     let x = overwrite_ c with Con { x = "foo" } in
                ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Alert Translcore: Overwrite not implemented.
>> Fatal error: Location.todo_overwrite_not_implemented
Uncaught exception: Misc.Fatal_error

|}]

let update = function
  | (Con c1 as c) ->
    let x = overwrite_ c with Con { c1 with x = "foo" } in
    x
[%%expect{|
Line 3, characters 12-55:
3 |     let x = overwrite_ c with Con { c1 with x = "foo" } in
                ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Alert Translcore: Overwrite not implemented.
>> Fatal error: Location.todo_overwrite_not_implemented
Uncaught exception: Misc.Fatal_error

|}]

let update = function
  | (Con c) ->
    let x = overwrite_ c with { x = "foo" } in
    x
[%%expect{|
Line 3, characters 23-24:
3 |     let x = overwrite_ c with { x = "foo" } in
                           ^
Error: This form is not allowed as the type of the inlined record could escape.
|}]

let update = function
  | (Con c) ->
    let x = overwrite_ c with { x = "foo" } in
    Con x
[%%expect{|
Line 3, characters 23-24:
3 |     let x = overwrite_ c with { x = "foo" } in
                           ^
Error: This form is not allowed as the type of the inlined record could escape.
|}]

let update = function
  | (Con c) ->
    let x = Con (overwrite_ c with { x = "foo" }) in
    x
[%%expect{|
Line 3, characters 16-49:
3 |     let x = Con (overwrite_ c with { x = "foo" }) in
                    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Alert Translcore: Overwrite not implemented.
>> Fatal error: Location.todo_overwrite_not_implemented
Uncaught exception: Misc.Fatal_error

|}]

let update = function
  | (Con c) ->
    let x = Con (overwrite_ c with { c with x = "foo" }) in
    x
[%%expect{|
Line 3, characters 16-56:
3 |     let x = Con (overwrite_ c with { c with x = "foo" }) in
                    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Alert Translcore: Overwrite not implemented.
>> Fatal error: Location.todo_overwrite_not_implemented
Uncaught exception: Misc.Fatal_error

|}]

(* An address owns the part of the memory it points into, so the block can't
   be overwritten while it is in use. For a mutable field, this is not implied
   by the address owning the value at the position, which is aliased. *)
type deref_mut = { mutable dm : string }
let consume_addr : ('a : any). 'a addr @ unique -> unit = fun _ -> ()
let overwrite_after_consume_addr (r : deref_mut @ unique) =
  match r with
  | { dm = deref_ a } -> consume_addr a; overwrite_ r with { dm = "x" }
[%%expect{|
type deref_mut = { mutable dm : string; }
val consume_addr : ('a : any). 'a addr @ unique -> unit = <fun>
Line 5, characters 52-53:
5 |   | { dm = deref_ a } -> consume_addr a; overwrite_ r with { dm = "x" }
                                                        ^
Error: This value is used here, but it has already been used as unique at:
Line 5, characters 38-39:
5 |   | { dm = deref_ a } -> consume_addr a; overwrite_ r with { dm = "x" }
                                          ^

|}]

type ow = { f : string; g : string }
let consume_addr_imm : ('a : any). 'a addr_imm @ unique -> unit = fun _ -> ()
let use_addr_imm : ('a : any). 'a addr_imm -> unit = fun _ -> ()
[%%expect{|
type ow = { f : string; g : string; }
val consume_addr_imm : ('a : any). 'a addr_imm @ unique -> unit = <fun>
val use_addr_imm : ('a : any). 'a addr_imm -> unit = <fun>
|}]

(* Taking an address doesn't use the block *)
let overwrite_unused_addr (r : ow @ unique) =
  match r with { f = deref_ _a; _ } -> overwrite_ r with { f = "x" }
[%%expect{|
Line 2, characters 39-68:
2 |   match r with { f = deref_ _a; _ } -> overwrite_ r with { f = "x" }
                                           ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Alert Translcore: Overwrite not implemented.
>> Fatal error: Location.todo_overwrite_not_implemented
Uncaught exception: Misc.Fatal_error

|}]

(* After an overwrite, the address would see the new contents *)
let use_addr_after_overwrite (r : ow @ unique) =
  match r with
  | { f = deref_ a; _ } ->
    let r = overwrite_ r with { f = "x" } in
    use_addr_imm a;
    r
[%%expect{|
Line 5, characters 17-18:
5 |     use_addr_imm a;
                     ^
Error: This value is used here, but it has already been used as unique at:
Line 4, characters 23-24:
4 |     let r = overwrite_ r with { f = "x" } in
                           ^

|}]

(* The address may still be in use when the block is overwritten *)
let overwrite_after_use_addr (r : ow @ unique) =
  match r with
  | { f = deref_ a; _ } -> use_addr_imm a; overwrite_ r with { f = "x" }
[%%expect{|
Line 3, characters 54-55:
3 |   | { f = deref_ a; _ } -> use_addr_imm a; overwrite_ r with { f = "x" }
                                                          ^
Error: This value is used here as unique, but it has already been used at:
Line 3, characters 40-41:
3 |   | { f = deref_ a; _ } -> use_addr_imm a; overwrite_ r with { f = "x" }
                                            ^

|}]

(* Overwriting a block uses all of its memory, including the parts not owned by
   the address *)
let overwrite_other_field_after_consume_addr (r : ow @ unique) =
  match r with
  | { f = deref_ a; _ } -> consume_addr_imm a; overwrite_ r with { g = "x" }
[%%expect{|
Line 3, characters 58-59:
3 |   | { f = deref_ a; _ } -> consume_addr_imm a; overwrite_ r with { g = "x" }
                                                              ^
Error: This value is used here, but it has already been used as unique at:
Line 3, characters 44-45:
3 |   | { f = deref_ a; _ } -> consume_addr_imm a; overwrite_ r with { g = "x" }
                                                ^

|}]

let overwrite_tuple_after_consume_addr (t : (string * string) @ unique) =
  match t with
  | (deref_ a, _) -> consume_addr_imm a; overwrite_ t with (_, "y")
[%%expect{|
Line 3, characters 52-53:
3 |   | (deref_ a, _) -> consume_addr_imm a; overwrite_ t with (_, "y")
                                                        ^
Error: This value is used here, but it has already been used as unique at:
Line 3, characters 38-39:
3 |   | (deref_ a, _) -> consume_addr_imm a; overwrite_ t with (_, "y")
                                          ^

|}]

(* An address into a boxed record stored in an immutable field points into the
   memory of the inner record *)
type inner_boxed = { i : string }
type outer_boxed = { ob : inner_boxed; og : string }
let overwrite_outer_boxed (r : outer_boxed @ unique) =
  match r with
  | { ob = { i = deref_ a }; _ } ->
    let r = overwrite_ r with { ob = { i = "x" } } in
    consume_addr_imm a;
    r
[%%expect{|
type inner_boxed = { i : string; }
type outer_boxed = { ob : inner_boxed; og : string; }
Line 6, characters 12-50:
6 |     let r = overwrite_ r with { ob = { i = "x" } } in
                ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Alert Translcore: Overwrite not implemented.
>> Fatal error: Location.todo_overwrite_not_implemented
Uncaught exception: Misc.Fatal_error

|}]

(* An unboxed record is stored in the memory of the outer record *)
type inner_unboxed = #{ iu : string; iu' : string }
type outer_unboxed = { ou : inner_unboxed; og' : string }
let overwrite_outer_unboxed (r : outer_unboxed @ unique) =
  match r with
  | { ou = #{ iu = deref_ a; _ }; _ } ->
    let r = overwrite_ r with { ou = #{ iu = "x"; iu' = "y" } } in
    consume_addr_imm a;
    r
[%%expect{|
type inner_unboxed = #{ iu : string; iu' : string; }
type outer_unboxed = { ou : inner_unboxed; og' : string; }
Line 7, characters 21-22:
7 |     consume_addr_imm a;
                         ^
Error: This value is used here, but it has already been used as unique at:
Line 6, characters 23-24:
6 |     let r = overwrite_ r with { ou = #{ iu = "x"; iu' = "y" } } in
                           ^

|}]

(* The value loaded from an address keeps the memory paths of the address (see
   [deref_base_paths] in [Uniqueness_analysis]), so this is rejected... *)
let overwrite_with_loaded_value (r : ow @ unique) =
  match r with
  | { f = deref_ a; _ } ->
    let addr_imm_ s = a in
    overwrite_ r with { f = s }
[%%expect{|
Line 5, characters 15-16:
5 |     overwrite_ r with { f = s }
                   ^
Error: This value is used here as unique, but it has already been used at:
Line 5, characters 28-29:
5 |     overwrite_ r with { f = s }
                                ^

|}]

(* ...although it is equivalent to this, which is accepted *)
let overwrite_with_bound_value (r : ow @ unique) =
  match r with { f = s; _ } -> overwrite_ r with { f = s }
[%%expect{|
Line 2, characters 31-58:
2 |   match r with { f = s; _ } -> overwrite_ r with { f = s }
                                   ^^^^^^^^^^^^^^^^^^^^^^^^^^^
Alert Translcore: Overwrite not implemented.
>> Fatal error: Location.todo_overwrite_not_implemented
Uncaught exception: Misc.Fatal_error

|}]

(* The value at an immutable position can be overwritten through a unique
   address... *)
type ow_inner = { oi1 : string }
type ow_imm = { owi : ow_inner }
type ow_mut = { mutable owm : ow_inner }
let overwrite_through_addr_imm (r : ow_imm @ unique) =
  match r with
  | { owi = deref_ a } ->
    (match a with addr_imm_ v -> overwrite_ v with { oi1 = "x" })
[%%expect{|
type ow_inner = { oi1 : string; }
type ow_imm = { owi : ow_inner; }
type ow_mut = { mutable owm : ow_inner; }
Line 7, characters 33-64:
7 |     (match a with addr_imm_ v -> overwrite_ v with { oi1 = "x" })
                                     ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Alert Translcore: Overwrite not implemented.
>> Fatal error: Location.todo_overwrite_not_implemented
Uncaught exception: Misc.Fatal_error

|}]

(* ...but the value at a mutable position is aliased *)
let overwrite_through_addr (r : ow_mut @ unique) =
  match r with
  | { owm = deref_ a } ->
    (match a with addr_ v -> overwrite_ v with { oi1 = "x" })
[%%expect{|
Line 4, characters 40-41:
4 |     (match a with addr_ v -> overwrite_ v with { oi1 = "x" })
                                            ^
Error: This value is "aliased"
         because it is the value (with some modality) at the address at line 4, characters 18-25.
       However, the highlighted expression is expected to be "unique".
|}]
