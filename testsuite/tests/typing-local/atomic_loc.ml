(* TEST
   oxpect;
*)
[@@@oxpect.stop_after "lambda"]

type 'a atomic = { mutable contents : 'a [@atomic] }

[%%expect.type {|
type 'a atomic = { mutable contents : 'a [@atomic]; }
|}]

let contents_loc t = [%atomic.loc t.contents]
[%%expect.type {|
val contents_loc : 'a atomic -> 'a atomic_loc
|}]

let contents_loc_local (t @ local) = exclave_ [%atomic.loc t.contents]
[%%expect.type {|
val contents_loc_local : 'a atomic @ local -> 'a atomic_loc @ local
|}]

(* This is allowed because mutable implies global *)
let regular_field_local (t : _ atomic @ local) = t.contents
[%%expect.type {|
val regular_field_local : 'a atomic @ local -> 'a
|}]


let contents_loc_escape (t @ local) = [%atomic.loc t.contents]
[%%expect.error {|
Line 1, characters 38-62:
1 | let contents_loc_escape (t @ local) = [%atomic.loc t.contents]
                                          ^^^^^^^^^^^^^^^^^^^^^^^^
Error: This value is "local" to the parent region
       but is expected to be "global" because it is an allocation
         which is expected to be "local" to the parent region or "global"
         because it is a function return value.
         Hint: Use exclave_ to return a local value.
|}]
[%%expect.type {|
|}]


let contents_can't_escape_by_mode_crossing
  : int atomic @ local -> int atomic_loc @ global
= fun t -> [%atomic.loc t.contents]
[%%expect.error {|
Line 3, characters 11-35:
3 | = fun t -> [%atomic.loc t.contents]
               ^^^^^^^^^^^^^^^^^^^^^^^^
Error: This value is "local" to the parent region but is expected to be "global".
|}]
[%%expect.type {|
|}]
