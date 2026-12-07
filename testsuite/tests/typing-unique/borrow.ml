(* TEST
  oxpect;
*)
[@@@oxpect.stop_after "lambda"]

let unique_use (_x @ local unique) = ()
[%%expect.type {|
val unique_use : 'a @ local unique -> unit
|}]

let global_aliased_use : 'a -> unit = fun _ -> ()
[%%expect.type {|
val global_aliased_use : 'a -> unit
|}]

let local_aliased_use (a @ local) = ()
[%%expect.type {|
val local_aliased_use : 'a @ local -> unit
|}]

let unique_aliased_use (x @ local unique) (y @ local) = ()
[%%expect.type {|
val unique_aliased_use : 'a @ local unique -> ('b @ local -> unit) @ local
|}]

let aliased_unique_use (x @ local) (y @ local unique) = ()
[%%expect.type {|
val aliased_unique_use : 'a @ local -> 'b @ local unique -> unit
|}]

let aliased_aliased_use (x @ local) (y @ local) = ()
[%%expect.type {|
val aliased_aliased_use : 'a @ local -> 'b @ local -> unit
|}]

let local_returning (x @ local) = [%exclave] x
[%%expect.type {|
val local_returning : 'a @ local -> 'a @ local
|}]

(* Cannot borrow at top level let *)
let x = borrow_ "hello"
[%%expect.error {|
Line 1, characters 8-23:
1 | let x = borrow_ "hello"
            ^^^^^^^^^^^^^^^
Error: The borrow_ operator must appear directly in a valid borrowing context:
       - As an argument to a function application
       - On the right-hand side of a let binding
       - As the scrutinee of a pattern match
|}]
[%%expect.type {|
|}]

let foo () =
  let (y @ unique) = "hello" in
  let x = borrow_ y in
  unique_use y
[%%expect.error {|
Line 4, characters 13-14:
4 |   unique_use y
                 ^
Error: This value is used as "unique" here, but it is being borrowed.
Line 3, characters 10-19:
3 |   let x = borrow_ y in
              ^^^^^^^^^
  The value is being borrowed
Lines 3-4, characters 2-14:
3 | ..let x = borrow_ y in
4 |   unique_use y
  during this borrow context
|}]
[%%expect.warn {|
Line 3, characters 6-7:
3 |   let x = borrow_ y in
          ^
Warning 26 [unused-var]: unused variable "x".
|}]
[%%expect.type {|
|}]



(* CR-someday zqian: support non-shallow borrowing *)
let foo () =
  let (y @ unique) = "hello" in
  let y0, y1 = borrow_ y, borrow_ y in
  ()
[%%expect.error {|
Line 3, characters 15-24:
3 |   let y0, y1 = borrow_ y, borrow_ y in
                   ^^^^^^^^^
Error: The borrow_ operator must appear directly in a valid borrowing context:
       - As an argument to a function application
       - On the right-hand side of a let binding
       - As the scrutinee of a pattern match
|}]
[%%expect.warn {|
Line 3, characters 6-8:
3 |   let y0, y1 = borrow_ y, borrow_ y in
          ^^
Warning 26 [unused-var]: unused variable "y0".

Line 3, characters 10-12:
3 |   let y0, y1 = borrow_ y, borrow_ y in
              ^^
Warning 26 [unused-var]: unused variable "y1".
|}]
[%%expect.type {|
|}]

(* the uniqueness analysis might pair a borrow with a borrowing context wider
   than what's actually checked by typecore. This is sound.

   In the following example, typecore guarantees that [x'] doesn't escape the for-loop.
   But uniqueness analysis will assume that [x'] doesn't escape the outer region
   (which is a weaker assumption than what can be provided by typecore). *)
let foo () =
  let y = "hello" in
  let x = borrow_ y in
  for _ = 0 to 10 do
    let (), x' = (), borrow_ y in
    ()
  done
[%%expect.warn {|
Line 3, characters 6-7:
3 |   let x = borrow_ y in
          ^
Warning 26 [unused-var]: unused variable "x".
|}]
[%%expect.type {|
val foo : unit -> unit
|}]

(* borrowed values are aliased and cannot be used as unique *)
let foo () =
  let (y @ unique) = "hello" in
  unique_use (borrow_ y);
  ()
[%%expect.error {|
Line 3, characters 13-24:
3 |   unique_use (borrow_ y);
                 ^^^^^^^^^^^
Error: This value is "aliased" because it is borrowed,
       but it is expected to be "unique".
|}]
[%%expect.type {|
|}]

(* borrowed values are local and cannot escape *)
let foo () =
  let x = "hello" in
  global_aliased_use (borrow_ x);
  ()
[%%expect.error {|
Line 3, characters 21-32:
3 |   global_aliased_use (borrow_ x);
                         ^^^^^^^^^^^
Error: This value is "local" because it is borrowed.
       However, the highlighted expression is expected to be "global".
|}]
[%%expect.warn {|
Line 2, characters 6-7:
2 |   let x = "hello" in
          ^
Warning 26 [unused-var]: unused variable "x".
|}]
[%%expect.type {|
|}]

(* borrowed values are local and cannot escape *)
let foo () =
  let _ =
    let x = "hello" in
    let y = borrow_ x in
    y
  in
  ()
[%%expect.error {|
Line 5, characters 4-5:
5 |     y
        ^
Error: This value is "local" because it is borrowed.
       However, the highlighted expression is expected to be "local" to the parent region or "global"
         because it escapes the borrow region at lines 4-5, characters 4-5.
|}]
[%%expect.type {|
|}]

(* In the borrow region, you are not allowed to use the original value uniquely *)

let foo () =
  let x = "hello" in
  let y = borrow_ x in
  unique_use x;
  ()
[%%expect.error {|
Line 4, characters 13-14:
4 |   unique_use x;
                 ^
Error: This value is used as "unique" here, but it is being borrowed.
Line 3, characters 10-19:
3 |   let y = borrow_ x in
              ^^^^^^^^^
  The value is being borrowed
Lines 3-5, characters 2-4:
3 | ..let y = borrow_ x in
4 |   unique_use x;
5 |   ()
  during this borrow context
|}]
[%%expect.warn {|
Line 3, characters 6-7:
3 |   let y = borrow_ x in
          ^
Warning 26 [unused-var]: unused variable "y".
|}]
[%%expect.type {|
|}]

(* borrowing is still counted even if you don't bind the borrowed value *)
let foo () =
  let x = "hello" in
  let _ = borrow_ x in
  unique_use x;
  ()
[%%expect.error {|
Line 4, characters 13-14:
4 |   unique_use x;
                 ^
Error: This value is used as "unique" here, but it is being borrowed.
Line 3, characters 10-19:
3 |   let _ = borrow_ x in
              ^^^^^^^^^
  The value is being borrowed
Lines 3-5, characters 2-4:
3 | ..let _ = borrow_ x in
4 |   unique_use x;
5 |   ()
  during this borrow context
|}]
[%%expect.type {|
|}]

(* In the borrow region, you can use the original value as aliased *)
let foo () =
  let x = "hello" in
  let _y = borrow_ x in
  global_aliased_use x;
  ()
[%%expect.warn {|
Line 4, characters 21-22:
4 |   global_aliased_use x;
                         ^
Warning 216 [use-during-borrowing]: This value is used while being borrowed.
|}]
[%%expect.type {|
val foo : unit -> unit
|}]

(* local_aliased_use is not recognized as borrow *)
let foo () =
  let x = "hello" in
  let _y = borrow_ x in
  local_aliased_use x;
  ()
[%%expect.warn {|
Line 4, characters 20-21:
4 |   local_aliased_use x;
                        ^
Warning 216 [use-during-borrowing]: This value is used while being borrowed.
|}]
[%%expect.type {|
val foo : unit -> unit
|}]


(* But that aliased usage ruins the borrowing, so you can't uniquely use the
   value even after the borrow region. *)
let foo () =
  let x = "hello" in
  (let y = borrow_ x in
  global_aliased_use x);
  unique_use x;
  ()
[%%expect.warn {|
Line 4, characters 21-22:
4 |   global_aliased_use x);
                         ^
Warning 216 [use-during-borrowing]: This value is used while being borrowed.

Line 3, characters 7-8:
3 |   (let y = borrow_ x in
           ^
Warning 26 [unused-var]: unused variable "y".
|}]
[%%expect.error {|
Line 5, characters 13-14:
5 |   unique_use x;
                 ^
Error: This value is used here as unique,
       but it has already been used while being borrowed at:
Line 4, characters 21-22:
4 |   global_aliased_use x);
                         ^

|}]
[%%expect.type {|
|}]

(* Typical usage - borrowed followed by unique is ok. *)
let foo () =
  let x = "hello" in
  (let y = borrow_ x in
  local_aliased_use y);
  unique_use x
[%%expect.type {|
val foo : unit -> unit
|}]


(* nested borrowing - two regions below,
z cannot escape its region
*)
let foo () =
  let x = "hello" in
  let y = borrow_ x in
  (let z = borrow_ y in z)
[%%expect.error {|
Line 4, characters 24-25:
4 |   (let z = borrow_ y in z)
                            ^
Error: This value is "local" because it is borrowed.
       However, the highlighted expression is expected to be "global".
|}]
[%%expect.type {|
|}]

let foo () =
  let x = "hello" in
  let y = borrow_ x in
  (let z = borrow_ x in ());
  local_aliased_use y
[%%expect.warn {|
Line 4, characters 7-8:
4 |   (let z = borrow_ x in ());
           ^
Warning 26 [unused-var]: unused variable "z".
|}]
[%%expect.type {|
val foo : unit -> unit
|}]

let foo () =
  let x = "hello" in
  let y = borrow_ x in
  (let z = borrow_ x in ());
  unique_use x
[%%expect.error {|
Line 5, characters 13-14:
5 |   unique_use x
                 ^
Error: This value is used as "unique" here, but it is being borrowed.
Line 3, characters 10-19:
3 |   let y = borrow_ x in
              ^^^^^^^^^
  The value is being borrowed
Lines 3-5, characters 2-14:
3 | ..let y = borrow_ x in
4 |   (let z = borrow_ x in ());
5 |   unique_use x
  during this borrow context
|}]
[%%expect.warn {|
Line 3, characters 6-7:
3 |   let y = borrow_ x in
          ^
Warning 26 [unused-var]: unused variable "y".

Line 4, characters 7-8:
4 |   (let z = borrow_ x in ());
           ^
Warning 26 [unused-var]: unused variable "z".
|}]
[%%expect.type {|
|}]

let foo () =
  let x = "hello" in
  (let y = borrow_ x in
  (let z = borrow_ x in ()));
  unique_use x
[%%expect.warn {|
Line 3, characters 7-8:
3 |   (let y = borrow_ x in
           ^
Warning 26 [unused-var]: unused variable "y".

Line 4, characters 7-8:
4 |   (let z = borrow_ x in ()));
           ^
Warning 26 [unused-var]: unused variable "z".
|}]
[%%expect.type {|
val foo : unit -> unit
|}]



(* CR-someday zqian: the following should be allowed by finer regionality *)
let foo () =
  let x = "hello" in
  let y = borrow_ x in
  ignore (let z = borrow_ y in y)
[%%expect.error {|
Line 4, characters 31-32:
4 |   ignore (let z = borrow_ y in y)
                                   ^
Error: This value is "local" to the parent region but is expected to be "global".
|}]
[%%expect.warn {|
Line 4, characters 14-15:
4 |   ignore (let z = borrow_ y in y)
                  ^
Warning 26 [unused-var]: unused variable "z".
|}]
[%%expect.type {|
|}]

(* CR-someday zqian: the following should be allowed by distinguishing stack region and ghost region *)
let foo () =
  let x = "hello" in
  let _t =
    let y = borrow_ x in
    stack_ (42, 24)
  in
  ()
[%%expect.error {|
Line 5, characters 4-19:
5 |     stack_ (42, 24)
        ^^^^^^^^^^^^^^^
Error: This value is "local" because it is "stack_"-allocated.
       However, the highlighted expression is expected to be "local" to the parent region or "global"
         because it escapes the borrow region at lines 4-5, characters 4-19.
|}]
[%%expect.warn {|
Line 4, characters 8-9:
4 |     let y = borrow_ x in
            ^
Warning 26 [unused-var]: unused variable "y".
|}]
[%%expect.type {|
|}]

(* Borrowing in Texp_match/Texp_apply/Texp_let are very similar,
   there is no need to duplicate every test for each of them.
   Below we only test the common cases. *)

(* borrowed values are aliased and cannot be used as unique *)
let foo () =
  let y = "hello" in
  match borrow_ y with
  | x -> ignore (unique_use x)
[%%expect.error {|
Line 3, characters 8-17:
3 |   match borrow_ y with
            ^^^^^^^^^
Error: This value is "aliased" because it is borrowed,
       but it is expected to be "unique".
|}]
[%%expect.type {|
|}]

(* borrowed values are local and cannot escape *)
let foo () =
  let (y @ unique) = "hello" in
  match borrow_ y with
  | x -> ignore (global_aliased_use x)
[%%expect.error {|
Line 4, characters 36-37:
4 |   | x -> ignore (global_aliased_use x)
                                        ^
Error: This value is "local" because it is borrowed.
       However, the highlighted expression is expected to be "global".
|}]
[%%expect.type {|
|}]

(* During borrowing, you are not allowed to use the original value uniquely *)
let foo () =
  let x = "hello" in
  match borrow_ x with
  | _y -> ignore (unique_use x)
[%%expect.error {|
Line 4, characters 29-30:
4 |   | _y -> ignore (unique_use x)
                                 ^
Error: This value is used as "unique" here, but it is being borrowed.
Line 3, characters 8-17:
3 |   match borrow_ x with
            ^^^^^^^^^
  The value is being borrowed
Lines 3-4, characters 2-31:
3 | ..match borrow_ x with
4 |   | _y -> ignore (unique_use x)
  during this borrow context
|}]
[%%expect.type {|
|}]


(* Due to our implementation, borrowing is still counted even if you don't
really bind the borrowed value *)
let foo () =
  let x = "hello" in
  match borrow_ x with
  | _ -> ignore (unique_use x)

[%%expect.error {|
Line 4, characters 28-29:
4 |   | _ -> ignore (unique_use x)
                                ^
Error: This value is used as "unique" here, but it is being borrowed.
Line 3, characters 8-17:
3 |   match borrow_ x with
            ^^^^^^^^^
  The value is being borrowed
Lines 3-4, characters 2-30:
3 | ..match borrow_ x with
4 |   | _ -> ignore (unique_use x)
  during this borrow context
|}]
[%%expect.type {|
|}]

(* but aliased use is fine *)
let foo () =
  let x = "hello" in
  match borrow_ x with
  | _ -> ignore (global_aliased_use x)
[%%expect.warn {|
Line 4, characters 36-37:
4 |   | _ -> ignore (global_aliased_use x)
                                        ^
Warning 216 [use-during-borrowing]: This value is used while being borrowed.
|}]
[%%expect.type {|
val foo : unit -> unit
|}]

(* Moreover, that aliased use will clash with later unique use *)
let foo () =
  let x = "hello" in
  (match borrow_ x with
  | _ -> global_aliased_use x
  );
  ignore (unique_use x)
[%%expect.warn {|
Line 4, characters 28-29:
4 |   | _ -> global_aliased_use x
                                ^
Warning 216 [use-during-borrowing]: This value is used while being borrowed.
|}]
[%%expect.error {|
Line 6, characters 21-22:
6 |   ignore (unique_use x)
                         ^
Error: This value is used here as unique,
       but it has already been used while being borrowed at:
Line 4, characters 28-29:
4 |   | _ -> global_aliased_use x
                                ^

|}]
[%%expect.type {|
|}]

(* function application borrowing *)

(* You can't use x uniquely after aliased usage *)
let foo () =
  let (x @ unique) = "hello" in
  global_aliased_use x;
  unique_use x;
  ()
[%%expect.error {|
Line 4, characters 13-14:
4 |   unique_use x;
                 ^
Error: This value is used here as unique, but it has already been used at:
Line 3, characters 21-22:
3 |   global_aliased_use x;
                         ^

|}]
[%%expect.type {|
|}]

(* unless if you borrow it *)
let foo () =
  let (x @ unique) = "hello" in
  local_aliased_use (borrow_ x);
  unique_use x;
  ()
[%%expect.type {|
val foo : unit -> unit
|}]

(* borrow after unique usage is bad *)
let foo () =
  let (x @ unique) = "hello" in
  unique_use x;
  local_aliased_use (borrow_ x);
  ()
[%%expect.error {|
Line 4, characters 20-31:
4 |   local_aliased_use (borrow_ x);
                        ^^^^^^^^^^^
Error: This value is borrowed here,
       but it has already been used as unique at:
Line 3, characters 13-14:
3 |   unique_use x;
                 ^

|}]
[%%expect.type {|
|}]

(* multiple borrowing is fine *)
let foo () =
  let (x @ unique) = "hello" in
  aliased_aliased_use (borrow_ x) (borrow_ x);
  unique_use x;
  ()
[%%expect.type {|
val foo : unit -> unit
|}]

(* but you need to borrow both of course *)
let foo () =
  let (x @ unique) = "hello" in
  aliased_aliased_use (borrow_ x) x;
  unique_use x;
  ()
[%%expect.warn {|
Line 3, characters 34-35:
3 |   aliased_aliased_use (borrow_ x) x;
                                      ^
Warning 216 [use-during-borrowing]: This value is used while being borrowed.
|}]
[%%expect.error {|
Line 4, characters 13-14:
4 |   unique_use x;
                 ^
Error: This value is used here as unique,
       but it has already been used while being borrowed at:
Line 3, characters 34-35:
3 |   aliased_aliased_use (borrow_ x) x;
                                      ^

|}]
[%%expect.type {|
|}]

let foo () =
  let (x @ unique) = "hello" in
  local_aliased_use (borrow_ (global_aliased_use x));
  unique_use x;
  ()
[%%expect.error {|
Line 4, characters 13-14:
4 |   unique_use x;
                 ^
Error: This value is used here as unique, but it has already been used at:
Line 3, characters 49-50:
3 |   local_aliased_use (borrow_ (global_aliased_use x));
                                                     ^

|}]
[%%expect.type {|
|}]

(* borrowed values are aliased *)
let foo () =
  let (x @ unique) = "hello" in
  unique_use (borrow_ x);
  ()
[%%expect.error {|
Line 3, characters 13-24:
3 |   unique_use (borrow_ x);
                 ^^^^^^^^^^^
Error: This value is "aliased" because it is borrowed,
       but it is expected to be "unique".
|}]
[%%expect.type {|
|}]

(* borrowed values are local and cannot escape *)
let foo () =
  let (x @ unique) = "hello" in
  global_aliased_use (borrow_ x);
  ()
[%%expect.error {|
Line 3, characters 21-32:
3 |   global_aliased_use (borrow_ x);
                         ^^^^^^^^^^^
Error: This value is "local" because it is borrowed.
       However, the highlighted expression is expected to be "global".
|}]
[%%expect.warn {|
Line 2, characters 7-8:
2 |   let (x @ unique) = "hello" in
           ^
Warning 26 [unused-var]: unused variable "x".
|}]
[%%expect.type {|
|}]

(* CR-soon zqian: The following should pass, once we distinguish stack region
and ghost region, and allow functions to have "stack" as return mode. *)
let foo () =
  let (x @ unique) = "hello" in
  local_returning (borrow_ x);
  ()
[%%expect.error {|
Line 3, characters 2-29:
3 |   local_returning (borrow_ x);
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This value is "local"
       but is expected to be "local" to the parent region or "global"
         because it escapes the borrow region at line 3, characters 2-29.
|}]
[%%expect.type {|
|}]

let foo () =
  let (x @ unique) = "hello" in
  aliased_unique_use (borrow_ x) x;
  ()
[%%expect.error {|
Line 3, characters 33-34:
3 |   aliased_unique_use (borrow_ x) x;
                                     ^
Error: This value is used as "unique" here, but it is being borrowed.
Line 3, characters 21-32:
3 |   aliased_unique_use (borrow_ x) x;
                         ^^^^^^^^^^^
  The value is being borrowed
Line 3, characters 2-34:
3 |   aliased_unique_use (borrow_ x) x;
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  during this borrow context
|}]
[%%expect.type {|
|}]

(* Closing over borrowing *)

(* In the following, [bar] is never called, but it closes over borrowing,
   and thus is also borrowing. *)
let foo () =
  let x = "hello" in
  let bar () =
    let bar' () =
      local_aliased_use (borrow_ x);
      ()
    in
    ()
  in
  unique_use x
[%%expect.error {|
Line 10, characters 13-14:
10 |   unique_use x
                  ^
Error: This value is used here as unique,
       but it has already been borrowed in a closure that might be called later at:
Line 5, characters 24-35:
5 |       local_aliased_use (borrow_ x);
                            ^^^^^^^^^^^

|}]
[%%expect.warn {|
Line 3, characters 6-9:
3 |   let bar () =
          ^^^
Warning 26 [unused-var]: unused variable "bar".

Line 4, characters 8-12:
4 |     let bar' () =
            ^^^^
Warning 26 [unused-var]: unused variable "bar'".
|}]
[%%expect.type {|
|}]

(* Unique use is allowed after leaving the borrow region *)
let foo () =
  let x = "hello" in
  let _z =
    (let _bar () =
      local_aliased_use (borrow_ x);
      ()
     in
    42)
  in
  unique_use x
[%%expect.error {|
Line 10, characters 13-14:
10 |   unique_use x
                  ^
Error: This value is used here as unique,
       but it has already been borrowed in a closure that might be called later at:
Line 5, characters 24-35:
5 |       local_aliased_use (borrow_ x);
                            ^^^^^^^^^^^

|}]
[%%expect.type {|
|}]

(* The function is local *)
(* CR-someday zqian: this should type error *)
let foo () =
  let x = "hello" in
  let bar () =
    local_aliased_use (borrow_ x);
    ()
  in
  ref bar
[%%expect.type {|
val foo : unit -> (unit -> unit) ref
|}]

(* The function is aliased *)
(* CR-someday zqian: this should type error *)
let foo () =
  let x = "hello" in
  let bar () =
    local_aliased_use (borrow_ x);
    ()
  in
  unique_use bar;
  ()
[%%expect.type {|
val foo : unit -> unit
|}]

(* borrowing requiring the original value to be many *)
let foo (x @ once) =
  let y = borrow_ x in
  ()
[%%expect.error {|
Line 2, characters 10-19:
2 |   let y = borrow_ x in
              ^^^^^^^^^
Error: The value is "once" but expected to be "many" because it is to be borrowed.
|}]
[%%expect.warn {|
Line 2, characters 6-7:
2 |   let y = borrow_ x in
          ^
Warning 26 [unused-var]: unused variable "y".
|}]
[%%expect.type {|
|}]

let aliased_local_and_legacy_use (a @ aliased local) () = ();;
let foo () =
  let (x @ unique) = "hello" in
  let f = aliased_local_and_legacy_use (borrow_ x) in
  unique_use x;
  f ();
  ()
[%%expect.error {|
Line 4, characters 10-50:
4 |   let f = aliased_local_and_legacy_use (borrow_ x) in
              ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This value is "local"
       but is expected to be "local" to the parent region or "global"
         because it escapes the borrow region at line 4, characters 10-50.
Hint: This is a partial application
      Adding 1 more argument may make the value non-local
|}]
[%%expect.warn {|
Line 4, characters 6-7:
4 |   let f = aliased_local_and_legacy_use (borrow_ x) in
          ^
Warning 26 [unused-var]: unused variable "f".
|}]
[%%expect.type {|
val aliased_local_and_legacy_use : 'a @ local -> unit -> unit
|}]

let rec foo x =
  let _ = foo (borrow_ x) in
  ()
[%%expect.type {|
val foo : 'a @ local -> unit
|}]

(* id function cannot leak *)
let id (x @ local) = x
let foo x =
  let _ = id (borrow_ x) in
  ()
[%%expect.error {|
Line 3, characters 10-24:
3 |   let _ = id (borrow_ x) in
              ^^^^^^^^^^^^^^
Error: This value is "local"
       but is expected to be "local" to the parent region or "global"
         because it escapes the borrow region at line 3, characters 10-24.
|}]
[%%expect.type {|
val id : 'a @ local -> 'a @ local
|}]

let foo () =
  let _ =
    let y = borrow_ "hello" in
    (fun () -> y)
  in
  ()
[%%expect.error {|
Line 4, characters 15-16:
4 |     (fun () -> y)
                   ^
Error: The value "y" is "local" because it is borrowed.
       However, the value "y" highlighted is expected to be "global"
         because it is used inside the function at line 4, characters 4-17
         which is expected to be "global" because it is an allocation
         which is expected to be "local" to the parent region or "global"
         because it escapes the borrow region at lines 3-4, characters 4-17.
|}]
[%%expect.type {|
|}]

let foo () =
  let x = "foo" in
  let y = "bar" in
  let z1 = borrow_ x in
  (let z2 = borrow_ y in aliased_aliased_use z1 z2);
  unique_aliased_use y z1
[%%expect.type {|
val foo : unit -> unit
|}]

(* Borrowing a field, then using the parent uniquely *)
type r = { f : string }
let foo r =
  let y = borrow_ r.f in
  unique_use r;
  local_aliased_use y
[%%expect.error {|
Line 4, characters 13-14:
4 |   unique_use r;
                 ^
Error: This value is used as "unique" here, but it is being borrowed.
Line 3, characters 10-21:
3 |   let y = borrow_ r.f in
              ^^^^^^^^^^^
  The value is being borrowed
Lines 3-5, characters 2-21:
3 | ..let y = borrow_ r.f in
4 |   unique_use r;
5 |   local_aliased_use y
  during this borrow context
|}]
[%%expect.type {|
type r = { f : string; }
|}]

(* Borrowing a field, then using the parent as aliased *)
let foo r =
  let y = borrow_ r.f in
  global_aliased_use r;
  local_aliased_use y
[%%expect.warn {|
Line 3, characters 21-22:
3 |   global_aliased_use r;
                         ^
Warning 216 [use-during-borrowing]: This value is used while being borrowed.
|}]
[%%expect.type {|
val foo : r -> unit
|}]
