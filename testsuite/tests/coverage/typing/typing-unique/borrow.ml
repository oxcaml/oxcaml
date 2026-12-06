(* TEST
  oxpect;
*)

(* From testsuite/tests/typing-unique/borrow.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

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

let local_returning (x @ local) = [%exclave] x
[%%expect.type {|
val local_returning : 'a @ local -> 'a @ local
|}]

(* Cannot borrow at top level let *)
let x = borrow_ "hello"
[%%expect.error {|
File "_", line 1, characters 8-23:
Error: The borrow_ operator must appear directly in a valid borrowing context:
       - As an argument to a function application
       - On the right-hand side of a let binding
       - As the scrutinee of a pattern match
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
File "_", line 2, characters 6-7:
Warning 26 [unused-var]: unused variable x.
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
File "_", line 2, characters 13-24:
Error: This value is aliased because it is borrowed,
       but it is expected to be unique.
|}]

(* borrowed values are local and cannot escape *)
let foo () =
  let x = "hello" in
  global_aliased_use (borrow_ x);
  ()
[%%expect.warn {|
File "_", line 1, characters 6-7:
Warning 26 [unused-var]: unused variable x.
|}]
[%%expect.error {|
File "_", line 2, characters 21-32:
Error: This value is local because it is borrowed.
       However, the highlighted expression is expected to be global.
|}]

(* But that aliased usage ruins the borrowing, so you can't uniquely use the
   value even after the borrow region. *)
let foo () =
  let x = "hello" in
  (let y = borrow_ x in
  global_aliased_use x);
  unique_use x;
  ()
[%%expect.error {|
File "_", line 4, characters 13-14:
Error: This value is used here as unique,
       but it has already been used while being borrowed at:
File "_", line 3, characters 21-22:
  
|}]
[%%expect.warn {|
File "_", line 3, characters 21-22:
Warning 216 [use-during-borrowing]: This value is used while being borrowed.
File "_", line 2, characters 7-8:
Warning 26 [unused-var]: unused variable y.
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

(* CR-soon zqian: The following should pass, once we distinguish stack region
and ghost region, and allow functions to have "stack" as return mode. *)
let foo () =
  let (x @ unique) = "hello" in
  local_returning (borrow_ x);
  ()
[%%expect.error {|
File "_", line 2, characters 2-29:
Error: This value is local
       but is expected to be local to the parent region or global
         because it escapes the borrow region at file "<phrase_10>", line 2, characters 2-29.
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
[%%expect.warn {|
File "_", line 2, characters 6-9:
Warning 26 [unused-var]: unused variable bar.
File "_", line 3, characters 8-12:
Warning 26 [unused-var]: unused variable bar'.
|}]
[%%expect.error {|
File "_", line 9, characters 13-14:
Error: This value is used here as unique,
       but it has already been borrowed in a closure that might be called later at:
File "_", line 4, characters 24-35:
  
|}]

(* borrowing requiring the original value to be many *)
let foo (x @ once) =
  let y = borrow_ x in
  ()
[%%expect.warn {|
File "_", line 1, characters 6-7:
Warning 26 [unused-var]: unused variable y.
|}]
[%%expect.error {|
File "_", line 1, characters 10-19:
Error: The value is once but expected to be many because it is to be borrowed.
|}]

(* Borrowing a field, then using the parent uniquely *)
type r = { f : string }
[%%expect.type {|
type r = { f : string; }
|}]
let foo r =
  let y = borrow_ r.f in
  unique_use r;
  local_aliased_use y
[%%expect.error {|
File "_", line 2, characters 13-14:
Error: This value is used as unique here, but it is being borrowed.
File "_", line 1, characters 10-21:
  The value is being borrowed
File "_", lines 1-3, characters 2-21:
  during this borrow context
|}]
