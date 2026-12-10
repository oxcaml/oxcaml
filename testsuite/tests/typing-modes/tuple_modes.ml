(* TEST
    oxpect;
*)

(* Test the tricky business of tuple_modes *)

let use_global : 'a @ global -> unit = fun _ -> ()
let use_global_product : ('a : value & value). 'a @ global -> unit = fun _ -> ()
let use_local : 'a @ local -> unit = fun _ -> ()
let use_local_product : ('a : value & value). 'a @ local -> unit = fun _ -> ()
[%%expect.type {|
val use_local_product : ('a : value & value). 'a @ local -> unit
|}]

let f x =
    let (_, x) : _ =
      42, stack_ (Some x)
    in
    x
  ;;
[%%expect.error {|
File "_", line 4, characters 4-5:
Error: This value is local
         because it is an element of the tuple at file "<phrase_4>", line 2, characters 6-25
         which is local
         because it is a tuple that contains the expression at file "<phrase_4>", line 2, characters 10-25
         which is local because it is stack_-allocated.
       However, the highlighted expression is expected to be local to the parent region or global
         because it is a function return value.
         Hint: Use exclave_ to return a local value.
|}]
[%%expect.type {|
|}]

let f x =
    let #(_, x) : _ =
      #(42, stack_ (Some x))
    in
    x
  ;;
[%%expect.error {|
File "_", line 4, characters 4-5:
Error: This value is local
         because it is an element of the tuple at file "<phrase_5>", line 2, characters 6-28
         which is local
         because it is a tuple that contains the expression at file "<phrase_5>", line 2, characters 12-27
         which is local because it is stack_-allocated.
       However, the highlighted expression is expected to be local to the parent region or global
         because it is a function return value.
         Hint: Use exclave_ to return a local value.
|}]
[%%expect.type {|
|}]

let f e0 (e1 @ local) =
    match e0, e1 with
    | x0, x1 -> use_global x0; use_local x1; ()
[%%expect.type {|
val f : 'a -> ('b @ local -> unit) @ local
|}]

let f e0 (e1 @ local) =
    match #(e0, e1) with
    | #(x0, x1) -> use_global x0; use_local x1; ()
[%%expect.type {|
val f : 'a -> ('b @ local -> unit) @ local
|}]

let f e0 (e1 @ local) =
    match e0, e1 with
    | x0, x1 -> use_global x0; use_global x1; ()
[%%expect.error {|
File "_", line 2, characters 42-44:
Error: This value is local to the parent region but is expected to be global.
|}]
[%%expect.type {|
|}]

let f e0 (e1 @ local) =
    match #(e0, e1) with
    | #(x0, x1) -> use_global x0; use_global x1; ()
[%%expect.error {|
File "_", line 2, characters 45-47:
Error: This value is local to the parent region but is expected to be global.
|}]
[%%expect.type {|
|}]

let f e0 (e1 @ local) =
    match e0, e1 with
    | x0, x1 when x0 = x1 -> use_global x0; use_local x1; ()
    | x -> use_global x; ()
[%%expect.error {|
File "_", line 3, characters 22-23:
Error: This value is local
         because it is allocated at file "<phrase_10>", line 1, characters 10-16 containing data
         which is local to the parent region
         because it is a tuple that contains the expression at file "<phrase_10>", line 1, characters 14-16
         which is local to the parent region.
       However, the highlighted expression is expected to be global.
|}]
[%%expect.type {|
|}]

let f e0 (e1 @ local) =
    match #(e0, e1) with
    | #(x0, x1) when x0 = x1 -> use_global x0; use_local x1; ()
    | x -> use_global_product x; ()
[%%expect.error {|
File "_", line 3, characters 30-31:
Error: This value is local to the parent region
         because it is a tuple that contains the expression at file "<phrase_11>", line 1, characters 16-18
         which is local to the parent region.
       However, the highlighted expression is expected to be global.
|}]
[%%expect.type {|
|}]


let f e0 (e1 @ local) =
    match e0, e1 with
    | x0, x1 when x0 = x1 -> use_global x0; use_local x1; ()
    | x -> use_local x; ()
[%%expect.type {|
val f : 'a -> ('a @ local -> unit) @ local
|}]

let f e0 (e1 @ local) =
    match #(e0, e1) with
    | #(x0, x1) when x0 = x1 -> use_global x0; use_local x1; ()
    | x -> use_local_product x; ()
[%%expect.type {|
val f : 'a -> ('a @ local -> unit) @ local
|}]

(* we can return [e1], because it's regional. We can't return [x] (or its
   component) because [x] is allocated in the current region.  But when there is
   no allocation, as in the unboxed version just below, this is allowed.  *)
let f e0 (e1 @ local) =
    match e0, e1 with
    | x0, x1 when x0 = x1 -> use_global x0; use_local x1; e1
    | x -> use_local x; let (x0, x1) = x in x0
[%%expect.error {|
File "_", line 3, characters 44-46:
Error: This value is local
         because it is an element of the tuple at file "<phrase_14>", line 3, characters 39-40
         which is local
         because it is allocated at file "<phrase_14>", line 1, characters 10-16 containing data
         which is local to the parent region
         because it is a tuple that contains the expression at file "<phrase_14>", line 1, characters 14-16
         which is local to the parent region.
       However, the highlighted expression is expected to be local to the parent region or global
         because it is a function return value.
         Hint: Use exclave_ to return a local value.
|}]
[%%expect.type {|
|}]

let f e0 (e1 @ local) =
    match #(e0, e1) with
    | #(x0, x1) when x0 = x1 -> use_global x0; use_local x1; e1
    | x -> use_local_product x; let #(x0, x1) = x in x0
[%%expect.type {|
val f : 'a -> ('a @ local -> 'a @ local) @ local
|}]

(* The value being matched upon is [local] in one branch, so the match result is
   [local]. *)
let f b e0 (e1 @ local) (e @ local)=
    match if b then e0, e1 else e with
    | x0, x1 -> use_global x0; use_local x1; ()
[%%expect.error {|
File "_", line 2, characters 27-29:
Error: This value is local to the parent region
         because it is an element of the tuple at file "<phrase_16>", line 1, characters 32-33
         which is local to the parent region.
       However, the highlighted expression is expected to be global.
|}]
[%%expect.type {|
|}]

let f b e0 (e1 @ local) (e @ local)=
    match if b then #(e0, e1) else e with
    | #(x0, x1) -> use_global x0; use_local x1; ()
[%%expect.error {|
File "_", line 2, characters 30-32:
Error: This value is local to the parent region
         because it is an element of the tuple at file "<phrase_17>", line 1, characters 35-36
         which is local to the parent region.
       However, the highlighted expression is expected to be global.
|}]
[%%expect.type {|
|}]

let f b e0 (e1 @ local) e2 e3 =
    match if b then e0, e1 else e2, e3 with
    | x0, x1 -> use_global x0; use_local x1; ()
[%%expect.type {|
val f : bool -> ('a -> 'b @ local -> 'a -> 'b -> unit) @ local
|}]

let f b e0 (e1 @ local) e2 e3 =
    match if b then #(e0, e1) else #(e2, e3) with
    | #(x0, x1) -> use_global x0; use_local x1; ()
[%%expect.type {|
val f : bool -> 'a -> 'b @ local -> 'a -> 'b -> unit
|}]

let f b e0 (e1 @ local) e2 e3 =
    match if b then e0, e1 else e2, e3 with
    | x0, x1 -> use_global x0; use_global x1; ()
[%%expect.error {|
File "_", line 2, characters 42-44:
Error: This value is local to the parent region but is expected to be global.
|}]
[%%expect.type {|
|}]

let f b e0 (e1 @ local) e2 e3 =
    match if b then #(e0, e1) else #(e2, e3) with
    | #(x0, x1) -> use_global x0; use_global x1; ()
[%%expect.error {|
File "_", line 2, characters 45-47:
Error: This value is local to the parent region but is expected to be global.
|}]
[%%expect.type {|
|}]

(* An unboxed tuple is not an allocation, but a regular tuple is *)
let f_unboxed_tuple (a @ local) (b @ local) =
  let t = #(a, b) in
  let #(a', _) = t in
  a'
[%%expect.type {|
val f_unboxed_tuple : 'a @ local -> 'b @ local -> 'a @ local
|}]

let f_boxed_tuple (a @ local) (b @ local) =
  let t = (a, b) in
  let (a', _) = t in
  a'
[%%expect.error {|
File "_", line 3, characters 2-4:
Error: This value is local
         because it is an element of the tuple at file "<phrase_23>", line 2, characters 16-17
         which is local
         because it is allocated at file "<phrase_23>", line 1, characters 10-16 containing data
         which is local to the parent region
         because it is a tuple that contains the expression at file "<phrase_23>", line 1, characters 11-12
         which is local to the parent region.
       However, the highlighted expression is expected to be local to the parent region or global
         because it is a function return value.
         Hint: Use exclave_ to return a local value.
|}]
[%%expect.type {|
|}]
