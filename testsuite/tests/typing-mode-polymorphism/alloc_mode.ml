(* TEST
 flags += "-dlambda -extension mode_polymorphism_alpha -extension mode_polymorphism_printing";
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

(* MUTABLE RECORD FIELDS *)

(* If mutating a record field can be done on both local and global
  records, it must be compiled to caml_modify_local.
  Only when the record is always global can be compiled as caml_modify *)

type 'a myref = { mutable i : 'a }
[%%expect.type {|
type 'a myref = { mutable i : 'a; }
|}]

(* Must be [setfield_ptr(maybe-stack)] *)
let foo r x = r.i <- x
[%%expect.lambda {|
foo = (function {nlocal = 2} r x : int (setfield_ptr 0 r x))
|}]
[%%expect.type {|
val foo :
  'a myref @ [< corrupted write] ->
  'a @ [< global many uncontended forkable unyielding read_write] ->
  unit @ 'm
|}]

let foo (r @ local) x = r.i <- x
[%%expect.lambda {|
foo = (function {nlocal = 2} r[L] x : int (setfield_ptr(maybe-stack) 0 r x))
|}]
[%%expect.type {|
val foo :
  'a myref @ [< corrupted write > local] ->
  'a @ [< global many uncontended forkable unyielding read_write] ->
  unit @ 'm
|}]

(* Can be [setfield_ptr] *)
let foo (r @ global) x = r.i <- x
[%%expect.lambda {|
foo = (function {nlocal = 2} r x : int (setfield_ptr 0 r x))
|}]
[%%expect.type {|
val foo :
  'a myref @ [< past('m) & global corrupted write] ->
  ('a @ [< global many uncontended forkable unyielding read_write] ->
   unit @ 'n) @ [> past('m) mod many forkable unyielding | local corruptible writing]
|}]

let foo () =
  let r = { i = "bar" } in
  let store r = r.i <- "foobar" in
  fun () -> store r
[%%expect.lambda {|
foo =
  (function {nlocal = 0} param[value<int>]
    (let
      (r = (makemutable 0 (*) "bar")
       store = (function {nlocal = 0} r : int (setfield_ptr 0 r "foobar")))
      (function {nlocal = 0} param[value<int>] : int (apply store r))))
|}]
[%%expect.type {|
val foo : unit @ 'm -> unit @ 'n -> unit @ [> dynamic]
|}]

let foo () =
  let r @ local = { i = "bar" } in
  let store r = r.i <- "foobar" in
  store
[%%expect.warn {|
Line 2, characters 6-7:
2 |   let r @ local = { i = "bar" } in
          ^
Warning 26 [unused-var]: unused variable "r".
|}]
[%%expect.lambda {|
foo =
  (function {nlocal = 0} param[value<int>]
    (region
      (let (r =mut "bar")
        (function {nlocal = 0} r : int (setfield_ptr 0 r "foobar")))))
|}]
[%%expect.type {|
val foo : unit @ 'm -> string myref @ [< corrupted write] -> unit @ 'n
|}]

let foo () =
  let r @ global = { i = "bar" } in
  let store r = r.i <- "foobar" in
  fun () -> store r
[%%expect.lambda {|
foo =
  (function {nlocal = 0} param[value<int>]
    (let
      (r = (makemutable 0 (*) "bar")
       store = (function {nlocal = 0} r : int (setfield_ptr 0 r "foobar")))
      (function {nlocal = 0} param[value<int>] : int (apply store r))))
|}]
[%%expect.type {|
val foo : unit @ 'm -> unit @ 'n -> unit @ [> dynamic]
|}]


(* FUNCTIONS *)

(* In order to soundly choose the allocation of a return value, functions default
  to global returns, unless a return is explicitly set to local, in which case it must
  be always local.

  The following tests assert the locality of returned functions *)

let fst x = fun y -> x
[%%expect.lambda {|
fst = (function {nlocal = 0} x? (function {nlocal = 1} y[L]? x))
|}]
[%%expect.type {|
val fst : 'a @ [< 'm & global] -> 'b @ 'n -> 'a @ [> 'm]
|}]

let fst' x y = x
[%%expect.lambda {|
fst' = (function {nlocal = 1} x[L]? y[L]? x)
|}]
[%%expect.type {|
val fst' : 'a @ [< 'm & global] -> 'b @ 'n -> 'a @ [> 'm]
|}]

(* if explicitly annotated, the returned function is local [function[L]],
  the inner [x] is returned locally *)
let fst_local (x @ local) = exclave_ fun y -> x
[%%expect.lambda {|
fst_local =
  (function {nlocal = 1} x[L]? : stack (function[L] {nlocal = 1} y[L]? x))
|}]
[%%expect.type {|
val fst_local : 'a @ [< 'm > local] -> 'b @ 'n -> 'a @ [> 'm | local]
|}]

let foo = fst 42
[%%expect.lambda {|
foo = (apply fst 42)
|}]
[%%expect.type {|
val foo : '_weak1 -> int @ [> aliased]
|}]

let foo () =
  exclave_ (fst_local 42)
[%%expect.lambda {|
foo =
  (function {nlocal = 1} param[L][value<int>] : stack
    (apply[L] fst_local 42))
|}]
[%%expect.type {|
val foo : unit @ 'm -> ('a @ 'n -> int @ [> local]) @ [> local dynamic]
|}]


(* YIELDING *)

(* An application is compiled to [apply[yielding]] when the function or any of
  its arguments may be yielding, and to a plain [apply] only when all of them
  are known to be unyielding. *)

let use_yield (_ @ yielding) = ()
let use_unyielding (_ @ unyielding) = ()
let id x = x
[%%expect.lambda {|
use_yield = (function {nlocal = 1} param[L]? : int 0)
use_unyielding = (function {nlocal = 1} param[L]? : int 0)
id = (function {nlocal = 1} x[L]? x)
|}]
[%%expect.type {|
val use_yield : 'a @ [> yielding] -> unit @ 'm
val use_unyielding : 'a @ [< unyielding] -> unit @ 'm
val id : 'a @ [< 'm] -> 'a @ [> 'm]
|}]

(* Toplevel [id] and constant [42] are unyielding: can be plain [apply]. *)
let apply_unyielding () = id 42
[%%expect.lambda {|
apply_unyielding =
  (function {nlocal = 1} param[L][value<int>] : int (apply id 42))
|}]
[%%expect.type {|
val apply_unyielding : unit @ 'm -> int @ [> dynamic]
|}]

(* [x] is yielding, despite [id] being mode-polymorphic: must be
  [apply[yielding]]. *)
let apply_yielding (x @ yielding) = id x
[%%expect.lambda {|
apply_yielding = (function {nlocal = 0} x? (apply[yielding] id x))
|}]
[%%expect.type {|
val apply_yielding :
  'a @ [< 'm & global > yielding] -> 'a @ [> 'm | yielding dynamic]
|}]

(* [f] and [x] have polymorphic modes, so either may be yielding: must be
  [apply[yielding]]. *)
let app f x = f x
[%%expect.lambda {|
app = (function {nlocal = 1} f[L] x[L]? (apply[yielding] f x))
|}]
[%%expect.type {|
val app :
  ('a @ [> 'm] -> 'b @ [< 'n & global]) @ [< global] ->
  'a @ [< 'm] -> 'b @ [> 'n | dynamic]
|}]

(* Both arguments are yielding: must be [apply[yielding]]. *)
let app_yielding (f @ yielding) (x @ yielding) = app f x
[%%expect.lambda {|
app_yielding = (function {nlocal = 1} f[L] x[L]? (apply[yielding] app f x))
|}]
[%%expect.type {|
val app_yielding :
  ('a @ [> 'm | yielding] -> 'b @ [< 'n & global]) @ [< global > yielding] ->
  'a @ [< 'm > yielding] -> 'b @ [> 'n | dynamic]
|}]

(* The value-rec wrapper forwards at the closure's yielding mode, polymorphic
  here: must be [apply[yielding]] (plain in typing-modes/yielding_lambda.ml).
  The direct call [forward (x - 1)] is unyielding: can be plain [apply]. *)
let rec forward =
  let g = fun x -> if x <= 0 then 0 else forward (x - 1) in
  g
[%%expect.type {|
val forward :
  int @ [< many uncontended read_write > dynamic] ->
  int @ [< global > dynamic]
|}]

(* Same wrapper, but closing over the yielding [y]: all calls must be
  [apply[yielding]]. *)
let forward_yielding (y @ yielding) =
  let rec f =
    let g = fun x -> use_yield y; if x <= 0 then 0 else f (x - 1) in
    g
  in
  f
[%%expect.lambda {|
forward_yielding =
  (function {nlocal = 0} y?
    (let (letrec_function_context =? (caml_alloc_dummy 1))
      (letrec
        (f
           (function {nlocal = 1} x[L][value<int>] stub : int
             (apply[yielding] (field_imm 0 letrec_function_context) x)))
        (seq
          (caml_update_dummy letrec_function_context
            (let
              (g =
                 (function {nlocal = 1} x[L][value<int>] : int
                   (seq (apply[yielding] use_yield y)
                     (if (%int_lessequal x 0) 0
                       (apply[yielding] f (%int_sub x 1))))))
              (makeblock 0 g)))
          f))))
|}]
[%%expect.type {|
val forward_yielding :
  'a @ [< global many > yielding] ->
  int @ [< many uncontended read_write > dynamic] ->
  int @ [< global > dynamic]
|}]

(* A first-class primitive's synthesized application ([Id_prim]) uses its
  declared parameter modes, unyielding by default: can be plain [apply]. *)
external revapply : 'a -> ('a -> 'b) -> 'b = "%revapply"
let pipe = revapply
[%%expect.lambda {|
pipe = (function {nlocal = 0} prim prim stub (apply prim prim))
|}]
[%%expect.type {|
external revapply : 'a -> ('a -> 'b) -> 'b = "%revapply"
val pipe : 'a -> ('a -> 'b) -> 'b
|}]
