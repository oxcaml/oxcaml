(* TEST
   flags = "-dlambda -dno-unique-ids -extension include_functor";
   oxpect;
*)
[@@@oxpect.stop_after "lambda"]

module Yielding : sig
  type t
  val with_ : (t @ yielding -> 'r) -> 'r
end = struct
  type t = unit
  let[@inline never] with_ f = f (() : _ @ yielding)
end
let[@inline never] yield (_ : Yielding.t @ yielding) = ()
let[@inline never] add x y = x + y
[%%expect.lambda {|
Yielding =
  (let (with_ = (function {nlocal = 0} f never_inline (apply[yielding] f 0)))
    (makeblock 0 with_))
yield = (function {nlocal = 0} param never_inline : int 0)
add =
  (function {nlocal = 0} x[value<int>] y[value<int>] never_inline : int
    (%int_add x y))
|}]
[%%expect.type {|
module Yielding : sig type t val with_ : (t @ yielding -> 'r) -> 'r end
val yield : Yielding.t @ yielding -> unit
val add : int -> int -> int
|}]


(* basics *)

let () = Yielding.with_ (fun y ->
  let _ = add 2 2 in
  yield y;
  let _ = add 4 4 in
  ())
(* Note the [yielding] marker only on the call to [yield] *)
[%%expect.lambda {|
*match* =
  (apply (field_imm 0 Yielding)
    (function {nlocal = 0} y : int
      (seq (apply add 2 2) (apply[yielding] yield y) (apply add 4 4) 0)))
|}]
[%%expect.type {|
|}]

(* tailcalls *)

let () = Yielding.with_ (fun y ->
  let _ = add 2 2 in
  yield y[@tail])
(* Note the [yielding] marker only on the call to [yield] *)
[%%expect.lambda {|
*match* =
  (apply (field_imm 0 Yielding)
    (function {nlocal = 0} y : int
      (seq (apply add 2 2) (apply[yielding] yield y))))
|}]
[%%expect.type {|
|}]


let () = Yielding.with_ (fun y ->
  let _ = add 2 2 in
  yield y[@nontail])
(* Note the [yielding] marker only on the call to [yield] *)
[%%expect.lambda {|
*match* =
  (apply (field_imm 0 Yielding)
    (function {nlocal = 0} y : int
      (seq (apply add 2 2) (applynontail[yielding] yield y))))
|}]
[%%expect.type {|
|}]

let (_ : int) = Yielding.with_ (fun y ->
  let _ = add 2 2 in
  yield y;
  add 4 4 [@nontail])
(* Note the [yielding] marker only on the call to [yield] *)
[%%expect.lambda {|
 =
  (apply (field_imm 0 Yielding)
    (function {nlocal = 0} y : int
      (seq (apply add 2 2) (apply[yielding] yield y) (applynontail add 4 4))))
|}]
[%%expect.type {|
- : int
|}]

(* Higher-order functions *)

module List : sig
  val map : ('a -> 'b) @ local -> 'a list -> 'b list
  val init : (int -> 'a) @ local -> int -> 'a list
end = struct
  let rec map f = function
    | [] -> []
    | x :: xs -> f x :: map f xs

  let init f i =
    let rec loop = function
      | 0 -> []
      | i -> f i :: loop (i - 1)
    in
    loop i |> List.rev
  ;;
end
[%%expect.lambda {|
List =
  (letrec
    (map
       (function {nlocal = 2} f[L]
         param[value<
                (consts (0))
                 (non_consts ([0: ?,
                               value<(consts (0)) (non_consts ([0: ?, *]))>]))>]
         : (consts (0))
            (non_consts ([0: ?, value<(consts (0)) (non_consts ([0: ?, *]))>]))
         (if (isint param) 0
           (makeblock 0 (?,value<
                            (consts (0))
                             (non_consts ([0: ?,
                                           value<
                                            (consts (0))
                                             (non_consts ([0: ?, *]))>]))>)
             (apply[yielding] f (field_imm 0 param))
             (apply[yielding] map f (field_imm 1 param))))))
    (let
      (init =
         (function {nlocal = 2} f[L] i[value<int>]
           : (consts (0))
              (non_consts ([0: ?,
                            value<(consts (0)) (non_consts ([0: ?, *]))>]))
           (region
             (letrec
               (loop
                  (function[L] {nlocal = 1} i[value<int>]
                    : (consts (0))
                       (non_consts ([0: ?,
                                     value<
                                      (consts (0)) (non_consts ([0: ?, *]))>]))
                    (if (%int_notequal i 0)
                      (makeblock 0 (?,value<
                                       (consts (0))
                                        (non_consts ([0: ?,
                                                      value<
                                                       (consts (0))
                                                        (non_consts (
                                                        [0: ?, *]))>]))>)
                        (apply[yielding] f i)
                        (apply[yielding] loop (%int_sub i 1)))
                      0)))
               (applytail (field_imm 10 (global Stdlib__List!))
                 (apply[yielding] loop i))))))
      (makeblock 0 map init)))
|}]
[%%expect.type {|
module List :
  sig
    val map : ('a -> 'b) @ local -> 'a list -> 'b list
    val init : (int -> 'a) @ local -> int -> 'a list
  end
|}]

let f (l : int list) =
  Yielding.with_ (fun y ->
    (* CR aspsmith: It would be nice if the first application of List.map were
       also unyielding *)
    let (_ : int list) = List.map (fun x -> x + 7) l in
    List.map (fun x -> yield y; x + 4) l) [@nontail]
[%%expect.lambda {|
f =
  (function {nlocal = 0}
    l[value<
       (consts (0))
        (non_consts ([0: value<int>,
                      value<(consts (0)) (non_consts ([0: value<int>, *]))>]))>]
    : (consts (0))
       (non_consts ([0: value<int>,
                     value<(consts (0)) (non_consts ([0: value<int>, *]))>]))
    (applynontail (field_imm 0 Yielding)
      (function {nlocal = 0} y
        : (consts (0))
           (non_consts ([0: value<int>,
                         value<
                          (consts (0)) (non_consts ([0: value<int>, *]))>]))
        (region
          (seq
            (apply[yielding] (field_imm 0 List)
              (function[L] {nlocal = 1} x[value<int>] : int (%int_add x 7))
              l)
            (applytail[yielding] (field_imm 0 List)
              (function {nlocal = 0} x[value<int>] : int
                (seq (apply[yielding] yield y) (%int_add x 4)))
              l))))))
|}]
[%%expect.type {|
val f : int list -> int list
|}]

(* Local yielding functions *)

let () =
  Yielding.with_ (fun y ->
    let do_yield() = yield y [@nontail] in
    let[@inline never] don't_yield () = Sys.opaque_identity () in
    do_yield();
    don't_yield();
    do_yield();
    ignore (List.init (fun _ -> do_yield ()) 10);
    (* CR aspsmith: It would be nice if the application of List.init here were
       also unyielding *)
    ignore (List.init (fun _ -> don't_yield ()) 10))
[%%expect.lambda {|
*match* =
  (apply (field_imm 0 Yielding)
    (function {nlocal = 0} y : int
      (region
        (let
          (do_yield =
             (function[L] {nlocal = 1} param[value<int>] : int
               (applynontail[yielding] yield y))
           don't_yield =
             (function[L] {nlocal = 1} param[value<int>] never_inline : int
               (opaque 0)))
          (seq (apply[yielding] do_yield 0) (apply don't_yield 0)
            (apply[yielding] do_yield 0)
            (ignore
              (apply[yielding] (field_imm 1 List)
                (function[L] {nlocal = 1} param[value<int>] : int
                  (apply[yielding] do_yield 0))
                10))
            (ignore
              (apply[yielding] (field_imm 1 List)
                (function[L] {nlocal = 1} param[value<int>] : int
                  (apply don't_yield 0))
                10)))))))
|}]
[%%expect.type {|
|}]

(* Demonstrate that lazy values must be yielding (justifying that the implicit
   lazy force generated by lazy pattern matching may always be unyielding) *)
let () =
  Yielding.with_ (fun y ->
    let do_yield () = yield y [@nontail] in
    let lazy_val = lazy (do_yield (); 2 + 2) in
    match lazy_val with
    | lazy n -> assert (n = 4))
[%%expect.error {|
Line 4, characters 25-33:
4 |     let lazy_val = lazy (do_yield (); 2 + 2) in
                             ^^^^^^^^
Error: The value "do_yield" is "yielding"
         because it closes over the value "y" at line 3, characters 28-29
         which is "yielding".
       However, the value "do_yield" highlighted is expected to be "unyielding"
         because it is used inside the lazy expression at line 4, characters 19-44
         which is expected to be "unyielding"
         because lazy expressions always need to be allocated on the heap.
|}]
[%%expect.warn {|
Line 4, characters 8-16:
4 |     let lazy_val = lazy (do_yield (); 2 + 2) in
            ^^^^^^^^
Warning 26 [unused-var]: unused variable "lazy_val".
|}]
[%%expect.type {|
|}]

(* Lazy pattern matching is in fact unyielding *)
let () =
  let lazy_val = lazy (2 + 2) in
  match lazy_val with
  | lazy n -> assert (n = 4)
[%%expect.lambda {|
*match* =
  (let
    (lazy_val =
       (makelazyblock
         (function {nlocal = 0} param[value<int>] (%int_add 2 2)))
     n =?
       (let (tag =a[value<int>] (caml_obj_tag lazy_val))
         (if (%int_equal tag 250) (field_mut 0 lazy_val)
           (if (|| (%int_equal tag 246) (%int_equal tag 244))
             (apply (field_imm 1 (global CamlinternalLazy!))
               (opaque lazy_val) never_inline)
             lazy_val))))
    (if (%eq n 4) 0
      (raise (makeblock 0 (getpredef Assert_failure!!) [0: "" 4 14]))))
|}]
[%%expect.type {|
|}]


(* Recursive modules: the [CamlinternalMod] calls that allocate the module
   placeholder ([init_mod], field 0) and backpatch it ([update_mod], field 1)
   never run user code, so they are unyielding *)
module rec A : sig val f : int -> int end = struct
  let f n = if n <= 0 then 0 else B.g (n - 1)
end
and B : sig val g : int -> int end = struct
  let g n = A.f n
end
[%%expect.type {|
module rec A : sig val f : int -> int end
and B : sig val g : int -> int end
|}]


(* A [let rec] bound to a lazy value that isn't a literal [lazy ...] is
   backpatched through [CamlinternalLazy.indirect] (field 3), which only
   allocates a forwarding block and so is unyielding *)
let f x =
  let rec l = (let v = lazy x in v) in
  l
[%%expect.lambda {|
f =
  (function {nlocal = 0} x
    (let (l =? (caml_alloc_dummy_lazy 0))
      (seq
        (caml_update_dummy_lazy l
          (apply (field_imm 3 (global CamlinternalLazy!))
            (makeforwardblock x)))
        l)))
|}]
[%%expect.type {|
val f : 'a -> 'a lazy_t
|}]


(* Functional object update [{< ... >}] copies the object block via
   [CamlinternalOO.copy], which never runs user code and so is unyielding *)
let o = object
  val x = 1
  method with_x n = {< x = n >}
end
[%%expect.type {|
val o : < with_x : int -> 'a > as 'a
|}]


(* A recursive binding whose definition isn't a literal [fun] -- here
   [let g = fun ... in g] -- is compiled by [Value_rec_compiler] through an
   eta-expanding wrapper [fun x -> <lifted f> x]. The wrapper forwards to [f],
   so its call is unyielding exactly when [f] is; here [f] is unyielding, so
   the apply is unmarked. (This relies on threading the closure's yielding
   mode through [Lambda.lfunction].) *)
let rec f =
  let g = fun x -> if x <= 0 then 0 else f (x - 1) in
  g
[%%expect.type {|
val f : int -> int
|}]

(* With mutual recursion this time *)
let (_ : int) =
  let rec f =
    let g = fun x ->
      if x <= 0
      then 0
      else begin match h with
        | `Foo f -> f (x - 1)
      end in
    g
  and h =
    `Foo (fun x -> f x)
  in
  f 5
[%%expect.type {|
- : int
|}]

(* Mutually recursive functions which are not themselves yielding, but take a
   yielding argument *)
let (_ : int) =
  Yielding.with_ begin fun y ->
    let rec f =
      let g = fun y x ->
        if x <= 0
        then 0
        else begin match h with
          | `Foo f -> f y (x - 1)
        end in
      g
    and h =
      `Foo (fun y x -> f y x)
    in
    f y 5
  end
;;
[%%expect.lambda {|
 =
  (apply (field_imm 0 Yielding)
    (function {nlocal = 0} y : int
      (let
        (letrec_function_context =? (caml_alloc_dummy 1)
         h =? (caml_alloc_dummy 2))
        (letrec
          (f
             (function {nlocal = 2} y? x[value<int>] stub : int
               (apply[yielding] (field_imm 0 letrec_function_context) y x)))
          (seq
            (caml_update_dummy letrec_function_context
              (let
                (g =
                   (function {nlocal = 2} y? x[value<int>] : int
                     (if (%int_lessequal x 0) 0
                       (apply[yielding] (field_imm 1 h) y (%int_sub x 1)))))
                (makeblock 0 g)))
            (caml_update_dummy h
              (makeblock 0 3505894
                (function {nlocal = 2} y? x[value<int>] : int
                  (apply[yielding] f y x))))
            (apply[yielding] f y 5))))))
|}]
[%%expect.type {|
- : int
|}]


(* The same wrapper, but for a recursive function that's yielding. The
   forwarding call correctly stays a plain [apply] (may-yield) *)
let (_ : int) =
  Yielding.with_ (fun y ->
    let rec f =
      let g = fun x ->
        yield y;
        if x <= 0
        then 0
        else begin match h with
          | `Foo f -> f (x - 1)
        end in
      g
    and h =
      `Foo (fun x -> yield y; f x)
    in
    f 5)
[%%expect.lambda {|
 =
  (apply (field_imm 0 Yielding)
    (function {nlocal = 0} y : int
      (let
        (letrec_function_context =? (caml_alloc_dummy 1)
         h =? (caml_alloc_dummy 2))
        (letrec
          (f
             (function {nlocal = 0} x[value<int>] stub : int
               (apply[yielding] (field_imm 0 letrec_function_context) x)))
          (seq
            (caml_update_dummy letrec_function_context
              (let
                (g =
                   (function {nlocal = 0} x[value<int>] : int
                     (seq (apply[yielding] yield y)
                       (if (%int_lessequal x 0) 0
                         (apply[yielding] (field_imm 1 h) (%int_sub x 1))))))
                (makeblock 0 g)))
            (caml_update_dummy h
              (makeblock 0 3505894
                (function {nlocal = 0} x[value<int>] : int
                  (seq (apply[yielding] yield y) (apply[yielding] f x)))))
            (apply[yielding] f 5))))))
|}]
[%%expect.type {|
- : int
|}]


(* The same wrapper, but the function is yielding because it receives a
   yielding value as the implicit parameter of a [function | ...] body (rather
   than closing over one). The forwarding call must still be a plain [apply]. *)
let () =
  Yielding.with_ (fun y ->
    let rec f =
      let g = function
        | yarg -> (match h with `Foo f -> f yarg)
      in g
    and h = `Foo (fun yarg -> yield yarg)
    in
    f y)
[%%expect.lambda {|
*match* =
  (apply (field_imm 0 Yielding)
    (function {nlocal = 0} y : int
      (let
        (letrec_function_context =? (caml_alloc_dummy 1)
         h =? (caml_alloc_dummy 2))
        (letrec
          (f
             (function {nlocal = 0} yarg stub : int
               (apply[yielding] (field_imm 0 letrec_function_context) yarg)))
          (seq
            (caml_update_dummy letrec_function_context
              (let
                (g =
                   (function {nlocal = 0} yarg : int
                     (apply[yielding] (field_imm 1 h) yarg)))
                (makeblock 0 g)))
            (caml_update_dummy h
              (makeblock 0 3505894
                (function {nlocal = 0} yarg : int
                  (apply[yielding] yield yarg))))
            (apply[yielding] f y))))))
|}]
[%%expect.type {|
|}]


(* Functor application runs the functor body. It is unyielding when the
   functor closes over nothing yielding (its own mode) and is given no
   yielding argument (the argument's mode) -- as here. *)
module F (X : sig val n : int end) = struct let m = X.n + 1 end
module N = struct let n = 41 end
module R = F(N)
[%%expect.lambda {|
F =
  (function {nlocal = 0} X is_a_functor never_loop
    (let (m =[value<int>] (%int_add (field_imm 0 X) 1)) (makeblock 0 m)))
R = (apply (field_imm 0 include) N)
|}]
[%%expect.type {|
module F : functor (X : sig val n : int end) -> sig val m : int end
module N : sig val n : int end
module R : sig val m : int end
|}]

(* A functor with a [@ yielding] parameter propagates yielding: a call to the
   yielding argument in its body may yield, and applying it is itself a
   yielding application (contrast the unyielding [F(N)] above). *)
module Yf (X : sig val f : unit -> unit end @ yielding) = struct
  let g () = X.f ()
end
[%%expect.lambda {|
Yf =
  (function {nlocal = 0} X is_a_functor never_loop
    (let
      (g =
         (function {nlocal = 0} param[value<int>] : int
           (apply[yielding] (field_imm 0 X) 0)))
      (makeblock 0 g)))
|}]
[%%expect.type {|
module Yf :
  functor (X : sig val f : unit -> unit end @ yielding) ->
    sig val g : unit -> unit end @ yielding
|}]
let () =
  Yielding.with_ (fun y ->
    let module R = Yf (struct let f () = yield y end) in
    R.g ())
[%%expect.lambda {|
*match* =
  (apply (field_imm 0 Yielding)
    (function {nlocal = 0} y : int
      (let
        (R =
           (apply[yielding] Yf
             (let
               (f =
                  (function {nlocal = 0} param[value<int>] : int
                    (apply[yielding] yield y)))
               (makeblock 0 f))))
        (apply[yielding] (field_imm 0 R) 0))))
|}]
[%%expect.type {|
|}]

(* Precision: the same [@ yielding]-parameter functor, applied to an
   *unyielding* argument, is an unyielding application -- we use the
   argument's actual mode, not the (yielding) parameter mode it is checked
   against. (The body call [R.g ()] still may yield, since [R]'s result mode is
   yielding.) *)
module M = struct let f () = () end
let h () =
  let module R = Yf (M) in
  R.g ()
[%%expect.lambda {|
M =
  (let (f = (function {nlocal = 0} param[value<int>] : int 0))
    (makeblock 0 f))
h =
  (function {nlocal = 0} param[value<int>] : int
    (let (R = (apply Yf M)) (apply[yielding] (field_imm 0 R) 0)))
|}]
[%%expect.type {|
module M : sig val f : unit -> unit end
val h : unit -> unit
|}]

(* A functor with a default (unyielding) parameter rejects a yielding argument. *)
module Uf (X : sig val f : unit -> unit end) = struct
  let g () = X.f ()
end
let () =
  Yielding.with_ (fun y ->
    let module R = Uf (struct let f () = yield y end) in
    R.g ())
[%%expect.error {|
Line 6, characters 19-53:
6 |     let module R = Uf (struct let f () = yield y end) in
                       ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Modules do not match: sig val f : unit -> unit end @ yielding
     is not included in sig val f : unit -> unit end @ unyielding
     Values do not match:
       val f : unit -> unit (* in a structure at yielding *)
     is not included in
       val f : unit -> unit (* in a structure at unyielding *)
     The first is "yielding"
       because it closes over the value "y" at line 6, characters 47-48
       which is "yielding".
     However, the second is "unyielding".
|}]
[%%expect.lambda {|
Uf =
  (function {nlocal = 0} X is_a_functor never_loop
    (let
      (g =
         (function {nlocal = 0} param[value<int>] : int
           (apply (field_imm 0 X) 0)))
      (makeblock 0 g)))
|}]
[%%expect.type {|
module Uf :
  functor (X : sig val f : unit -> unit end) -> sig val g : unit -> unit end
|}]

(* a functor that is *itself* yielding (it closes over [y]) applied to an
   unyielding argument is a yielding application. (Applied twice so the
   applications survive inlining of single-use functors.) *)
let () =
  Yielding.with_ (fun y ->
    let module Cf (X : sig val f : unit -> unit end) = struct
      let g () = X.f (); yield y
    end in
    let module R1 = Cf (M) in
    let module R2 = Cf (M) in
    R1.g ();
    R2.g ())
[%%expect.lambda {|
*match* =
  (apply (field_imm 0 Yielding)
    (function {nlocal = 0} y : int
      (let
        (Cf =
           (function {nlocal = 0} X is_a_functor never_loop
             (let
               (g =
                  (function {nlocal = 0} param[value<int>] : int
                    (seq (apply (field_imm 0 X) 0) (apply[yielding] yield y))))
               (makeblock 0 g)))
         R1 = (apply[yielding] Cf M)
         R2 = (apply[yielding] Cf M))
        (seq (apply[yielding] (field_imm 0 R1) 0)
          (apply[yielding] (field_imm 0 R2) 0)))))
|}]
[%%expect.type {|
|}]

(* Unlike objects (below), a module may close over a yielding value; the inner
   [yield] is correctly inferred as yielding. *)
let () =
  Yielding.with_ (fun y ->
    let module M = struct let () = yield y end in
    let module _ = M in
    ())
[%%expect.lambda {|
*match* =
  (apply (field_imm 0 Yielding)
    (function {nlocal = 0} y : int
      (let
        (M =
           (let (*match* =[value<int>] (apply[yielding] yield y))
             (makeblock 0)))
        0)))
|}]
[%%expect.type {|
|}]


(* Can OO user code close over a yielding value? These tests document the mode
   in each context, which determines the [ap_yielding] for [new], method
   calls, and class compilation. *)

(* An [initializer] block: *)
let () =
  Yielding.with_ (fun y ->
    let _o = object
      initializer yield y
    end in
    ())
[%%expect.error {|
Line 4, characters 24-25:
4 |       initializer yield y
                            ^
Error: The value "y" is "yielding"
       but is expected to be "unyielding"
         because it is used in an object (at lines 3-5, characters 13-7).
|}]
[%%expect.type {|
|}]

(* An instance-variable initializer: *)
let () =
  Yielding.with_ (fun y ->
    let _o = object
      val _x : int = (yield y; 0)
    end in
    ())
[%%expect.error {|
Line 4, characters 28-29:
4 |       val _x : int = (yield y; 0)
                                ^
Error: The value "y" is "yielding"
       but is expected to be "unyielding"
         because it is used in an object (at lines 3-5, characters 13-7).
|}]
[%%expect.type {|
|}]

(* A method body: *)
let _ =
  Yielding.with_ (fun y ->
    object
      method m = yield y
    end)
[%%expect.error {|
Line 4, characters 23-24:
4 |       method m = yield y
                           ^
Error: The value "y" is "yielding"
       but is expected to be "unyielding"
         because it is used in an object (at lines 3-5, characters 4-7).
|}]
[%%expect.type {|
|}]

(* An ancestor method, called through [inherit ... as super]: *)
let _ =
  Yielding.with_ (fun y ->
    let module M = struct
      class c = object method m = yield y end
    end in
    object
      inherit M.c as super
      method n = super#m
    end)
[%%expect.error {|
Line 4, characters 40-41:
4 |       class c = object method m = yield y end
                                            ^
Error: The value "y" is "yielding"
       but is expected to be "unyielding"
         because it is used in a class (at line 4, characters 16-45).
|}]
[%%expect.type {|
|}]

(* Since object code can never yield, [new] and ancestor-method calls are
   unyielding. (The applies on [field_mut 0 c] -- the [new] call -- and on
   [m self] -- the [super#m] call -- carry no [yielding] marker.) *)
class c = object method m = 0 end
let mk () = new c
class d = object inherit c as super method n = super#m end
[%%expect.lambda {|
mk = (function {nlocal = 0} param[value<int>] (apply (field_mut 0 c) 0))
|}]
[%%expect.type {|
class c : object method m : int end
val mk : unit -> c
class d : object method m : int method n : int end
|}]


(* Used as a first-class value (not directly applied), [%revapply]/[%apply]
   become a closure [fun x f -> f x]. Its synthesized application is unyielding
   when the operator's parameter modes are unyielding (the default). *)
external ( |> ) : 'a -> ('a -> 'b) -> 'b = "%revapply"
let std_pipe = ( |> )
[%%expect.lambda {|
std_pipe = (function {nlocal = 0} prim prim stub (apply prim prim))
|}]
[%%expect.type {|
external ( |> ) : 'a -> ('a -> 'b) -> 'b = "%revapply"
val std_pipe : 'a -> ('a -> 'b) -> 'b
|}]

(* It may yield when the operator is declared with yielding parameters. The
   value [x] is yielding and is passed to [f], so [f]'s parameter is yielding
   too. *)
external pipe_y :
  'a @ yielding -> ('a @ yielding -> 'b) @ yielding -> 'b = "%revapply"
let yielding_pipe = pipe_y
[%%expect.lambda {|
yielding_pipe =
  (function {nlocal = 0} prim prim stub (apply[yielding] prim prim))
|}]
[%%expect.type {|
external pipe_y : 'a @ yielding -> ('a @ yielding -> 'b) @ yielding -> 'b
  = "%revapply"
val yielding_pipe : 'a @ yielding -> ('a @ yielding -> 'b) @ yielding -> 'b
|}]

(* [include functor] applies the functor to the enclosing structure; both are
   at legacy (unyielding) mode here, so the synthesized application is
   unyielding. *)
module type S = sig
  type t
  val x : t
end
module F (M : S) = struct
  let y = M.x
end
module M = struct
  type t = int
  let x = 42
  include functor F
end
[%%expect.lambda {|
F =
  (function {nlocal = 0} M is_a_functor never_loop
    (let (y = (field_imm 0 M)) (makeblock 0 y)))
|}]
[%%expect.type {|
module type S = sig type t val x : t end
module F : functor (M : S) -> sig val y : M.t end
module M : sig type t = int val x : int val y : int end
|}]

(* Conversely, [include functor] is a *yielding* application when the enclosing
   structure is yielding: here it closes over the yielding [y] through [f]. The
   functor's parameter must be [@ yielding] to accept it (see [Uf] above). *)
module Gf (X : sig val f : unit -> unit end @ yielding) = struct
  let g () = X.f ()
end
let () =
  Yielding.with_ (fun y ->
    let module M = struct
      let f () = yield y
      include functor Gf
    end in
    M.g ())
[%%expect.lambda {|
Gf =
  (function {nlocal = 0} X is_a_functor never_loop
    (let
      (g =
         (function {nlocal = 0} param[value<int>] : int
           (apply[yielding] (field_imm 0 X) 0)))
      (makeblock 0 g)))
*match* =
  (apply (field_imm 0 Yielding)
    (function {nlocal = 0} y : int
      (let
        (M =
           (let
             (f =
                (function {nlocal = 0} param[value<int>] : int
                  (apply[yielding] yield y))
              include = (apply[yielding] Gf (makeblock 0 f)))
             (makeblock 0 f (field_imm 0 include))))
        (apply[yielding] (field_imm 1 M) 0))))
|}]
[%%expect.type {|
module Gf :
  functor (X : sig val f : unit -> unit end @ yielding) ->
    sig val g : unit -> unit end @ yielding
|}]

(* Object code can never close over a yielding value, so a send may yield
   only via its arguments. *)
let o = object
  method m x = x + 1
  method uses (_ : Yielding.t @ yielding) = 0
end
[%%expect.type {|
val o : < m : int -> int; uses : Yielding.t @ yielding -> int >
|}]

let bare = o#m
let applied = o#m 3
[%%expect.lambda {|
bare = (sendcache o 109 method_cache 1)
applied = (sendcache o 109 method_cache 1 3)
|}]
[%%expect.type {|
val bare : int -> int
val applied : int
|}]

(* Passing a yielding argument makes the send yielding *)
let (_ : int) = Yielding.with_ (fun y -> o#uses y)
[%%expect.lambda {|
 =
  (apply (field_imm 0 Yielding)
    (function {nlocal = 0} y : int
      (sendcache[yielding] o -844262836 method_cache 0 y)))
|}]
[%%expect.type {|
- : int
|}]

(* A send to self may be optimized into a CamlinternalOO builtin method,
   in which case no send remains *)
class c2 = object (self)
  method m x = x + 1
  method call_m = self#m 4
end
[%%expect.type {|
class c2 : object method call_m : int method m : int -> int end
|}]
