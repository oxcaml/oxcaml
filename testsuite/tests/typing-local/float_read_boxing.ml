(* TEST
   flat-float-array;
   flags = "-dlambda -dcanonical-ids";
   expect;
*)

(* Reading a float from a flat float array or record allocates a box. The box
   must not be on the local stack if the read value can be used beyond its
   region. *)

type 'a g = { g : 'a @@ global } [@@unboxed]

external iget :
  ('a iarray[@local_opt]) -> int -> ('a[@local_opt]) = "%array_safe_get"
[%%expect {|
0
type 'a g = { g : 'a @@ global; } [@@unboxed]
0
external iget : ('a iarray [@local_opt]) -> int -> ('a [@local_opt])
  = "%array_safe_get"
|}]

(* Plain floats are boxed at the mode of the read. *)
let local_float_iarray (a : float iarray @ local) = exclave_ iget a 0
[%%expect {|
(let
  (local_float_iarray/0 =
     (function {nlocal = 1} a/0[L][value<floatarray>] : stackfloat
       (iarray.get[float(local) indexed by int] a/0 0)))
  (apply (field_imm 1 (global Toploop!)) "local_float_iarray"
    local_float_iarray/0))
val local_float_iarray : float iarray @ local -> float @ local = <fun>
|}]

(* Element types that cross locality are boxed on the heap. *)
let crossing_float_iarray (a : float g iarray @ local) = (iget a 0).g
[%%expect {|
(let
  (crossing_float_iarray/0 =
     (function {nlocal = 1} a/1[L][value<floatarray>] : float
       (iarray.get[float indexed by int] a/1 0)))
  (apply (field_imm 1 (global Toploop!)) "crossing_float_iarray"
    crossing_float_iarray/0))
val crossing_float_iarray : float g iarray @ local -> float = <fun>
|}]

(* Generic local reads are boxed on the heap, since the element type might cross
   locality. *)
let generic_iarray (a : 'a iarray @ local) = exclave_ iget a 0
[%%expect {|
(let
  (generic_iarray/0 =
     (function {nlocal = 1} a/2[L][value<genarray>] : stack
       (iarray.get[gen indexed by int] a/2 0)))
  (apply (field_imm 1 (global Toploop!)) "generic_iarray" generic_iarray/0))
val generic_iarray : 'a iarray @ local -> 'a @ local = <fun>
|}]

(* The same applies to flat float records. *)
type r1 = { x : float; y : float }
type r2 = { a : float g; b : float }
[%%expect {|
0
type r1 = { x : float; y : float; }
0
type r2 = { a : float g; b : float; }
|}]

let local_field (r : r1 @ local) = exclave_ r.x
[%%expect {|
(let
  (local_field/0 =
     (function {nlocal = 1}
       r/0[L][value<
               (consts ()) (non_consts ([254: value<float>, value<float>]))>]
       : stackfloat (floatfieldlocal 0 r/0)))
  (apply (field_imm 1 (global Toploop!)) "local_field" local_field/0))
val local_field : r1 @ local -> float @ local = <fun>
|}]

let crossing_field (r : r2 @ local) = r.a.g
[%%expect {|
(let
  (crossing_field/0 =
     (function {nlocal = 1}
       r/1[L][value<
               (consts ()) (non_consts ([254: value<float>, value<float>]))>]
       : float (floatfield 0 r/1)))
  (apply (field_imm 1 (global Toploop!)) "crossing_field" crossing_field/0))
val crossing_field : r2 @ local -> float = <fun>
|}]

(* The same applies to reads whose type is not principal under [-principal]. The
   type checker treats such a type as not crossing locality, but the read value
   can still be used beyond its region. Unifying the type of [x] with a weak
   type variable makes it non-principal. *)
external phys_equal : 'a @ local -> 'a @ local -> bool = "%eq"
let cell = ref None
[%%expect {|
0
external phys_equal : 'a @ local -> 'a @ local -> bool = "%eq"
(let (cell/0 = (makemutable 0 (value<(consts (0)) (non_consts ([0: ?]))>) 0))
  (apply (field_imm 1 (global Toploop!)) "cell" cell/0))
val cell : '_weak1 option ref = {contents = None}
|}]

let nonprincipal_float_iarray (a @ local) =
  let x = iget a 0 in
  (match !cell with Some y -> ignore (phys_equal x y) | None -> ());
  x.g +. 1.
[%%expect {|
(let
  (cell/0 =? (apply (field_imm 0 (global Toploop!)) "cell")
   nonprincipal_float_iarray/0 =
     (function {nlocal = 1} a/3[L][value<floatarray>] : float
       (let (x/0 =[value<float>] (iarray.get[float indexed by int] a/3 0))
         (seq
           (let
             (*match*/0 =[value<
                           (consts (0)) (non_consts ([0: value<float>]))>]
                (field_mut 0 cell/0))
             (if *match*/0 (ignore (%eq x/0 (field_imm 0 *match*/0))) 0))
           (%float_add x/0 1.)))))
  (apply (field_imm 1 (global Toploop!)) "nonprincipal_float_iarray"
    nonprincipal_float_iarray/0))
val nonprincipal_float_iarray : float g iarray @ local -> float = <fun>
|}]

let cell = ref None
[%%expect {|
(let (cell/1 = (makemutable 0 (value<(consts (0)) (non_consts ([0: ?]))>) 0))
  (apply (field_imm 1 (global Toploop!)) "cell" cell/1))
val cell : '_weak2 option ref = {contents = None}
|}]

let nonprincipal_field (r : r2 @ local) =
  let x = r.a in
  (match !cell with Some y -> ignore (phys_equal x y) | None -> ());
  x.g
[%%expect {|
(let
  (cell/1 =? (apply (field_imm 0 (global Toploop!)) "cell")
   nonprincipal_field/0 =
     (function {nlocal = 1}
       r/2[L][value<
               (consts ()) (non_consts ([254: value<float>, value<float>]))>]
       : float
       (let (x/1 =[value<float>] (floatfield 0 r/2))
         (seq
           (let
             (*match*/1 =[value<
                           (consts (0)) (non_consts ([0: value<float>]))>]
                (field_mut 0 cell/1))
             (if *match*/1 (ignore (%eq x/1 (field_imm 0 *match*/1))) 0))
           x/1))))
  (apply (field_imm 1 (global Toploop!)) "nonprincipal_field"
    nonprincipal_field/0))
val nonprincipal_field : r2 @ local -> float = <fun>
|}]

(* The same applies if the non-principal type that crosses locality is nested in
   another unboxed type. *)
type 'a id = { id : 'a } [@@unboxed]
let cell = ref None
[%%expect {|
0
type 'a id = { id : 'a; } [@@unboxed]
(let (cell/2 = (makemutable 0 (value<(consts (0)) (non_consts ([0: ?]))>) 0))
  (apply (field_imm 1 (global Toploop!)) "cell" cell/2))
val cell : '_weak3 option ref = {contents = None}
|}]

let nonprincipal_nested_float_iarray (a @ local) =
  let x = iget a 0 in
  (match !cell with Some y -> ignore (phys_equal x y) | None -> ());
  x.id.g +. 1.
[%%expect {|
(let
  (cell/2 =? (apply (field_imm 0 (global Toploop!)) "cell")
   nonprincipal_nested_float_iarray/0 =
     (function {nlocal = 1} a/4[L][value<floatarray>] : float
       (let (x/2 =[value<float>] (iarray.get[float indexed by int] a/4 0))
         (seq
           (let
             (*match*/2 =[value<
                           (consts (0)) (non_consts ([0: value<float>]))>]
                (field_mut 0 cell/2))
             (if *match*/2 (ignore (%eq x/2 (field_imm 0 *match*/2))) 0))
           (%float_add x/2 1.)))))
  (apply (field_imm 1 (global Toploop!)) "nonprincipal_nested_float_iarray"
    nonprincipal_nested_float_iarray/0))
val nonprincipal_nested_float_iarray : float g id iarray @ local -> float =
  <fun>
|}]

(* A read at a non-principal type that does not cross locality shows that the
   type really is non-principal: under [-principal] its kind counts as not
   known, so the box goes on the heap. Otherwise it stays on the stack. *)
let cell = ref None
[%%expect {|
(let (cell/3 = (makemutable 0 (value<(consts (0)) (non_consts ([0: ?]))>) 0))
  (apply (field_imm 1 (global Toploop!)) "cell" cell/3))
val cell : '_weak4 option ref = {contents = None}
|}]

let nonprincipal_plain_float_iarray (a @ local) =
  let x = iget a 0 in
  (match !cell with Some y -> ignore (phys_equal x y) | None -> ());
  phys_equal x 1.
[%%expect {|
(let
  (cell/3 =? (apply (field_imm 0 (global Toploop!)) "cell")
   nonprincipal_plain_float_iarray/0 =
     (function {nlocal = 1} a/5[L][value<floatarray>] : int
       (region
         (let
           (x/3 =[value<float>]
              (iarray.get[float(local) indexed by int] a/5 0))
           (seq
             (let
               (*match*/3 =[value<
                             (consts (0)) (non_consts ([0: value<float>]))>]
                  (field_mut 0 cell/3))
               (if *match*/3 (ignore (%eq x/3 (field_imm 0 *match*/3))) 0))
             (%eq x/3 1.))))))
  (apply (field_imm 1 (global Toploop!)) "nonprincipal_plain_float_iarray"
    nonprincipal_plain_float_iarray/0))
val nonprincipal_plain_float_iarray : float iarray @ local -> bool = <fun>
|}, Principal{|
(let
  (cell/3 =? (apply (field_imm 0 (global Toploop!)) "cell")
   nonprincipal_plain_float_iarray/0 =
     (function {nlocal = 1} a/5[L][value<floatarray>] : int
       (let (x/3 =[value<float>] (iarray.get[float indexed by int] a/5 0))
         (seq
           (let
             (*match*/3 =[value<
                           (consts (0)) (non_consts ([0: value<float>]))>]
                (field_mut 0 cell/3))
             (if *match*/3 (ignore (%eq x/3 (field_imm 0 *match*/3))) 0))
           (%eq x/3 1.)))))
  (apply (field_imm 1 (global Toploop!)) "nonprincipal_plain_float_iarray"
    nonprincipal_plain_float_iarray/0))
val nonprincipal_plain_float_iarray : float iarray @ local -> bool = <fun>
|}]
