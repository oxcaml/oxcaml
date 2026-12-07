(* TEST
 flags = "-w -8 -dlambda -dno-unique-ids";
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

(* Lambda tests tracking the value kinds of function parameters whose type
   is constrained by a GADT constructor match. *)

type 'a rep = Block : (int * int) rep | Int : int rep
[%%expect.type {|
type 'a rep = Block : (int * int) rep | Int : int rep
|}]

(* The second parameter's kind must not be the (int * int) tuple kind from
   the [Block] equation. *)
let f : type a. a rep -> a -> int = fun Block (a, _b) -> a
[%%expect.lambda {|
f =
  (function {nlocal = 0} param[value<int>] param : int
    (if param (raise (makeblock 0 (getpredef Match_failure!!) [0: "" 1 40]))
      (mixedfield 0  (?,?) param)))
|}]
[%%expect.type {|
val f : 'a rep -> 'a -> int
|}]

(* Same for a total match: the kind of [x] must not come from the [Block]
   branch's pattern type. *)
let g : type a. a rep -> a -> int = fun r x ->
  match r, x with Block, (a, _b) -> a | Int, y -> y
[%%expect.lambda {|
g =
  (function {nlocal = 0} r[value<int>] x : int
    (if r x (mixedfield 0  (?,?) x)))
|}]
[%%expect.type {|
val g : 'a rep -> 'a -> int
|}]

(* [@local] functions: the same applies to the catch parameters' kinds. *)
let h b =
  let[@local] f : type a. a rep -> a -> int = fun Block (a, _b) -> a in
  if b then f Block (1, 2) else f Int 0
[%%expect.lambda {|
h =
  (function {nlocal = 0} b[value<int>] : int
    (catch (if b (exit 27 0 [0: 1 2]) (exit 27 1 0))
     with (27 param[value<int>] param)
      (if param
        (raise (makeblock 0 (getpredef Match_failure!!) [0: "" 2 50]))
        (mixedfield 0  (?,?) param))))
|}]
[%%expect.type {|
val h : bool -> int
|}]

(* Control: no GADT narrowing involved. The parameter's kind must stay
   precise. *)
let fst2 (p : int * int) = match p with a, _b -> a
[%%expect.lambda {|
fst2 =
  (function {nlocal = 0}
    p[value<(consts ()) (non_consts ([0: value<int>, value<int>]))>] : int
    (mixedfield 0  (?,?) p))
|}]
[%%expect.type {|
val fst2 : int * int -> int
|}]

(* Control: a non-GADT constructor pattern does not narrow the type; the
   kind of [o] must stay precise either way. *)
let get (o : int option) = match o with Some x -> x | None -> 0
[%%expect.lambda {|
get =
  (function {nlocal = 0}
    o[value<(consts (0)) (non_consts ([0: value<int>]))>] : int
    (if (isint o) 0 (field_imm 0 o)))
|}]
[%%expect.type {|
val get : int option -> int
|}]

(* Sound cases: the refinement below is implied by more than the matched
   pattern. *)

(* Sound: the function's own type already determines the argument type; no
   GADT equation is needed for precision. *)
let i : (int * int) rep -> int * int -> int = fun Block (a, _b) -> a
[%%expect.lambda {|
i =
  (function {nlocal = 0} param[value<int>]
    param[value<(consts ()) (non_consts ([0: value<int>, value<int>]))>]
    : int (mixedfield 0  (?,?) param))
|}]
[%%expect.type {|
val i : (int * int) rep -> int * int -> int
|}]

(* Sound: the equation from matching [r] is established before the inner
   closures are built, so it holds for every call of those closures. *)
let j (type a) (r : a rep) : a -> int =
  match r with Block -> (fun (a, _b) -> a) | Int -> fun x -> x
[%%expect.lambda {|
j =
  (function {nlocal = 0} r[value<int>]
    (if r (function {nlocal = 0} x[value<int>] : int x)
      (function (param[value<int>], param[value<int>]) : int param)))
|}]
[%%expect.type {|
val j : 'a rep -> 'a -> int
|}]

(* Sound: a single-constructor GADT; every caller's instantiation satisfies
   the equation, and the total match lets the kind stay precise. *)
type _ only = Only : (int * int) only

let k : type a. a only -> a -> int = fun Only (a, _b) -> a
[%%expect.lambda {|
k =
  (function {nlocal = 0} param[value<int>]
    param[value<(consts ()) (non_consts ([0: value<int>, value<int>]))>]
    : int (mixedfield 0  (?,?) param))
|}]
[%%expect.type {|
type _ only = Only : (int * int) only
val k : 'a only -> 'a -> int
|}]

(* Sound: a total multi-case GADT match; the parameter's kind is the join of
   the branches' kinds, which here agree exactly. *)
type _ ab = A : int ab | B : bool ab

let m : type a. a ab * a -> int = function
  | A, x -> x
  | B, b -> if b then 1 else 0
[%%expect.lambda {|
m =
  (function (param[value<int>], param[value<int>]) : int
    (if param (if param 1 0) param))
|}]
[%%expect.type {|
type _ ab = A : int ab | B : bool ab
val m : 'a ab * 'a -> int
|}]

(* Sound: a total multi-case GADT match whose branch kinds disagree; the
   join keeps the tuple shape and widens only the disagreeing component. *)
let n : type a. a rep * a -> int = function
  | Block, (a, _b) -> a
  | Int, x -> x
[%%expect.lambda {|
n =
  (function (param[value<int>], param) : int
    (if param param (mixedfield 0  (?,?) param)))
|}]
[%%expect.type {|
val n : 'a rep * 'a -> int
|}]

(* Sound: the disagreeing component is a mixed block whose scannable field is
   [int] (an immediate) in one branch and [string] (a pointer) in the other.
   Both are scannable, so the join keeps the mixed shape -- including its
   [float#] flat suffix -- and widens only that scannable slot. *)
type im = { vi : int; d : float# }
type sm = { vs : string; e : float# }
type _ rep2 = RI : im rep2 | RS : sm rep2

let mixed : type a. a rep2 * a -> int = function
  | RI, x -> x.vi
  | RS, x -> String.length x.vs
[%%expect.lambda {|
mixed =
  (function (param[value<int>],
    param[value<(consts ()) (non_consts ([0: *, float64]))>]) : int
    (if param (string.length (mixedfield 0  (*,float64) param))
      (mixedfield 0  (value<int>,float64) param)))
|}]
[%%expect.type {|
type im = { vi : int; d : float#; }
type sm = { vs : string; e : float#; }
type _ rep2 = RI : im rep2 | RS : sm rep2
val mixed : 'a rep2 * 'a -> int
|}]

(* Sound: for two mixed blocks whose flat suffixes disagree ([float#] versus
   [float32_u]), the join preserves the fact that the tag is [0], but marks the
   constructor shape as undetermined. *)
type fa = { fx : int; fd : float# }
type fb = { gx : int; ge : float32_u }
type _ rep3 = RF : fa rep3 | RG : fb rep3

let mixed_flat : type a. a rep3 * a -> int = function
  | RF, x -> x.fx
  | RG, x -> x.gx
[%%expect.lambda {|
mixed_flat =
  (function (param[value<int>],
    param[value<(consts ()) (non_consts ([0: ?]))>]) : int
    (if param (mixedfield 0  (value<int>,float32) param)
      (mixedfield 0  (value<int>,float64) param)))
|}]
[%%expect.type {|
type fa = { fx : int; fd : float#; }
type fb = { gx : int; ge : float32_u; }
type _ rep3 = RF : fa rep3 | RG : fb rep3
val mixed_flat : 'a rep3 * 'a -> int
|}]

(* A parameter following a partial GADT match gets its kind from the
   function's own type, which the caller must satisfy, rather than from the
   pattern's environment, which contains the equations. *)
let p : type a. a rep -> int * int -> int = fun Block (x, _y) -> x
[%%expect.lambda {|
p =
  (function {nlocal = 0} param[value<int>]
    param[value<(consts ()) (non_consts ([0: value<int>, value<int>]))>]
    : int
    (if param (raise (makeblock 0 (getpredef Match_failure!!) [0: "" 1 48]))
      (mixedfield 0  (?,?) param)))
|}]
[%%expect.type {|
val p : 'a rep -> int * int -> int
|}]
