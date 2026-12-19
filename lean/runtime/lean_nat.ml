(******************************************************************************
 *                                  OxCaml                                    *
 *                                Jane Street                                 *
 * -------------------------------------------------------------------------- *
 *                               MIT License                                  *
 *                                                                            *
 * Copyright (c) 2026 Jane Street Group LLC                                   *
 * opensource-contacts@janestreet.com                                         *
 *                                                                            *
 * Permission is hereby granted, free of charge, to any person obtaining a    *
 * copy of this software and associated documentation files (the "Software"), *
 * to deal in the Software without restriction, including without limitation  *
 * the rights to use, copy, modify, merge, publish, distribute, sublicense,   *
 * and/or sell copies of the Software, and to permit persons to whom the      *
 * Software is furnished to do so, subject to the following conditions:       *
 *                                                                            *
 * The above copyright notice and this permission notice shall be included    *
 * in all copies or substantial portions of the Software.                     *
 *                                                                            *
 * THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR *
 * IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,   *
 * FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL    *
 * THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER *
 * LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING    *
 * FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER        *
 * DEALINGS IN THE SOFTWARE.                                                  *
 ******************************************************************************)


(* Natural numbers and integers for the Lean runtime. This module is included in
   [Lean_runtime]. See [lean_runtime.mli] for the conventions.

   A [Nat] or an [Int] that fits in an OxCaml [int] is represented as that
   immediate. Any other number is a [big], which is a block containing a sign
   and a magnitude. The magnitude is an array of 31-bit limbs, least significant
   first, whose last limb is not zero. A big [Nat] has [neg = false] and is also
   the big [Int] with the same value. A limb array is never mutated once it is
   stored in a [big].

   Lean values have type [Obj.t] here, never [int]. OxCaml does not scan values
   of type [int], so a big number must never be given type [int].

   The arithmetic on big numbers is written here because the runtime is
   installed with the compiler, and so cannot depend on Zarith or GMP. *)

(* The interface re-exports the boxing primitives of [Lean_prim]. *)
include Lean_prim

type nat = Obj.t

type lean_int = Obj.t

type big =
  { neg : bool;
    mag : int array
  }

let[@inline] is_small (x : Obj.t) = Obj.is_int x

(* These use [%identity] instead of [Obj.obj] and [Obj.repr], which the
   optimiser does not see through. With [Obj.obj] and [Obj.repr], the results of
   small arithmetic, as well as [zero] and [one], would not be known to be
   immediates. [small] must only be applied to a value for which [is_small]
   holds. *)
external small : Obj.t -> int @@ portable = "%identity"

external of_small : int -> Obj.t = "%identity"

(* Division without a check for a zero divisor. These must only be used where
   the divisor has just been compared with zero. The optimiser does not retain
   the result of that comparison when it reaches the checks in [/] and [mod]. *)
external unsafe_div : int -> int -> int = "%int_unsafe_div"

external unsafe_rem : int -> int -> int = "%int_unsafe_mod"

let[@inline] to_big (x : Obj.t) : big = Obj.obj x

let[@inline] of_big (b : big) : Obj.t = Obj.repr b

let zero = of_small 0

let one = of_small 1

(* Magnitudes *)

(* The width of a limb. 31 is the largest width for which
   [limb * limb + limb + carry] fits in an OxCaml [int], as the loops below
   require. *)
let bits = 31

let base = 1 lsl bits

let mask = base - 1

let trim a =
  let rec top n = if n > 0 && a.(n - 1) = 0 then top (n - 1) else n in
  let n = top (Array.length a) in
  if n = Array.length a then a else Array.sub a 0 n

let[@inline] limb a i = if i < Array.length a then a.(i) else 0

(* The magnitude of [n], read as an unsigned 63-bit number. *)
let mag_of_uint n =
  if n = 0
  then [||]
  else if n lsr bits = 0
  then [| n |]
  else if n lsr (2 * bits) = 0
  then [| n land mask; n lsr bits |]
  else [| n land mask; (n lsr bits) land mask; n lsr (2 * bits) |]

let mag_of_uint64 x =
  let l k = Int64.to_int (Int64.shift_right_logical x (k * bits)) land mask in
  trim [| l 0; l 1; l 2 |]

(* The value of a magnitude with at most two limbs. *)
let small_of_mag m = limb m 0 lor (limb m 1 lsl bits)

(* The low 63 bits of a magnitude, as an OxCaml [int]. *)
let low63 m = small_of_mag m lor (limb m 2 lsl (2 * bits))

(* The [bits] bits of [m] starting at bit [off]. *)
let bits_at m off =
  let i = off / bits and s = off mod bits in
  ((limb m i lsr s) lor (limb m (i + 1) lsl (bits - s))) land mask

let word64 m off =
  let w k = Int64.of_int (bits_at m (off + (k * bits))) in
  Int64.(logor (w 0) (logor (shift_left (w 1) bits) (shift_left (w 2) 62)))

let bit_length n =
  let step (n, r) k = if n lsr k <> 0 then n lsr k, r + k else n, r in
  let n, r = step (step (step (step (step (step (n, 0) 32) 16) 8) 4) 2) 1 in
  r + n

let mag_bit_length m =
  match Array.length m with
  | 0 -> 0
  | n -> ((n - 1) * bits) + bit_length m.(n - 1)

let rec trailing_zeros_int n =
  if n land 1 = 1 then 0 else 1 + trailing_zeros_int (n lsr 1)

let mag_trailing_zeros m =
  let rec go i acc =
    if i >= Array.length m
    then acc
    else if m.(i) = 0
    then go (i + 1) (acc + bits)
    else acc + trailing_zeros_int m.(i)
  in
  go 0 0

let mag_compare a b =
  let la = Array.length a and lb = Array.length b in
  if la <> lb
  then Int.compare la lb
  else
    let rec go i =
      if i < 0
      then 0
      else if a.(i) <> b.(i)
      then Int.compare a.(i) b.(i)
      else go (i - 1)
    in
    go (la - 1)

let mag_add a b =
  let a, b = if Array.length a >= Array.length b then a, b else b, a in
  let la = Array.length a in
  let r = Array.make (la + 1) 0 in
  let carry = ref 0 in
  for i = 0 to la - 1 do
    let s = a.(i) + limb b i + !carry in
    r.(i) <- s land mask;
    carry := s lsr bits
  done;
  r.(la) <- !carry;
  trim r

(* [a - b], for [a >= b]. *)
let mag_sub a b =
  let la = Array.length a in
  let r = Array.make la 0 in
  let borrow = ref 0 in
  for i = 0 to la - 1 do
    let d = a.(i) - limb b i - !borrow in
    r.(i) <- d land mask;
    borrow := if d < 0 then 1 else 0
  done;
  trim r

let mag_mul_school a b =
  let la = Array.length a and lb = Array.length b in
  if la = 0 || lb = 0
  then [||]
  else begin
    let r = Array.make (la + lb) 0 in
    for i = 0 to la - 1 do
      let ai = a.(i) in
      if ai <> 0
      then begin
        let carry = ref 0 in
        for j = 0 to lb - 1 do
          let t = (ai * b.(j)) + r.(i + j) + !carry in
          r.(i + j) <- t land mask;
          carry := t lsr bits
        done;
        r.(i + lb) <- !carry
      end
    done;
    trim r
  end

let shift_limbs m k =
  if Array.length m = 0 then m else Array.append (Array.make k 0) m

let karatsuba_threshold = 40

let rec mag_mul a b =
  let la = Array.length a and lb = Array.length b in
  if Int.min la lb < karatsuba_threshold
  then mag_mul_school a b
  else
    let h = (Int.max la lb + 1) / 2 in
    let low m = trim (Array.sub m 0 (Int.min h (Array.length m))) in
    let high m =
      if Array.length m <= h then [||] else Array.sub m h (Array.length m - h)
    in
    let a0 = low a and a1 = high a and b0 = low b and b1 = high b in
    let z0 = mag_mul a0 b0 and z2 = mag_mul a1 b1 in
    let z1 =
      mag_sub (mag_mul (mag_add a0 a1) (mag_add b0 b1)) (mag_add z0 z2)
    in
    mag_add (mag_add z0 (shift_limbs z1 h)) (shift_limbs z2 (2 * h))

(* [a * k + c], for [k] and [c] below [base]. *)
let mag_mul_add_limb a k c =
  let n = Array.length a in
  let r = Array.make (n + 1) 0 in
  let carry = ref c in
  for i = 0 to n - 1 do
    let t = (a.(i) * k) + !carry in
    r.(i) <- t land mask;
    carry := t lsr bits
  done;
  r.(n) <- !carry;
  trim r

(* [a] shifted left by [d] limbs and [s < bits] bits, in [len] limbs. *)
let shift_left_raw a d s len =
  let r = Array.make len 0 in
  Array.iteri
    (fun i x ->
      r.(i + d) <- r.(i + d) lor ((x lsl s) land mask);
      let hi = x lsr (bits - s) in
      if hi <> 0 then r.(i + d + 1) <- hi)
    a;
  r

let mag_shift_left a k =
  if Array.length a = 0
  then a
  else
    let d = k / bits in
    trim (shift_left_raw a d (k mod bits) (Array.length a + d + 1))

let mag_shift_right a k =
  let d = k / bits and s = k mod bits in
  let la = Array.length a in
  if d >= la
  then [||]
  else
    let hi i = (limb a (i + d + 1) lsl (bits - s)) land mask in
    trim (Array.init (la - d) (fun i -> (a.(i + d) lsr s) lor hi i))

(* The quotient and remainder of [a] divided by [d], for [0 < d < base]. *)
let mag_divmod_limb a d =
  let n = Array.length a in
  let q = Array.make n 0 in
  let r = ref 0 in
  for i = n - 1 downto 0 do
    let cur = (!r lsl bits) lor a.(i) in
    q.(i) <- cur / d;
    r := cur mod d
  done;
  trim q, !r

(* Knuth's algorithm D, for [b] with at least two limbs. *)
let mag_divmod_knuth a b =
  let n = Array.length b and m = Array.length a - Array.length b in
  (* D1: normalise, so that the top limb of the divisor has its top bit set. *)
  let s = bits - bit_length b.(n - 1) in
  let v = shift_left_raw b 0 s (n + 1) in
  let u = shift_left_raw a 0 s (Array.length a + 1) in
  let q = Array.make (m + 1) 0 in
  let vtop = v.(n - 1) and v2 = v.(n - 2) in
  for j = m downto 0 do
    (* D3: estimate the quotient digit [qhat]. *)
    let num = (u.(j + n) lsl bits) lor u.(j + n - 1) in
    let rec adjust qhat rhat =
      if rhat < base
         && (qhat >= base || qhat * v2 > (rhat lsl bits) lor u.(j + n - 2))
      then adjust (qhat - 1) (rhat + vtop)
      else qhat
    in
    let qhat = adjust (num / vtop) (num mod vtop) in
    (* D4: multiply and subtract. *)
    let borrow = ref 0 and carry = ref 0 in
    for i = 0 to n - 1 do
      let p = (qhat * v.(i)) + !carry in
      carry := p lsr bits;
      let t = u.(i + j) - (p land mask) - !borrow in
      u.(i + j) <- t land mask;
      borrow := if t < 0 then 1 else 0
    done;
    let t = u.(j + n) - !carry - !borrow in
    if t >= 0
    then begin
      u.(j + n) <- t;
      q.(j) <- qhat
    end
    else begin
      (* D6: add back, as [qhat] was one too large. *)
      let c = ref 0 in
      for i = 0 to n - 1 do
        let sum = u.(i + j) + v.(i) + !c in
        u.(i + j) <- sum land mask;
        c := sum lsr bits
      done;
      u.(j + n) <- (t + !c) land mask;
      q.(j) <- qhat - 1
    end
  done;
  trim q, mag_shift_right (trim (Array.sub u 0 n)) s

(* Quotient and remainder, for [b] not zero. *)
let mag_divmod a b =
  if mag_compare a b < 0
  then [||], a
  else if Array.length b = 1
  then
    let q, r = mag_divmod_limb a b.(0) in
    q, mag_of_uint r
  else mag_divmod_knuth a b

let mag_bitwise f ~len a b =
  let n = len (Array.length a) (Array.length b) in
  trim (Array.init n (fun i -> f (limb a i) (limb b i)))

(* Decimal conversions work on chunks of [decimal_chunk_digits] digits, which
   are limbs below [decimal_chunk]. *)
let decimal_chunk = 1_000_000_000

let decimal_chunk_digits = 9

(* Adds a chunk to [b], with leading zeros. *)
let add_chunk b n =
  let s = Int.to_string n in
  let zeros = decimal_chunk_digits - String.length s in
  Buffer.add_string b (String.make zeros '0');
  Buffer.add_string b s

let mag_to_decimal m =
  let rec chunks m acc =
    if Array.length m = 0
    then acc
    else
      let q, r = mag_divmod_limb m decimal_chunk in
      chunks q (r :: acc)
  in
  match chunks m [] with
  | [] -> "0"
  | top :: rest ->
    let b =
      Buffer.create (decimal_chunk_digits * (List.length rest + 1))
    in
    Buffer.add_string b (Int.to_string top);
    List.iter (add_chunk b) rest;
    Buffer.contents b

(* The value of the digits of [s] from [start] to [stop], skipping
   underscores. *)
let mag_of_digits s start stop =
  let rec go m i =
    if i >= stop
    then m
    else
      let rec chunk i v p =
        if i >= stop || p = decimal_chunk
        then i, v, p
        else if s.[i] = '_'
        then chunk (i + 1) v p
        else chunk (i + 1) ((v * 10) + Char.code s.[i] - Char.code '0') (p * 10)
      in
      let i, v, p = chunk i 0 1 in
      go (mag_mul_add_limb m p v) i
  in
  go [||] start

(* Canonical forms *)

let nat_of_mag m =
  if Array.length m <= 2
  then of_small (small_of_mag m)
  else of_big { neg = false; mag = m }

let min_int_mag = mag_of_uint min_int

let int_of_mag neg m =
  if Array.length m <= 2
  then
    let v = small_of_mag m in
    of_small (if neg then -v else v)
  else if neg && mag_compare m min_int_mag = 0
  then of_small min_int
  else of_big { neg; mag = m }

let nat_mag x = if is_small x then mag_of_uint (small x) else (to_big x).mag

let int_is_neg x = if is_small x then small x < 0 else (to_big x).neg

let int_mag x =
  if is_small x
  then
    let n = small x in
    mag_of_uint (if n < 0 then -n else n)
  else (to_big x).mag

let[@inline] is_zero x = is_small x && small x = 0

(* Natural numbers *)

let[@inline never] nat_add_slow a b =
  nat_of_mag (mag_add (nat_mag a) (nat_mag b))

let[@inline] lean_nat_add (a : nat) (b : nat) : nat =
  if is_small a && is_small b
  then
    let r = small a + small b in
    if r >= 0 then of_small r else nat_add_slow a b
  else nat_add_slow a b

let[@inline] lean_nat_succ (a : nat) : nat = lean_nat_add a one

let[@inline never] nat_sub_slow a b =
  let ma = nat_mag a and mb = nat_mag b in
  if mag_compare ma mb <= 0 then zero else nat_of_mag (mag_sub ma mb)

let[@inline] lean_nat_sub (a : nat) (b : nat) : nat =
  if is_small a && is_small b
  then if small a >= small b then of_small (small a - small b) else zero
  else nat_sub_slow a b

let[@inline] lean_nat_pred (a : nat) : nat = lean_nat_sub a one

let[@inline never] nat_mul_slow a b =
  if is_zero a || is_zero b
  then zero
  else
    let fits =
      is_small a && is_small b
      &&
      let r = small a * small b in
      r >= 0 && r / small a = small b
    in
    if fits
    then of_small (small a * small b)
    else nat_of_mag (mag_mul (nat_mag a) (nat_mag b))

let[@inline] lean_nat_mul (a : nat) (b : nat) : nat =
  if is_small a && is_small b && (small a lor small b) lsr 31 = 0
  then of_small (small a * small b)
  else nat_mul_slow a b

let[@inline never] nat_div_slow a b =
  if is_zero b
  then zero
  else nat_of_mag (fst (mag_divmod (nat_mag a) (nat_mag b)))

let[@inline] lean_nat_div (a : nat) (b : nat) : nat =
  if is_small a && is_small b
  then if small b = 0 then zero else of_small (unsafe_div (small a) (small b))
  else nat_div_slow a b

let lean_nat_div_exact = lean_nat_div

let[@inline never] nat_mod_slow a b =
  if is_zero b
  then a
  else nat_of_mag (snd (mag_divmod (nat_mag a) (nat_mag b)))

let[@inline] lean_nat_mod (a : nat) (b : nat) : nat =
  if is_small a && is_small b
  then if small b = 0 then a else of_small (unsafe_rem (small a) (small b))
  else nat_mod_slow a b

let[@inline never] nat_compare_slow a b = mag_compare (nat_mag a) (nat_mag b)

let[@inline] lean_nat_dec_eq (a : nat) (b : nat) =
  of_bool
    (if is_small a || is_small b then a == b else nat_compare_slow a b = 0)

let[@inline] lean_nat_dec_lt (a : nat) (b : nat) =
  of_bool
    (if is_small a && is_small b
     then small a < small b
     else nat_compare_slow a b < 0)

let[@inline] lean_nat_dec_le (a : nat) (b : nat) =
  of_bool
    (if is_small a && is_small b
     then small a <= small b
     else nat_compare_slow a b <= 0)

let[@inline never] nat_bitwise_slow f ~len a b =
  nat_of_mag (mag_bitwise f ~len (nat_mag a) (nat_mag b))

let[@inline] lean_nat_land (a : nat) (b : nat) : nat =
  if is_small a && is_small b
  then of_small (small a land small b)
  else nat_bitwise_slow ( land ) ~len:Int.min a b

let[@inline] lean_nat_lor (a : nat) (b : nat) : nat =
  if is_small a && is_small b
  then of_small (small a lor small b)
  else nat_bitwise_slow ( lor ) ~len:Int.max a b

let[@inline] lean_nat_lxor (a : nat) (b : nat) : nat =
  if is_small a && is_small b
  then of_small (small a lxor small b)
  else nat_bitwise_slow ( lxor ) ~len:Int.max a b

let max_exponent = 0xFFFF_FFFF

let[@inline never] nat_shiftl_slow a b =
  if is_zero a
  then zero
  else if (not (is_small b)) || small b > max_exponent
  then Lean_exit.internal_panic "Nat.shiftl exponent is too big"
  else nat_of_mag (mag_shift_left (nat_mag a) (small b))

let[@inline] lean_nat_shiftl (a : nat) (b : nat) : nat =
  if is_small a && is_small b && small b < 62
     && small a lsr (62 - small b) = 0
  then of_small (small a lsl small b)
  else nat_shiftl_slow a b

let[@inline never] nat_shiftr_slow a b =
  if not (is_small b)
  then zero
  else nat_of_mag (mag_shift_right (nat_mag a) (small b))

let[@inline] lean_nat_shiftr (a : nat) (b : nat) : nat =
  if is_small a && is_small b
  then if small b >= 63 then zero else of_small (small a lsr small b)
  else nat_shiftr_slow a b

let rec pow_loop a e =
  if e = 0
  then one
  else
    let h = pow_loop a (e lsr 1) in
    let h2 = lean_nat_mul h h in
    if e land 1 = 1 then lean_nat_mul h2 a else h2

let lean_nat_pow (a : nat) (b : nat) : nat =
  if (not (is_small b)) || small b > max_exponent
  then
    if is_small a && small a <= 1
    then a
    else Lean_exit.internal_panic "Nat.pow exponent is too big"
  else pow_loop a (small b)

let lean_nat_powmod (b : nat) (e : nat) (m : nat) : nat =
  if is_zero m
  then lean_nat_pow b e
  else
    let rec go r b e =
      if is_zero e
      then r
      else
        let r =
          if is_zero (lean_nat_land e one)
          then r
          else lean_nat_mod (lean_nat_mul r b) m
        in
        go r (lean_nat_mod (lean_nat_mul b b) m) (lean_nat_shiftr e one)
    in
    go (lean_nat_mod one m) (lean_nat_mod b m) e

let rec gcd_small a b = if b = 0 then a else gcd_small b (a mod b)

let rec lean_nat_gcd (a : nat) (b : nat) : nat =
  if is_small a && is_small b
  then of_small (gcd_small (small a) (small b))
  else if is_zero b
  then a
  else lean_nat_gcd b (lean_nat_mod a b)

let lean_nat_log2 (a : nat) : nat =
  let length =
    if is_small a then bit_length (small a) else mag_bit_length (to_big a).mag
  in
  of_small (Int.max 0 (length - 1))

let lean_nat_trailing_zeros (a : nat) : nat =
  if is_zero a then zero else of_small (mag_trailing_zeros (nat_mag a))

let lean_nat_hash (a : nat) =
  if is_small a
  then unbox_int64 (Int64.of_int (small a))
  else
    let m = (to_big a).mag in
    let words = (mag_bit_length m + 63) / 64 in
    let rec go h k =
      if k = words
      then h
      else go (Lean_hash.mix_hash h (word64 m (64 * k))) (k + 1)
    in
    unbox_int64 (go (word64 m 0) 1)

let lean_nat_big_to_decimal (n : nat) =
  if is_small n then Int.to_string (small n) else mag_to_decimal (nat_mag n)

(* Any string of this many decimal digits, or fewer, denotes an immediate. *)
let max_small_digits = 18

let nat_of_digits s start stop =
  if stop - start <= max_small_digits
  then of_small (int_of_string (String.sub s start (stop - start)))
  else nat_of_mag (mag_of_digits s start stop)

let nat_of_decimal s =
  if (not (String.equal s "")) && String.for_all is_digit s
  then Some (nat_of_digits s 0 (String.length s))
  else None

let oxcaml_cstr_to_nat (s : string) : nat =
  match nat_of_decimal s with
  | Some n -> n
  | None ->
    Lean_exit.internal_panic
      "lean_cstr_to_nat/lean_cstr_to_int: not a decimal numeral"

(* Integers *)

let[@inline] lean_nat_to_int (n : nat) : lean_int = n

let lean_int_neg_succ_of_nat (n : nat) : lean_int =
  if is_small n
  then of_small (lnot (small n))
  else int_of_mag true (mag_add (to_big n).mag [| 1 |])

let[@inline never] int_neg_slow a =
  if is_small a
  then of_big { neg = false; mag = min_int_mag }
  else
    let b = to_big a in
    int_of_mag (not b.neg) b.mag

let[@inline] lean_int_neg (a : lean_int) : lean_int =
  if is_small a && small a <> min_int
  then of_small (- small a)
  else int_neg_slow a

let signed_add na ma nb mb =
  if na = nb
  then int_of_mag na (mag_add ma mb)
  else
    let c = mag_compare ma mb in
    if c = 0
    then zero
    else if c > 0
    then int_of_mag na (mag_sub ma mb)
    else int_of_mag nb (mag_sub mb ma)

let[@inline never] int_add_slow a b =
  signed_add (int_is_neg a) (int_mag a) (int_is_neg b) (int_mag b)

let[@inline] lean_int_add (a : lean_int) (b : lean_int) : lean_int =
  if is_small a && is_small b
  then
    let x = small a and y = small b in
    let r = x + y in
    if (x lxor r) land (y lxor r) >= 0 then of_small r else int_add_slow a b
  else int_add_slow a b

let[@inline never] int_sub_slow a b =
  signed_add (int_is_neg a) (int_mag a) (not (int_is_neg b)) (int_mag b)

let[@inline] lean_int_sub (a : lean_int) (b : lean_int) : lean_int =
  if is_small a && is_small b
  then
    let x = small a and y = small b in
    let r = x - y in
    if (x lxor y) land (x lxor r) >= 0 then of_small r else int_sub_slow a b
  else int_sub_slow a b

let[@inline never] int_mul_slow a b =
  int_of_mag (int_is_neg a <> int_is_neg b) (mag_mul (int_mag a) (int_mag b))

let[@inline] lean_int_mul (a : lean_int) (b : lean_int) : lean_int =
  let h = 1 lsl 30 in
  if is_small a && is_small b && ((small a + h) lor (small b + h)) lsr 31 = 0
  then of_small (small a * small b)
  else int_mul_slow a b

(* Truncated quotient and remainder, for [b] not zero. *)
let int_tdivmod a b =
  let q, r = mag_divmod (int_mag a) (int_mag b) in
  let na = int_is_neg a in
  int_of_mag (na <> int_is_neg b) q, int_of_mag na r

let[@inline never] int_div_slow a b =
  if is_zero b
  then zero
  else if is_small b && small b = -1
  then lean_int_neg a
  else fst (int_tdivmod a b)

let[@inline] lean_int_div (a : lean_int) (b : lean_int) : lean_int =
  if is_small a && is_small b && small b <> 0 && small b <> -1
  then of_small (unsafe_div (small a) (small b))
  else int_div_slow a b

let lean_int_div_exact = lean_int_div

let[@inline never] int_mod_slow a b =
  if is_zero b
  then a
  else if is_small b && small b = -1
  then zero
  else snd (int_tdivmod a b)

let[@inline] lean_int_mod (a : lean_int) (b : lean_int) : lean_int =
  if is_small a && is_small b && small b <> 0 && small b <> -1
  then of_small (unsafe_rem (small a) (small b))
  else int_mod_slow a b

let[@inline never] int_ediv_slow a b =
  if is_zero b
  then zero
  else if is_small b && small b = -1
  then lean_int_neg a
  else
    let q, r = int_tdivmod a b in
    if int_is_neg r
    then if int_is_neg b then lean_int_add q one else lean_int_sub q one
    else q

let[@inline] lean_int_ediv (a : lean_int) (b : lean_int) : lean_int =
  if is_small a && is_small b && small b <> 0 && small b <> -1
  then
    let x = small a and y = small b in
    let q = unsafe_div x y in
    of_small
      (if unsafe_rem x y >= 0 then q else if y > 0 then q - 1 else q + 1)
  else int_ediv_slow a b

let[@inline never] int_emod_slow a b =
  if is_zero b
  then a
  else if is_small b && small b = -1
  then zero
  else
    let _, r = int_tdivmod a b in
    if int_is_neg r then nat_of_mag (mag_sub (int_mag b) (int_mag r)) else r

let[@inline] lean_int_emod (a : lean_int) (b : lean_int) : lean_int =
  if is_small a && is_small b && small b <> 0 && small b <> -1
  then
    let x = small a and y = small b in
    let r = unsafe_rem x y in
    of_small (if r >= 0 then r else if y > 0 then r + y else r - y)
  else int_emod_slow a b

let[@inline never] int_compare_slow a b =
  let na = int_is_neg a and nb = int_is_neg b in
  if na <> nb
  then if na then -1 else 1
  else
    let c = mag_compare (int_mag a) (int_mag b) in
    if na then -c else c

let[@inline] lean_int_dec_eq (a : lean_int) (b : lean_int) =
  of_bool
    (if is_small a || is_small b then a == b else int_compare_slow a b = 0)

let[@inline] lean_int_dec_lt (a : lean_int) (b : lean_int) =
  of_bool
    (if is_small a && is_small b
     then small a < small b
     else int_compare_slow a b < 0)

let[@inline] lean_int_dec_le (a : lean_int) (b : lean_int) =
  of_bool
    (if is_small a && is_small b
     then small a <= small b
     else int_compare_slow a b <= 0)

let[@inline] lean_int_dec_nonneg (a : lean_int) =
  of_bool (not (int_is_neg a))

let[@inline never] nat_abs_slow a =
  if is_small a then nat_of_mag min_int_mag else nat_of_mag (to_big a).mag

let[@inline] lean_nat_abs (a : lean_int) : nat =
  if is_small a && small a >= 0
  then a
  else if is_small a && small a <> min_int
  then of_small (- small a)
  else nat_abs_slow a

let lean_int_to_nat (a : lean_int) : nat = if int_is_neg a then zero else a

let lean_int_trailing_zeros (a : lean_int) : nat =
  if is_zero a then zero else of_small (mag_trailing_zeros (int_mag a))

let int_to_decimal (a : lean_int) =
  if is_small a
  then Int.to_string (small a)
  else
    let s = mag_to_decimal (int_mag a) in
    if int_is_neg a then "-" ^ s else s

let int_of_decimal s =
  if String.length s > 1 && s.[0] = '-'
  then
    let digits = String.sub s 1 (String.length s - 1) in
    Option.map lean_int_neg (nat_of_decimal digits)
  else nat_of_decimal s

(* Fixed-width integers. Signed integers are passed as their two's complement
   bits, in the same way as unsigned ones. *)

let[@inline never] low_bits_big (a : lean_int) =
  let b = to_big a in
  let l = low63 b.mag in
  if b.neg then -l else l

let[@inline] low_bits_int (a : lean_int) =
  if is_small a then small a else low_bits_big a

let[@inline never] low64_big (a : lean_int) =
  let b = to_big a in
  let w = word64 b.mag 0 in
  if b.neg then Int64.neg w else w

let[@inline] low64 (a : lean_int) =
  if is_small a then Int64.of_int (small a) else low64_big a

let[@inline] lean_uint8_of_nat (n : nat) = untag (low_bits_int n land 0xff)

let[@inline] lean_uint16_of_nat (n : nat) = untag (low_bits_int n land 0xffff)

let[@inline] lean_uint32_of_nat (n : nat) =
  untag (low_bits_int n land 0xffff_ffff)

let[@inline] lean_uint64_of_nat (n : nat) = unbox_int64 (low64 n)

let[@inline] lean_usize_of_nat (n : nat) =
  unbox_nativeint (Int64.to_nativeint (low64 n))

let lean_uint8_of_nat_mk = lean_uint8_of_nat

let lean_uint16_of_nat_mk = lean_uint16_of_nat

let lean_uint32_of_nat_mk = lean_uint32_of_nat

let lean_uint64_of_nat_mk = lean_uint64_of_nat

let lean_usize_of_nat_mk = lean_usize_of_nat

let lean_int8_of_nat = lean_uint8_of_nat

let lean_int16_of_nat = lean_uint16_of_nat

let lean_int32_of_nat = lean_uint32_of_nat

let lean_int64_of_nat = lean_uint64_of_nat

let lean_isize_of_nat = lean_usize_of_nat

let lean_int8_of_int = lean_uint8_of_nat

let lean_int16_of_int = lean_uint16_of_nat

let lean_int32_of_int = lean_uint32_of_nat

let lean_int64_of_int = lean_uint64_of_nat

let lean_isize_of_int = lean_usize_of_nat

let[@inline] lean_uint8_to_nat (x : int#) : nat = of_small (tag x)

let[@inline] lean_uint16_to_nat (x : int#) : nat = of_small (tag x)

let[@inline] lean_uint32_to_nat (x : int#) : nat = of_small (tag x)

let[@inline never] nat_of_big_uint64 x = nat_of_mag (mag_of_uint64 x)

let[@inline] nat_of_uint64 x =
  if Int64.shift_right_logical x 62 = 0L
  then of_small (Int64.to_int x)
  else nat_of_big_uint64 x

let[@inline never] int_of_big_int64 x =
  let neg = Int64.compare x 0L < 0 in
  int_of_mag neg (mag_of_uint64 (if neg then Int64.neg x else x))

let[@inline] int_of_int64 x =
  match Int64.shift_right x 62 with
  | 0L | -1L -> of_small (Int64.to_int x)
  | _ -> int_of_big_int64 x

let[@inline] lean_uint64_to_nat x : nat = nat_of_uint64 (box_int64 x)

let[@inline] lean_usize_to_nat x : nat =
  nat_of_uint64 (Int64.of_nativeint (box_nativeint x))

let[@inline] sign_extend x width =
  let v = tag x in
  of_small (if v >= 1 lsl (width - 1) then v - (1 lsl width) else v)

let[@inline] lean_int8_to_int (x : int#) : lean_int = sign_extend x 8

let[@inline] lean_int16_to_int (x : int#) : lean_int = sign_extend x 16

let[@inline] lean_int32_to_int (x : int#) : lean_int = sign_extend x 32

let[@inline] lean_int64_to_int_sint x : lean_int = int_of_int64 (box_int64 x)

let[@inline] lean_isize_to_int x : lean_int =
  int_of_int64 (Int64.of_nativeint (box_nativeint x))

(* Conversions, for the rest of the runtime and for [Lean_types] *)

let[@inline] nat_of_int (n : int) : nat = of_small n

let[@inline] small_nat_to_int (n : nat) : int = small n

let[@inline] int_of_int (n : int) : lean_int = of_small n

let[@inline] small_int_to_int (n : lean_int) : int = small n

let[@inline] int_is_small (n : lean_int) = is_small n

let to_int_opt (x : Obj.t) = if is_small x then Some (small x) else None

let nat_to_int_opt : nat -> int option = to_int_opt

let int_to_int_opt : lean_int -> int option = to_int_opt

let nat_to_decimal = lean_nat_big_to_decimal

let[@inline] index (n : nat) =
  if is_small n then small_nat_to_int n else max_int

(* Lean's runtime ends the program when it cannot allocate, and so does this
   function. *)
let[@inline never] out_of_memory () = Lean_exit.internal_panic "out of memory"

let[@inline] count (n : nat) ~limit =
  if is_small n && small_nat_to_int n <= limit
  then small_nat_to_int n
  else out_of_memory ()

(* For [n] below [2^below_bits], Lean computes the size in bytes of a block of
   [n] words after a three-word header. That computation overflows for [n] of
   [2^61 - 3] or more. *)
let[@inline never] count_words_failed (n : nat) ~below_bits =
  let two_to bits = lean_nat_shiftl (nat_of_int 1) (nat_of_int bits) in
  if
    to_bool (lean_nat_dec_le (lean_nat_sub (two_to 61) (nat_of_int 3)) n)
    && to_bool (lean_nat_dec_lt n (two_to below_bits))
  then Lean_exit.internal_panic "integer overflow in runtime computation"
  else out_of_memory ()

let[@inline] count_words (n : nat) ~limit ~below_bits =
  if is_small n && small_nat_to_int n <= limit
  then small_nat_to_int n
  else count_words_failed n ~below_bits
