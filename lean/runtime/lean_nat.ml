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


(* Natural numbers and integers for the Lean runtime, which [Lean_runtime]
   includes: see [lean_runtime.mli] for the conventions.

   A [Nat] or an [Int] that fits an OxCaml [int] is that immediate. Any other
   is a [big]: a block holding a sign and a magnitude, which is an array of
   31-bit limbs, least significant first, whose last limb is not zero. A big
   [Nat] has [neg = false] and is also the big [Int] of the same value. Limb
   arrays are never mutated once a [big] holds them.

   Lean values are typed [Obj.t] here, never [int]: OxCaml does not scan
   values of type [int], so a big number must never be typed [int]. *)

external untag : int -> int# = "%untag_int"

external tag : int# -> int = "%tag_int"

external box_int64 : int64_u -> int64 = "%box_int64"

external unbox_int64 : int64 -> int64_u = "%unbox_int64"

external box_nativeint : nativeint_u -> nativeint = "%box_nativeint"

external unbox_nativeint : nativeint -> nativeint_u = "%unbox_nativeint"

type nat = Obj.t

type lean_int = Obj.t

type big =
  { neg : bool;
    mag : int array
  }

let[@inline] is_small (x : Obj.t) = Obj.is_int x

(* These are the identity and not [Obj.obj] and [Obj.repr], which the
   optimiser will not see through: with them the results of small arithmetic,
   and [zero] and [one], would not be known to be immediate. [small] is only to
   be applied to what [is_small] holds of. *)
external small : Obj.t -> int = "%identity"

external of_small : int -> Obj.t = "%identity"

(* Division that does not check for a zero divisor: only to be applied where
   the divisor has just been compared with zero, which the optimiser does not
   remember when it meets the check of [/] and [mod]. *)
external unsafe_div : int -> int -> int = "%int_unsafe_div"

external unsafe_rem : int -> int -> int = "%int_unsafe_mod"

let[@inline] to_big (x : Obj.t) : big = Obj.obj x

let[@inline] of_big (b : big) : Obj.t = Obj.repr b

let[@inline] of_bool b = untag (Bool.to_int b)

let zero = of_small 0

let one = of_small 1

(* Internal panics. Lean's [lean_internal_panic] prints its message on the
   standard error that the process started with, whatever Lean code has put in
   its place, then aborts if the environment variable [LEAN_ABORT_ON_PANIC] is
   set, with any value, and otherwise calls C's [exit] with status 1, on
   whatever thread it is. Nothing can catch it. *)

external sys_exit : int -> 'a @@ portable = "caml_sys_exit"

let rec sleep_forever () =
  (try Unix.sleep 1 with Unix.Unix_error _ -> ());
  sleep_forever ()

(* What Lean code writes on standard output is written before a panic, as in
   Lean, even one that aborts. *)
let flush_stdout () = try Out_channel.flush Out_channel.stdout with _ -> ()

(* As C's [abort], but SIGABRT goes to the process, and so to a thread that
   need not be this one, which waits for it. A handler that the program set is
   not run. *)
let[@inline never] abort () =
  flush_stdout ();
  (try
     Sys.Safe.set_signal Sys.sigabrt Signal_default;
     ignore (Unix.sigprocmask SIG_UNBLOCK [Sys.sigabrt] : int list)
   with _ -> ());
  Unix.kill (Unix.getpid ()) Sys.sigabrt;
  sleep_forever ()

(* The end of the process has one owner, the first domain to decide to end
   it, whether by [IO.Process.exit], an internal panic, an exception that
   escapes [main] or [main] returning: [owner] is its number, or -1 while
   there is none. Only the owner goes on. A domain that finds another owner
   blocks until the process has ended, so that two domains never end it at
   once and the status is the owner's. *)
let owner = Atomic.make (-1)

(* Whether this domain owned the end of the process already. *)
let claim_exit () =
  let self = (Domain.self () :> int) in
  if Atomic.compare_and_set owner (-1) self
  then false
  else if Atomic.get owner = self
  then true
  else sleep_forever ()

let wait_for_tasks_at_exit () =
  let owner = Atomic.get owner in
  if owner = -1
  then true
  else if owner = (Domain.self () :> int)
  then false
  else sleep_forever ()

(* C's [exit] drops what it cannot write, as to a full pipe that does not
   block, where [flush_all], given to [at_exit], would raise
   [Sys_blocked_io]: closing the channel drops its buffer. *)
let flush_or_drop channel =
  try Out_channel.flush channel with
  | Sys_blocked_io -> close_out_noerr channel
  | _ -> ()

(* After [Lean_task.finalize], which was given to [Domain.Safe.at_exit]
   later, and so runs first: the end of a process whose tasks have finished
   is claimed like any other. *)
let () =
  Domain.Safe.at_exit (fun () ->
      ignore (claim_exit () : bool);
      flush_or_drop Out_channel.stdout;
      flush_or_drop Out_channel.stderr)

(* [exit] flushes the channels, as C's [exit] flushes [stdio], and runs the
   functions given to [at_exit]. It raises only what they raise. The standard
   library runs those functions on the main domain only, so it is only called
   there. *)
let exit_on_main_domain : int -> 'a = Obj.magic_portable Stdlib.exit

let flush_standard_channels () =
  flush_stdout ();
  try Out_channel.flush Out_channel.stderr with _ -> ()

let exit_now status =
  (* Already the owner, this domain is running the functions given to
     [at_exit], one of which ends the process. *)
  if (not (claim_exit ())) && Domain.is_main_domain ()
  then (try exit_on_main_domain status with _ -> ());
  flush_standard_channels ();
  sys_exit status

(* One write of the whole line, so that a domain that ends the process
   meanwhile, and flushes, cannot leave the line without its end. *)
let prerr_line line =
  prerr_string (line ^ "\n");
  flush stderr

(* Lean's message for a stack that overflows, after which it aborts. *)
let[@inline never] stack_overflow () =
  (try
     prerr_string "\nStack overflow detected. Aborting.\n";
     flush stderr
   with _ -> ());
  abort ()

let[@inline never] internal_panic message =
  flush_stdout ();
  (try prerr_line ("INTERNAL PANIC: " ^ message) with _ -> ());
  if Option.is_some (Sys.getenv_opt "LEAN_ABORT_ON_PANIC") then abort ();
  exit_now 1


(* Magnitudes *)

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

(* The [bits] bits of [m] from bit [off]. *)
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
  let s = bits - bit_length b.(n - 1) in
  let v = shift_left_raw b 0 s (n + 1) in
  let u = shift_left_raw a 0 s (Array.length a + 1) in
  let q = Array.make (m + 1) 0 in
  let vtop = v.(n - 1) and v2 = v.(n - 2) in
  for j = m downto 0 do
    let num = (u.(j + n) lsl bits) lor u.(j + n - 1) in
    let rec adjust qhat rhat =
      if rhat < base
         && (qhat >= base || qhat * v2 > (rhat lsl bits) lor u.(j + n - 2))
      then adjust (qhat - 1) (rhat + vtop)
      else qhat
    in
    let qhat = adjust (num / vtop) (num mod vtop) in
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

let pad9 b n =
  let s = Int.to_string n in
  Buffer.add_string b (String.make (9 - String.length s) '0');
  Buffer.add_string b s

let mag_to_decimal m =
  let rec chunks m acc =
    if Array.length m = 0
    then acc
    else
      let q, r = mag_divmod_limb m 1_000_000_000 in
      chunks q (r :: acc)
  in
  match chunks m [] with
  | [] -> "0"
  | top :: rest ->
    let b = Buffer.create ((9 * List.length rest) + 9) in
    Buffer.add_string b (Int.to_string top);
    List.iter (pad9 b) rest;
    Buffer.contents b

let is_digit c = c >= '0' && c <= '9'

(* The digits of [s] from [start] to [stop], skipping underscores. *)
let mag_of_digits s start stop =
  let rec go m i =
    if i >= stop
    then m
    else
      let rec chunk i v p =
        if i >= stop || p = 1_000_000_000
        then i, v, p
        else if s.[i] = '_'
        then chunk (i + 1) v p
        else chunk (i + 1) ((v * 10) + Char.code s.[i] - 48) (p * 10)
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
  then internal_panic "Nat.shiftl exponent is too big"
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
    else internal_panic "Nat.pow exponent is too big"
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

let nat_of_digits s start stop =
  if stop - start <= 18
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
    internal_panic "lean_cstr_to_nat/lean_cstr_to_int: not a decimal numeral"

(* A Lean [String.Slice]: a string and the byte offsets of its start and stop,
   which are positions of the string. *)
type slice =
  { str : string;
    start : nat;
    stop : nat
  }

(* [String.Slice.toNat?]: digits, with single underscores between them. *)
let lean_string_slice_to_nat (slice : slice) : nat option =
  let s = slice.str in
  let start = small slice.start and stop = small slice.stop in
  let rec valid i prev_digit =
    if i >= stop
    then prev_digit
    else if is_digit s.[i]
    then valid (i + 1) true
    else s.[i] = '_' && prev_digit && valid (i + 1) false
  in
  if start < stop && valid start false
  then Some (nat_of_mag (mag_of_digits s start stop))
  else None

let lean_system_platform_nbits () : nat = of_small 64

(* Lean's tag is an [unsigned], of 32 bits, that of an immediate included. *)
let lean_obj_tag_nat (x : Obj.t) : nat =
  if Obj.is_int x
  then of_small (small x land 0xffff_ffff)
  else of_small (Obj.tag x)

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

let lean_int_big_to_decimal (a : lean_int) =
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

let lean_cstr_to_int (s : string) : lean_int =
  match int_of_decimal s with
  | Some n -> n
  | None ->
    internal_panic "lean_cstr_to_nat/lean_cstr_to_int: not a decimal numeral"

(* Fixed-width integers. Signed ones are passed as their two's complement
   bits, like unsigned ones. *)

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

let to_int_opt (x : Obj.t) = if is_small x then Some (small x) else None

let nat_to_decimal = lean_nat_big_to_decimal

let int_to_decimal = lean_int_big_to_decimal
