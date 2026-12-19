(******************************************************************************
 *                                   OxCaml                                   *
 *                                Jane Street                                 *
 * -------------------------------------------------------------------------- *
 *                             Apache License 2.0                             *
 *                                                                            *
 * Copyright (c) 2026 Jane Street Group LLC                                   *
 * opensource-contacts@janestreet.com                                         *
 *                                                                            *
 * Parts of this file are derived from Lean 4, which is                       *
 * Copyright (c) Microsoft Corporation, Lean FRO, LLC, Amazon.com, Inc. or    *
 * its affiliates, and other contributors, and is released under the Apache   *
 * License, Version 2.0. Those parts have been modified.                      *
 *                                                                            *
 * Licensed under the Apache License, Version 2.0 (the "License"); you may    *
 * not use this file except in compliance with the License. You may obtain a  *
 * copy of the License in the file LICENSE in this directory, or at           *
 *                                                                            *
 *     http://www.apache.org/licenses/LICENSE-2.0                             *
 *                                                                            *
 * Unless required by applicable law or agreed to in writing, software        *
 * distributed under the License is distributed on an "AS IS" BASIS, WITHOUT  *
 * WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied. See the   *
 * License for the specific language governing permissions and limitations    *
 * under the License.                                                         *
 ******************************************************************************)

(* The Lean runtime, for Lean code compiled by OxCaml. See [lean_runtime.mli]
   for how the compiler calls these functions.

   A [String] is an OxCaml string containing UTF-8. The representations of the
   other types are described in [lean_nat.ml] ([Nat] and [Int]),
   [lean_sarray.ml] ([ByteArray] and [FloatArray]), [lean_array.ml] ([Array])
   and [lean_thunk.ml] ([Thunk]). There is no reference counting, so every
   update of a string makes a copy. *)

include Lean_nat
include Lean_io
open Lean_hash

external tag : int# -> int = "%tag_int"

external untag : int -> int# = "%untag_int"

external box_int64 : int64_u -> int64 = "%box_int64"

external unbox_int64 : int64 -> int64_u = "%unbox_int64"

external box_nativeint : nativeint_u -> nativeint = "%box_nativeint"

external unbox_nativeint : nativeint -> nativeint_u = "%unbox_nativeint"

external box_float : float# -> float = "%box_float"

external unbox_float : float -> float# = "%unbox_float"

external box_float32 : float32_u -> float32 = "%box_float32"

external unbox_float32 : float32 -> float32_u = "%unbox_float32"

type 'a lean_array = Lean_array.t

(* A Lean value of type ['a] as a [Lean_value.t], and back. *)
let[@inline] of_value (x : Lean_value.t) : 'a = Obj.obj (Lean_value.to_obj x)

let[@inline] to_value (x : 'a) : Lean_value.t =
  Lean_value.unsafe_from_obj (Obj.repr x)

(* Arithmetic directly on untagged and unboxed integers. On the tagged or boxed
   forms, it costs instructions that the optimiser does not remove, and the
   unsigned operations of [Int64] and [Nativeint] are not single instructions.
   The divisions here do not check for a zero divisor, so they must only be
   applied where the divisor has just been compared with zero. *)

module Int_u = struct
  external add : int# -> int# -> int# = "%int#_add"

  external sub : int# -> int# -> int# = "%int#_sub"

  external mul : int# -> int# -> int# = "%int#_mul"

  external unsafe_div : int# -> int# -> int# = "%int#_unsafe_div"

  external unsafe_rem : int# -> int# -> int# = "%int#_unsafe_mod"

  external logand : int# -> int# -> int# = "%int#_and"

  external logor : int# -> int# -> int# = "%int#_or"

  external logxor : int# -> int# -> int# = "%int#_xor"

  external shift_left : int# -> int -> int# = "%int#_lsl"

  external shift_right : int# -> int -> int# = "%int#_asr"

  external shift_right_logical : int# -> int -> int# = "%int#_lsr"

  external equal : int# -> int# -> bool = "%int#_equal"

  external lt : int# -> int# -> bool = "%int#_lessthan"

  external le : int# -> int# -> bool = "%int#_lessequal"
end

module Int64_u = struct
  external equal : int64_u -> int64_u -> bool = "%int64#_equal"

  external unsafe_div : int64_u -> int64_u -> int64_u = "%int64#_unsafe_div"

  external unsafe_rem : int64_u -> int64_u -> int64_u = "%int64#_unsafe_mod"

  external unsafe_unsigned_div : int64_u -> int64_u -> int64_u
    = "%int64#_unsafe_unsigned_div"

  external unsafe_unsigned_rem : int64_u -> int64_u -> int64_u
    = "%int64#_unsafe_unsigned_mod"

  external unsigned_lt : int64_u -> int64_u -> bool
    = "%int64#_unsigned_lessthan"

  external unsigned_le : int64_u -> int64_u -> bool
    = "%int64#_unsigned_lessequal"
end

module Nativeint_u = struct
  external equal : nativeint_u -> nativeint_u -> bool = "%nativeint#_equal"

  external unsafe_div : nativeint_u -> nativeint_u -> nativeint_u
    = "%nativeint#_unsafe_div"

  external unsafe_rem : nativeint_u -> nativeint_u -> nativeint_u
    = "%nativeint#_unsafe_mod"

  external unsafe_unsigned_div : nativeint_u -> nativeint_u -> nativeint_u
    = "%nativeint#_unsafe_unsigned_div"

  external unsafe_unsigned_rem : nativeint_u -> nativeint_u -> nativeint_u
    = "%nativeint#_unsafe_unsigned_mod"

  external unsigned_lt : nativeint_u -> nativeint_u -> bool
    = "%nativeint#_unsigned_lessthan"

  external unsigned_le : nativeint_u -> nativeint_u -> bool
    = "%nativeint#_unsigned_lessequal"
end

(* Helpers *)

let[@inline] of_bool b = untag (Bool.to_int b)

let[@inline] to_bool b = tag b <> 0

let[@inline] u8 x = untag (x land 0xff)

let[@inline] u16 x = untag (x land 0xffff)

let[@inline] u32 x = untag (x land 0xffff_ffff)

let[@inline] m8 x = Int_u.logand x (untag 0xff)

let[@inline] m16 x = Int_u.logand x (untag 0xffff)

let[@inline] m32 x = Int_u.logand x (untag 0xffff_ffff)

(** The amount of a shift: the low bits of [b] selected by [mask]. *)
let[@inline] shift b mask = tag (Int_u.logand b (untag mask))

let[@inline] sign_extend8 a = (tag a lxor 0x80) - 0x80

let[@inline] sign_extend16 a = (tag a lxor 0x8000) - 0x8000

let[@inline] sign_extend32 a = (tag a lxor 0x8000_0000) - 0x8000_0000

(* The signed value of the bits of an [Int8], [Int16] or [Int32], untagged. *)

let[@inline] sign_extend8_u a =
  Int_u.sub (Int_u.logxor a (untag 0x80)) (untag 0x80)

let[@inline] sign_extend16_u a =
  Int_u.sub (Int_u.logxor a (untag 0x8000)) (untag 0x8000)

let[@inline] sign_extend32_u a =
  Int_u.sub (Int_u.logxor a (untag 0x8000_0000)) (untag 0x8000_0000)

let[@inline] b64 a = box_int64 a

let[@inline] u64 a = unbox_int64 a

let[@inline] bsz a = box_nativeint a

let[@inline] usz a = unbox_nativeint a

let[@inline] int64_u_of_int i = u64 (Int64.of_int i)

let[@inline] nativeint_u_of_int i = usz (Nativeint.of_int i)

(** A [USize] as an index, where any value above [max_int] is out of bounds. *)
let[@inline] usize_to_int i =
  let n = bsz i in
  if Nativeint.compare n 0n < 0 then max_int
  else
    let i = Nativeint.to_int n in
    if i < 0 then max_int else i

(** A [Nat] as an index, where a big [Nat] is out of bounds for every array and
    string. *)
let[@inline] index (n : nat) =
  if is_small n then small_nat_to_int n else max_int

(* Lean's runtime ends the program when it cannot allocate, and so does this
   function. *)
let[@inline never] out_of_memory () = Lean_exit.internal_panic "out of memory"

(** A [Nat] as a number of elements to allocate, where no block holds more than
    [limit] elements. As in Lean, any number that cannot be allocated ends the
    program with an out-of-memory error, and is never truncated to a smaller
    number. *)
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

(** As [count], for elements of one word each. Lean reads their number from a
    [Nat] below [2^below_bits]. *)
let[@inline] count_words (n : nat) ~limit ~below_bits =
  if is_small n && small_nat_to_int n <= limit
  then small_nat_to_int n
  else count_words_failed n ~below_bits

(* The position of the highest set bit of [n], which must not be negative, or
   zero for zero. *)
let log2_int n = Int.max 0 (bit_length n - 1)

let log2_int64 n =
  if Int64.compare n 0L < 0
  then 63
  else if Int64.compare n 2L < 0
  then 0
  else 1 + log2_int (Int64.to_int (Int64.shift_right_logical n 1))

let log2_nativeint n = log2_int64 (Int64.of_nativeint n)

(* Panics *)

external supports_backtrace : unit -> bool = "lean_supports_backtrace"
[@@noalloc]

(* Lean writes the output of a panic to its own standard error, which a program
   can replace, unless the panic is about to end the process. In that case Lean
   writes to the standard error of the process with C++'s [std::cerr], which
   first flushes standard output. As in Lean, a line that cannot be written is
   lost and the panic continues. *)
let panic_eprintln ~direct line =
  try
    if direct
    then (
      Lean_exit.flush_stdout ();
      Lean_exit.prerr_line line)
    else
      let (_ : unit io) = (lean_get_stderr ()).put_str (line ^ "\n") () in
      ()
  with _ -> ()

(* The frames are OxCaml frames, which have names and positions only in code
   compiled with [-g]. *)
let[@inline never] print_backtrace ~direct =
  if not (supports_backtrace ())
  then panic_eprintln ~direct "(stack trace unavailable)"
  else
    let frames =
      match Printexc.backtrace_slots (Printexc.get_callstack 100) with
      | None -> []
      | Some slots ->
        List.filter_map (Printexc.Slot.format 1) (Array.to_list slots)
    in
    match frames with
    | [] -> panic_eprintln ~direct "(stack trace unavailable)"
    | _ :: _ -> List.iter (panic_eprintln ~direct) frames

(* Prints the message of a panic, followed by a backtrace unless
   [LEAN_BACKTRACE] is [0]. *)
let report_panic ~direct msg =
  panic_eprintln ~direct msg;
  if supports_backtrace ()
  then
    match Sys.getenv_opt "LEAN_BACKTRACE" with
    | Some "0" -> ()
    | Some _ | None ->
      panic_eprintln ~direct "backtrace:";
      print_backtrace ~direct

let abort_on_panic () = Option.is_some (Sys.getenv_opt "LEAN_ABORT_ON_PANIC")

let lean_panic_fn default (msg : string) =
  let direct = abort_on_panic () in
  report_panic ~direct msg;
  if direct then Lean_exit.abort ();
  default

let lean_panic_fn_borrowed default msg = lean_panic_fn default msg

(* [Promise.result!] of a promise dropped without being resolved. Lean prints
   the panic on the standard error of the process, then either aborts or blocks
   the thread indefinitely. *)
let lean_option_get_or_block (value : Lean_value.t option) =
  match value with
  | Some value -> value
  | None ->
    report_panic ~direct:true
      "PANIC: Promise.result!: promise has been dropped without ever being \
       resolved";
    if abort_on_panic () then Lean_exit.abort ();
    Lean_exit.sleep_forever ()

let index_panic default = lean_panic_fn default "Error: index out of bounds"

(* Lean uses the unchecked operations on arrays only where it has a proof that
   the index is in bounds, and its own runtime does not check the index. Here
   the index is checked, and an index out of bounds ends the program. The valid
   indices are those below [size]. An index of [max_int] stands for any greater
   index too (see [index] and [usize_to_int]). *)
let[@inline never] out_of_bounds i ~size =
  Lean_exit.prerr_line
    (Printf.sprintf
       "INTERNAL PANIC: out of bounds in an unchecked array access: index \
        %d%s outside [0,%d)"
       i
       (if i = max_int then " or greater" else "")
       size);
  Lean_exit.abort ()

let lean_sorry (_ : int#) = Lean_exit.internal_panic "executed 'sorry'"

(* Floats *)

external float32_of_float : float -> float32 = "%float32offloat"

external float_of_float32 : float32 -> float = "%floatoffloat32"

external float32_of_int : int -> float32 = "%float32ofint"

external float32_of_int64_boxed : int64 -> float32
  = "caml_float32_of_int64_bytecode" "caml_float32_of_int64"
  [@@unboxed] [@@noalloc]

external float32_of_bits : int32 -> float32
  = "caml_float32_of_bits_bytecode" "caml_float32_of_bits"
  [@@unboxed] [@@noalloc]

external float32_to_bits : float32 -> int32
  = "caml_float32_to_bits_bytecode" "caml_float32_to_bits"
  [@@unboxed] [@@noalloc]

external f32_add : float32 -> float32 -> float32 = "%addfloat32"

external f32_sub : float32 -> float32 -> float32 = "%subfloat32"

external f32_mul : float32 -> float32 -> float32 = "%mulfloat32"

external f32_div : float32 -> float32 -> float32 = "%divfloat32"

external f32_neg : float32 -> float32 = "%negfloat32"

external f32_abs : float32 -> float32 = "%absfloat32"

external f32_eq : float32 -> float32 -> bool = "%eqfloat32"

external f32_lt : float32 -> float32 -> bool = "%ltfloat32"

external f32_le : float32 -> float32 -> bool = "%lefloat32"

let[@inline] f a = box_float a

let[@inline] uf a = unbox_float a

let[@inline] f32 a = float_of_float32 (box_float32 a)

let[@inline] uf32 a = unbox_float32 (float32_of_float a)

let[@inline] float_of_int_u i = uf (Float.of_int i)

let[@inline] float32_of_int_u i = unbox_float32 (float32_of_int i)

let[@inline] float32_of_int64 i = unbox_float32 (float32_of_int64_boxed i)

(* Unsigned conversions round only once: the halved value keeps the lost bit as
   a sticky bit. *)
let float_of_uint64 i =
  if Int64.compare i 0L >= 0 then Int64.to_float i
  else
    let h = Int64.logor (Int64.shift_right_logical i 1) (Int64.logand i 1L) in
    2. *. Int64.to_float h

let float32_of_uint64 i =
  if Int64.compare i 0L >= 0 then float32_of_int64 i
  else
    let h = Int64.logor (Int64.shift_right_logical i 1) (Int64.logand i 1L) in
    let h = float32_of_int64_boxed h in
    unbox_float32 (f32_add h h)

let two63 = 9223372036854775808.

let float_to_uint64 a =
  if not (0. <= a) then 0L
  else if a < two63 then Int64.of_float a
  else if a < 2. *. two63 then
    Int64.add (Int64.of_float (a -. two63)) Int64.min_int
  else -1L

let float_to_int64 a =
  if Float.is_nan a then 0L
  else if -.two63 < a then
    if a < two63 then Int64.of_float a else Int64.max_int
  else Int64.min_int

let[@inline] float_to_unsigned a limit =
  if 0. <= a then if a < Float.of_int limit then Float.to_int a else limit - 1
  else 0

let[@inline] float_to_signed a half =
  if Float.is_nan a then 0
  else if -.Float.of_int half -. 1. < a then
    if a < Float.of_int half then Float.to_int a else half - 1
  else -half

let[@inline] lean_float_add a b = uf (Float.add (f a) (f b))
let[@inline] lean_float_sub a b = uf (Float.sub (f a) (f b))
let[@inline] lean_float_mul a b = uf (Float.mul (f a) (f b))
let[@inline] lean_float_div a b = uf (Float.div (f a) (f b))
let[@inline] lean_float_negate a = uf (Float.neg (f a))
let[@inline] lean_float_beq a b = of_bool (f a = f b)
let[@inline] lean_float_decLt a b = of_bool (f a < f b)
let[@inline] lean_float_decLe a b = of_bool (f a <= f b)
let[@inline] lean_float_isnan a = of_bool (Float.is_nan (f a))
let[@inline] lean_float_isfinite a = of_bool (Float.is_finite (f a))
let[@inline] lean_float_isinf a = of_bool (Float.abs (f a) = Float.infinity)
let[@inline] lean_float_to_float32 a = uf32 (f a)
let[@inline] lean_float32_to_float a = uf (f32 a)
let[@inline] lean_float_to_uint8 a = untag (float_to_unsigned (f a) 0x100)
let[@inline] lean_float_to_uint16 a = untag (float_to_unsigned (f a) 0x10000)

let[@inline] lean_float_to_uint32 a =
  untag (float_to_unsigned (f a) 0x1_0000_0000)

let[@inline] lean_float_to_uint64 a = u64 (float_to_uint64 (f a))

let[@inline] lean_float_to_usize a =
  usz (Int64.to_nativeint (float_to_uint64 (f a)))

let[@inline] lean_float_to_int8 a = u8 (float_to_signed (f a) 0x80)
let[@inline] lean_float_to_int16 a = u16 (float_to_signed (f a) 0x8000)
let[@inline] lean_float_to_int32 a = u32 (float_to_signed (f a) 0x8000_0000)
let[@inline] lean_float_to_int64 a = u64 (float_to_int64 (f a))

let[@inline] lean_float_to_isize a =
  usz (Int64.to_nativeint (float_to_int64 (f a)))

let lean_float_to_string a =
  if Float.is_nan (f a) then "NaN" else Printf.sprintf "%f" (f a)

(* Lean's canonical quiet NaN. [Float.nan] has other bits. *)
let quiet_nan = Int64.float_of_bits 0x7ff8_0000_0000_0000L

let lean_float_of_bits a =
  let x = Int64.float_of_bits (b64 a) in
  uf (if Float.is_nan x then quiet_nan else x)

let lean_float_to_bits a =
  let x = f a in
  u64
    (if Float.is_nan x then 0x7ff8_0000_0000_0000L
     else Int64.bits_of_float x)

(* [x] times two to the power [i], rounded once. For an exponent that does not
   fit in 32 bits, Lean's C function loses NaNs, infinities and the sign of
   zero. Here such an exponent is clamped to a bound beyond which every finite
   number has already overflowed or underflowed. *)
let scaleb x (i : lean_int) =
  let bound = 4096 in
  let n =
    if int_is_small i
    then max (-bound) (min bound (small_int_to_int i))
    else if int_is_neg i
    then -bound
    else bound
  in
  Float.ldexp x n

let lean_float_scaleb a i = uf (scaleb (f a) i)

let frexp x : float * lean_int =
  let m, e = Float.frexp x in
  m, int_of_int (if Float.is_finite x then e else 0)

let lean_float_frexp a = frexp (f a)

(* The comparisons that decide the common case come first. The sign of a zero is
   read from its bits, because [Float.sign_bit] is a call to C. *)
let[@inline] negative a = Int64.compare (Int64.bits_of_float a) 0L < 0

let[@inline] minimum a b =
  if a < b
  then a
  else if b < a
  then b
  else if a = b
  then if negative a then a else b
  else a +. b

let[@inline] maximum a b =
  if a > b
  then a
  else if b > a
  then b
  else if a = b
  then if negative a then b else a
  else a +. b

let[@inline] number op a b =
  match Float.is_nan a, Float.is_nan b with
  | true, true -> a +. b
  | true, false -> b
  | false, true -> a
  | false, false -> op a b

let lean_float_minimum a b = uf (minimum (f a) (f b))
let lean_float_maximum a b = uf (maximum (f a) (f b))
let lean_float_minimum_number a b = uf (number minimum (f a) (f b))
let lean_float_maximum_number a b = uf (number maximum (f a) (f b))

(* [Float32]: conversions through [float] are exact. *)

let[@inline] g a = box_float32 a

let[@inline] lean_float32_add a b = unbox_float32 (f32_add (g a) (g b))
let[@inline] lean_float32_sub a b = unbox_float32 (f32_sub (g a) (g b))
let[@inline] lean_float32_mul a b = unbox_float32 (f32_mul (g a) (g b))
let[@inline] lean_float32_div a b = unbox_float32 (f32_div (g a) (g b))
let[@inline] lean_float32_negate a = unbox_float32 (f32_neg (g a))
let[@inline] lean_float32_beq a b = of_bool (f32_eq (g a) (g b))
let[@inline] lean_float32_decLt a b = of_bool (f32_lt (g a) (g b))
let[@inline] lean_float32_decLe a b = of_bool (f32_le (g a) (g b))
let[@inline] lean_float32_isnan a = of_bool (Float.is_nan (f32 a))
let[@inline] lean_float32_isfinite a = of_bool (Float.is_finite (f32 a))
let[@inline] lean_float32_isinf a =
  of_bool (Float.abs (f32 a) = Float.infinity)
let[@inline] lean_float32_to_uint8 a = untag (float_to_unsigned (f32 a) 0x100)

let[@inline] lean_float32_to_uint16 a =
  untag (float_to_unsigned (f32 a) 0x10000)

let[@inline] lean_float32_to_uint32 a =
  untag (float_to_unsigned (f32 a) 0x1_0000_0000)

let[@inline] lean_float32_to_uint64 a = u64 (float_to_uint64 (f32 a))

let[@inline] lean_float32_to_usize a =
  usz (Int64.to_nativeint (float_to_uint64 (f32 a)))

let[@inline] lean_float32_to_int8 a = u8 (float_to_signed (f32 a) 0x80)
let[@inline] lean_float32_to_int16 a = u16 (float_to_signed (f32 a) 0x8000)

let[@inline] lean_float32_to_int32 a =
  u32 (float_to_signed (f32 a) 0x8000_0000)

let[@inline] lean_float32_to_int64 a = u64 (float_to_int64 (f32 a))

let[@inline] lean_float32_to_isize a =
  usz (Int64.to_nativeint (float_to_int64 (f32 a)))

let lean_float32_to_string a =
  if Float.is_nan (f32 a) then "NaN" else Printf.sprintf "%f" (f32 a)

let lean_float32_of_bits a =
  let x = float32_of_bits (Int32.of_int (tag a)) in
  if Float.is_nan (float_of_float32 x) then uf32 Float.nan
  else unbox_float32 x

let lean_float32_to_bits a =
  let x = g a in
  if Float.is_nan (float_of_float32 x) then untag 0x7fc0_0000
  else u32 (Int32.to_int (float32_to_bits x))

let lean_float32_scaleb a i = uf32 (scaleb (f32 a) i)

let lean_float32_frexp a : float32 * lean_int =
  let m, e = frexp (f32 a) in
  float32_of_float m, e

let lean_float32_minimum a b = uf32 (minimum (f32 a) (f32 b))
let lean_float32_maximum a b = uf32 (maximum (f32 a) (f32 b))
let lean_float32_minimum_number a b = uf32 (number minimum (f32 a) (f32 b))
let lean_float32_maximum_number a b = uf32 (number maximum (f32 a) (f32 b))

(* Fixed-width integers *)

(* [UInt8] *)

let[@inline] lean_uint8_add a b = m8 (Int_u.add a b)
let[@inline] lean_uint8_sub a b = m8 (Int_u.sub a b)
let[@inline] lean_uint8_mul a b = m8 (Int_u.mul a b)

let[@inline] lean_uint8_div a b =
  if Int_u.equal b (untag 0) then untag 0 else m8 (Int_u.unsafe_div a b)

let[@inline] lean_uint8_mod a b =
  if Int_u.equal b (untag 0) then a else m8 (Int_u.unsafe_rem a b)
let[@inline] lean_uint8_land a b = m8 (Int_u.logand a b)
let[@inline] lean_uint8_lor a b = m8 (Int_u.logor a b)
let[@inline] lean_uint8_xor a b = m8 (Int_u.logxor a b)
let[@inline] lean_uint8_shift_left a b = m8 (Int_u.shift_left a (shift b 7))
let[@inline] lean_uint8_shift_right a b =
  m8 (Int_u.shift_right_logical a (shift b 7))
let[@inline] lean_uint8_complement a = m8 (Int_u.logxor a (untag (-1)))
let[@inline] lean_uint8_neg a = m8 (Int_u.sub (untag 0) a)
let[@inline] lean_uint8_log2 a = untag (log2_int (tag a))
let[@inline] lean_uint8_dec_eq a b = of_bool (Int_u.equal a b)
let[@inline] lean_uint8_dec_lt a b = of_bool (Int_u.lt a b)
let[@inline] lean_uint8_dec_le a b = of_bool (Int_u.le a b)
let[@inline] lean_uint8_to_float a = float_of_int_u (tag a)
let[@inline] lean_uint8_to_float32 a = float32_of_int_u (tag a)
let[@inline] lean_uint8_to_uint16 (a : int#) = a
let[@inline] lean_uint8_to_uint32 (a : int#) = a
let[@inline] lean_uint8_to_uint64 a = int64_u_of_int (tag a)
let[@inline] lean_uint8_to_usize a = nativeint_u_of_int (tag a)

(* [UInt16] *)

let[@inline] lean_uint16_add a b = m16 (Int_u.add a b)
let[@inline] lean_uint16_sub a b = m16 (Int_u.sub a b)
let[@inline] lean_uint16_mul a b = m16 (Int_u.mul a b)

let[@inline] lean_uint16_div a b =
  if Int_u.equal b (untag 0) then untag 0 else m16 (Int_u.unsafe_div a b)

let[@inline] lean_uint16_mod a b =
  if Int_u.equal b (untag 0) then a else m16 (Int_u.unsafe_rem a b)

let[@inline] lean_uint16_land a b = m16 (Int_u.logand a b)
let[@inline] lean_uint16_lor a b = m16 (Int_u.logor a b)
let[@inline] lean_uint16_xor a b = m16 (Int_u.logxor a b)
let[@inline] lean_uint16_shift_left a b = m16 (Int_u.shift_left a (shift b 15))
let[@inline] lean_uint16_shift_right a b =
  m16 (Int_u.shift_right_logical a (shift b 15))
let[@inline] lean_uint16_complement a = m16 (Int_u.logxor a (untag (-1)))
let[@inline] lean_uint16_neg a = m16 (Int_u.sub (untag 0) a)
let[@inline] lean_uint16_log2 a = untag (log2_int (tag a))
let[@inline] lean_uint16_dec_eq a b = of_bool (Int_u.equal a b)
let[@inline] lean_uint16_dec_lt a b = of_bool (Int_u.lt a b)
let[@inline] lean_uint16_dec_le a b = of_bool (Int_u.le a b)
let[@inline] lean_uint16_to_float a = float_of_int_u (tag a)
let[@inline] lean_uint16_to_float32 a = float32_of_int_u (tag a)
let[@inline] lean_uint16_to_uint8 a = u8 (tag a)
let[@inline] lean_uint16_to_uint32 (a : int#) = a
let[@inline] lean_uint16_to_uint64 a = int64_u_of_int (tag a)
let[@inline] lean_uint16_to_usize a = nativeint_u_of_int (tag a)

(* [UInt32] *)

let[@inline] lean_uint32_add a b = m32 (Int_u.add a b)
let[@inline] lean_uint32_sub a b = m32 (Int_u.sub a b)
let[@inline] lean_uint32_mul a b = m32 (Int_u.mul a b)

let[@inline] lean_uint32_div a b =
  if Int_u.equal b (untag 0) then untag 0 else m32 (Int_u.unsafe_div a b)

let[@inline] lean_uint32_mod a b =
  if Int_u.equal b (untag 0) then a else m32 (Int_u.unsafe_rem a b)

let[@inline] lean_uint32_land a b = m32 (Int_u.logand a b)
let[@inline] lean_uint32_lor a b = m32 (Int_u.logor a b)
let[@inline] lean_uint32_xor a b = m32 (Int_u.logxor a b)
let[@inline] lean_uint32_shift_left a b = m32 (Int_u.shift_left a (shift b 31))
let[@inline] lean_uint32_shift_right a b =
  m32 (Int_u.shift_right_logical a (shift b 31))
let[@inline] lean_uint32_complement a = m32 (Int_u.logxor a (untag (-1)))
let[@inline] lean_uint32_neg a = m32 (Int_u.sub (untag 0) a)
let[@inline] lean_uint32_log2 a = untag (log2_int (tag a))
let[@inline] lean_uint32_dec_eq a b = of_bool (Int_u.equal a b)
let[@inline] lean_uint32_dec_lt a b = of_bool (Int_u.lt a b)
let[@inline] lean_uint32_dec_le a b = of_bool (Int_u.le a b)
let[@inline] lean_uint32_to_float a = float_of_int_u (tag a)
let[@inline] lean_uint32_to_float32 a = float32_of_int_u (tag a)
let[@inline] lean_uint32_to_uint8 a = u8 (tag a)
let[@inline] lean_uint32_to_uint16 a = u16 (tag a)
let[@inline] lean_uint32_to_uint64 a = int64_u_of_int (tag a)
let[@inline] lean_uint32_to_usize a = nativeint_u_of_int (tag a)

(* [UInt64] *)

let[@inline] lean_uint64_add a b = u64 (Int64.add (b64 a) (b64 b))
let[@inline] lean_uint64_sub a b = u64 (Int64.sub (b64 a) (b64 b))
let[@inline] lean_uint64_mul a b = u64 (Int64.mul (b64 a) (b64 b))

let[@inline] lean_uint64_div a b =
  if Int64_u.equal b (u64 0L) then u64 0L else Int64_u.unsafe_unsigned_div a b

let[@inline] lean_uint64_mod a b =
  if Int64_u.equal b (u64 0L) then a else Int64_u.unsafe_unsigned_rem a b

let[@inline] lean_uint64_land a b = u64 (Int64.logand (b64 a) (b64 b))
let[@inline] lean_uint64_lor a b = u64 (Int64.logor (b64 a) (b64 b))
let[@inline] lean_uint64_xor a b = u64 (Int64.logxor (b64 a) (b64 b))

let[@inline] lean_uint64_shift_left a b =
  u64 (Int64.shift_left (b64 a) (Int64.to_int (b64 b) land 63))

let[@inline] lean_uint64_shift_right a b =
  u64 (Int64.shift_right_logical (b64 a) (Int64.to_int (b64 b) land 63))

let[@inline] lean_uint64_complement a = u64 (Int64.lognot (b64 a))
let[@inline] lean_uint64_neg a = u64 (Int64.neg (b64 a))
let[@inline] lean_uint64_log2 a = u64 (Int64.of_int (log2_int64 (b64 a)))
let[@inline] lean_uint64_dec_eq a b = of_bool (Int64.equal (b64 a) (b64 b))

let[@inline] lean_uint64_dec_lt a b = of_bool (Int64_u.unsigned_lt a b)
let[@inline] lean_uint64_dec_le a b = of_bool (Int64_u.unsigned_le a b)

let[@inline] lean_uint64_to_float a = unbox_float (float_of_uint64 (b64 a))
let[@inline] lean_uint64_to_float32 a = float32_of_uint64 (b64 a)
let[@inline] lean_uint64_to_uint8 a = u8 (Int64.to_int (b64 a))
let[@inline] lean_uint64_to_uint16 a = u16 (Int64.to_int (b64 a))
let[@inline] lean_uint64_to_uint32 a = u32 (Int64.to_int (b64 a))
let[@inline] lean_uint64_to_usize a = usz (Int64.to_nativeint (b64 a))

(* [USize] *)

let[@inline] lean_usize_add a b = usz (Nativeint.add (bsz a) (bsz b))
let[@inline] lean_usize_sub a b = usz (Nativeint.sub (bsz a) (bsz b))
let[@inline] lean_usize_mul a b = usz (Nativeint.mul (bsz a) (bsz b))

let[@inline] lean_usize_div a b =
  if Nativeint_u.equal b (usz 0n) then usz 0n
  else Nativeint_u.unsafe_unsigned_div a b

let[@inline] lean_usize_mod a b =
  if Nativeint_u.equal b (usz 0n) then a
  else Nativeint_u.unsafe_unsigned_rem a b

let[@inline] lean_usize_land a b = usz (Nativeint.logand (bsz a) (bsz b))
let[@inline] lean_usize_lor a b = usz (Nativeint.logor (bsz a) (bsz b))
let[@inline] lean_usize_xor a b = usz (Nativeint.logxor (bsz a) (bsz b))

let[@inline] lean_usize_shift_left a b =
  usz (Nativeint.shift_left (bsz a) (Nativeint.to_int (bsz b) land 63))

let[@inline] lean_usize_shift_right a b =
  usz
    (Nativeint.shift_right_logical (bsz a) (Nativeint.to_int (bsz b) land 63))

let[@inline] lean_usize_complement a = usz (Nativeint.lognot (bsz a))
let[@inline] lean_usize_neg a = usz (Nativeint.neg (bsz a))

let[@inline] lean_usize_log2 a =
  usz (Nativeint.of_int (log2_nativeint (bsz a)))

let[@inline] lean_usize_dec_eq a b = of_bool (Nativeint.equal (bsz a) (bsz b))

let[@inline] lean_usize_dec_lt a b = of_bool (Nativeint_u.unsigned_lt a b)
let[@inline] lean_usize_dec_le a b = of_bool (Nativeint_u.unsigned_le a b)

let[@inline] lean_usize_to_float a =
  unbox_float (float_of_uint64 (Int64.of_nativeint (bsz a)))

let[@inline] lean_usize_to_float32 a =
  float32_of_uint64 (Int64.of_nativeint (bsz a))

let[@inline] lean_usize_to_uint8 a = u8 (Nativeint.to_int (bsz a))
let[@inline] lean_usize_to_uint16 a = u16 (Nativeint.to_int (bsz a))
let[@inline] lean_usize_to_uint32 a = u32 (Nativeint.to_int (bsz a))
let[@inline] lean_usize_to_uint64 a = u64 (Int64.of_nativeint (bsz a))

(* [Int8], represented as [UInt8] *)

let[@inline] lean_int8_add a b = m8 (Int_u.add a b)
let[@inline] lean_int8_sub a b = m8 (Int_u.sub a b)
let[@inline] lean_int8_mul a b = m8 (Int_u.mul a b)

let[@inline] lean_int8_div a b =
  if Int_u.equal b (untag 0) then untag 0
  else m8 (Int_u.unsafe_div (sign_extend8_u a) (sign_extend8_u b))

let[@inline] lean_int8_mod a b =
  if Int_u.equal b (untag 0) then a
  else m8 (Int_u.unsafe_rem (sign_extend8_u a) (sign_extend8_u b))
let[@inline] lean_int8_land a b = m8 (Int_u.logand a b)
let[@inline] lean_int8_lor a b = m8 (Int_u.logor a b)
let[@inline] lean_int8_xor a b = m8 (Int_u.logxor a b)
let[@inline] lean_int8_shift_left a b = m8 (Int_u.shift_left a (shift b 7))
let[@inline] lean_int8_shift_right a b =
  m8 (Int_u.shift_right (sign_extend8_u a) (shift b 7))
let[@inline] lean_int8_complement a = m8 (Int_u.logxor a (untag (-1)))
let[@inline] lean_int8_neg a = m8 (Int_u.sub (untag 0) a)
let[@inline] lean_int8_abs a = u8 (abs (sign_extend8 a))
let[@inline] lean_int8_dec_eq a b = of_bool (Int_u.equal a b)
let[@inline] lean_int8_dec_lt a b =
  of_bool (Int_u.lt (sign_extend8_u a) (sign_extend8_u b))
let[@inline] lean_int8_dec_le a b =
  of_bool (Int_u.le (sign_extend8_u a) (sign_extend8_u b))
let[@inline] lean_int8_to_float a = float_of_int_u (sign_extend8 a)
let[@inline] lean_int8_to_float32 a = float32_of_int_u (sign_extend8 a)
let[@inline] lean_int8_to_int16 a = u16 (sign_extend8 a)
let[@inline] lean_int8_to_int32 a = u32 (sign_extend8 a)
let[@inline] lean_int8_to_int64 a = int64_u_of_int (sign_extend8 a)
let[@inline] lean_int8_to_isize a = nativeint_u_of_int (sign_extend8 a)

(* [Int16], represented as [UInt16] *)

let[@inline] lean_int16_add a b = m16 (Int_u.add a b)
let[@inline] lean_int16_sub a b = m16 (Int_u.sub a b)
let[@inline] lean_int16_mul a b = m16 (Int_u.mul a b)

let[@inline] lean_int16_div a b =
  if Int_u.equal b (untag 0) then untag 0
  else m16 (Int_u.unsafe_div (sign_extend16_u a) (sign_extend16_u b))

let[@inline] lean_int16_mod a b =
  if Int_u.equal b (untag 0) then a
  else m16 (Int_u.unsafe_rem (sign_extend16_u a) (sign_extend16_u b))

let[@inline] lean_int16_land a b = m16 (Int_u.logand a b)
let[@inline] lean_int16_lor a b = m16 (Int_u.logor a b)
let[@inline] lean_int16_xor a b = m16 (Int_u.logxor a b)
let[@inline] lean_int16_shift_left a b = m16 (Int_u.shift_left a (shift b 15))
let[@inline] lean_int16_shift_right a b =
  m16 (Int_u.shift_right (sign_extend16_u a) (shift b 15))
let[@inline] lean_int16_complement a = m16 (Int_u.logxor a (untag (-1)))
let[@inline] lean_int16_neg a = m16 (Int_u.sub (untag 0) a)
let[@inline] lean_int16_abs a = u16 (abs (sign_extend16 a))
let[@inline] lean_int16_dec_eq a b = of_bool (Int_u.equal a b)
let[@inline] lean_int16_dec_lt a b =
  of_bool (Int_u.lt (sign_extend16_u a) (sign_extend16_u b))
let[@inline] lean_int16_dec_le a b =
  of_bool (Int_u.le (sign_extend16_u a) (sign_extend16_u b))
let[@inline] lean_int16_to_float a = float_of_int_u (sign_extend16 a)
let[@inline] lean_int16_to_float32 a = float32_of_int_u (sign_extend16 a)
let[@inline] lean_int16_to_int8 a = u8 (sign_extend16 a)
let[@inline] lean_int16_to_int32 a = u32 (sign_extend16 a)
let[@inline] lean_int16_to_int64 a = int64_u_of_int (sign_extend16 a)
let[@inline] lean_int16_to_isize a = nativeint_u_of_int (sign_extend16 a)

(* [Int32], represented as [UInt32] *)

let[@inline] lean_int32_add a b = m32 (Int_u.add a b)
let[@inline] lean_int32_sub a b = m32 (Int_u.sub a b)
let[@inline] lean_int32_mul a b = m32 (Int_u.mul a b)

let[@inline] lean_int32_div a b =
  if Int_u.equal b (untag 0) then untag 0
  else m32 (Int_u.unsafe_div (sign_extend32_u a) (sign_extend32_u b))

let[@inline] lean_int32_mod a b =
  if Int_u.equal b (untag 0) then a
  else m32 (Int_u.unsafe_rem (sign_extend32_u a) (sign_extend32_u b))

let[@inline] lean_int32_land a b = m32 (Int_u.logand a b)
let[@inline] lean_int32_lor a b = m32 (Int_u.logor a b)
let[@inline] lean_int32_xor a b = m32 (Int_u.logxor a b)
let[@inline] lean_int32_shift_left a b = m32 (Int_u.shift_left a (shift b 31))
let[@inline] lean_int32_shift_right a b =
  m32 (Int_u.shift_right (sign_extend32_u a) (shift b 31))
let[@inline] lean_int32_complement a = m32 (Int_u.logxor a (untag (-1)))
let[@inline] lean_int32_neg a = m32 (Int_u.sub (untag 0) a)
let[@inline] lean_int32_abs a = u32 (abs (sign_extend32 a))
let[@inline] lean_int32_dec_eq a b = of_bool (Int_u.equal a b)
let[@inline] lean_int32_dec_lt a b =
  of_bool (Int_u.lt (sign_extend32_u a) (sign_extend32_u b))
let[@inline] lean_int32_dec_le a b =
  of_bool (Int_u.le (sign_extend32_u a) (sign_extend32_u b))
let[@inline] lean_int32_to_float a = float_of_int_u (sign_extend32 a)
let[@inline] lean_int32_to_float32 a = float32_of_int_u (sign_extend32 a)
let[@inline] lean_int32_to_int8 a = u8 (sign_extend32 a)
let[@inline] lean_int32_to_int16 a = u16 (sign_extend32 a)
let[@inline] lean_int32_to_int64 a = int64_u_of_int (sign_extend32 a)
let[@inline] lean_int32_to_isize a = nativeint_u_of_int (sign_extend32 a)

(* [Int64], represented as [UInt64] *)

let[@inline] lean_int64_add a b = u64 (Int64.add (b64 a) (b64 b))
let[@inline] lean_int64_sub a b = u64 (Int64.sub (b64 a) (b64 b))
let[@inline] lean_int64_mul a b = u64 (Int64.mul (b64 a) (b64 b))

let[@inline] lean_int64_div a b =
  if Int64_u.equal b (u64 0L) then u64 0L else Int64_u.unsafe_div a b

let[@inline] lean_int64_mod a b =
  if Int64_u.equal b (u64 0L) then a else Int64_u.unsafe_rem a b

let[@inline] lean_int64_land a b = u64 (Int64.logand (b64 a) (b64 b))
let[@inline] lean_int64_lor a b = u64 (Int64.logor (b64 a) (b64 b))
let[@inline] lean_int64_xor a b = u64 (Int64.logxor (b64 a) (b64 b))

let[@inline] lean_int64_shift_left a b =
  u64 (Int64.shift_left (b64 a) (Int64.to_int (b64 b) land 63))

let[@inline] lean_int64_shift_right a b =
  u64 (Int64.shift_right (b64 a) (Int64.to_int (b64 b) land 63))

let[@inline] lean_int64_complement a = u64 (Int64.lognot (b64 a))
let[@inline] lean_int64_neg a = u64 (Int64.neg (b64 a))
let[@inline] lean_int64_abs a = u64 (Int64.abs (b64 a))
let[@inline] lean_int64_dec_eq a b = of_bool (Int64.equal (b64 a) (b64 b))

let[@inline] lean_int64_dec_lt a b =
  of_bool (Int64.compare (b64 a) (b64 b) < 0)

let[@inline] lean_int64_dec_le a b =
  of_bool (Int64.compare (b64 a) (b64 b) <= 0)

let[@inline] lean_int64_to_float a = unbox_float (Int64.to_float (b64 a))
let[@inline] lean_int64_to_float32 a = float32_of_int64 (b64 a)
let[@inline] lean_int64_to_int8 a = u8 (Int64.to_int (b64 a))
let[@inline] lean_int64_to_int16 a = u16 (Int64.to_int (b64 a))
let[@inline] lean_int64_to_int32 a = u32 (Int64.to_int (b64 a))
let[@inline] lean_int64_to_isize a = usz (Int64.to_nativeint (b64 a))

(* [ISize], represented as [USize] *)

let[@inline] lean_isize_add a b = usz (Nativeint.add (bsz a) (bsz b))
let[@inline] lean_isize_sub a b = usz (Nativeint.sub (bsz a) (bsz b))
let[@inline] lean_isize_mul a b = usz (Nativeint.mul (bsz a) (bsz b))

let[@inline] lean_isize_div a b =
  if Nativeint_u.equal b (usz 0n) then usz 0n else Nativeint_u.unsafe_div a b

let[@inline] lean_isize_mod a b =
  if Nativeint_u.equal b (usz 0n) then a else Nativeint_u.unsafe_rem a b

let[@inline] lean_isize_land a b = usz (Nativeint.logand (bsz a) (bsz b))
let[@inline] lean_isize_lor a b = usz (Nativeint.logor (bsz a) (bsz b))
let[@inline] lean_isize_xor a b = usz (Nativeint.logxor (bsz a) (bsz b))

let[@inline] lean_isize_shift_left a b =
  usz (Nativeint.shift_left (bsz a) (Nativeint.to_int (bsz b) land 63))

let[@inline] lean_isize_shift_right a b =
  usz (Nativeint.shift_right (bsz a) (Nativeint.to_int (bsz b) land 63))

let[@inline] lean_isize_complement a = usz (Nativeint.lognot (bsz a))
let[@inline] lean_isize_neg a = usz (Nativeint.neg (bsz a))
let[@inline] lean_isize_abs a = usz (Nativeint.abs (bsz a))
let[@inline] lean_isize_dec_eq a b = of_bool (Nativeint.equal (bsz a) (bsz b))

let[@inline] lean_isize_dec_lt a b =
  of_bool (Nativeint.compare (bsz a) (bsz b) < 0)

let[@inline] lean_isize_dec_le a b =
  of_bool (Nativeint.compare (bsz a) (bsz b) <= 0)

let[@inline] lean_isize_to_float a = unbox_float (Nativeint.to_float (bsz a))

let[@inline] lean_isize_to_float32 a =
  float32_of_int64 (Int64.of_nativeint (bsz a))

let[@inline] lean_isize_to_int8 a = u8 (Nativeint.to_int (bsz a))
let[@inline] lean_isize_to_int16 a = u16 (Nativeint.to_int (bsz a))
let[@inline] lean_isize_to_int32 a = u32 (Nativeint.to_int (bsz a))
let[@inline] lean_isize_to_int64 a = u64 (Int64.of_nativeint (bsz a))

(* Wide multiplication and division of [UInt64] *)

let mul_hi a b =
  let lo32 x = Int64.logand x 0xffff_ffffL in
  let a0 = lo32 a and a1 = Int64.shift_right_logical a 32 in
  let b0 = lo32 b and b1 = Int64.shift_right_logical b 32 in
  let p01 = Int64.mul a0 b1 and p10 = Int64.mul a1 b0 in
  let mid =
    Int64.add
      (Int64.add (Int64.shift_right_logical (Int64.mul a0 b0) 32) (lo32 p01))
      (lo32 p10)
  in
  Int64.add
    (Int64.add (Int64.mul a1 b1) (Int64.shift_right_logical p01 32))
    (Int64.add (Int64.shift_right_logical p10 32)
       (Int64.shift_right_logical mid 32))

(** The quotient and remainder of [hi * 2^64 + lo] divided by [d], which must
    not be zero. The quotient is wrapped to 64 bits. *)
let div_rem_wide hi lo d =
  let hi = ref (Int64.unsigned_rem hi d) and lo = ref lo in
  for _ = 1 to 64 do
    let top = Int64.compare !hi 0L < 0 in
    hi :=
      Int64.logor (Int64.shift_left !hi 1) (Int64.shift_right_logical !lo 63);
    lo := Int64.shift_left !lo 1;
    if top || Int64.unsigned_compare !hi d >= 0 then begin
      hi := Int64.sub !hi d;
      lo := Int64.logor !lo 1L
    end
  done;
  !lo, !hi

let lean_uint64_mul_hi a b = u64 (mul_hi (b64 a) (b64 b))

let lean_uint64_div_wide hi lo d =
  let d = b64 d in
  if Int64.equal d 0L then u64 0L
  else u64 (fst (div_rem_wide (b64 hi) (b64 lo) d))

let lean_uint64_mul_mod a b m =
  let a = b64 a and b = b64 b and m = b64 m in
  if Int64.equal m 0L then u64 (Int64.mul a b)
  else if Int64.equal m 1L then u64 0L
  else u64 (snd (div_rem_wide (mul_hi a b) (Int64.mul a b) m))

(* [Bool] *)

let[@inline] lean_bool_to_uint8 (a : int#) = a
let[@inline] lean_bool_to_uint16 (a : int#) = a
let[@inline] lean_bool_to_uint32 (a : int#) = a
let[@inline] lean_bool_to_uint64 a = int64_u_of_int (tag a)
let[@inline] lean_bool_to_usize a = nativeint_u_of_int (tag a)
let[@inline] lean_bool_to_int8 (a : int#) = a
let[@inline] lean_bool_to_int16 (a : int#) = a
let[@inline] lean_bool_to_int32 (a : int#) = a
let[@inline] lean_bool_to_int64 a = int64_u_of_int (tag a)
let[@inline] lean_bool_to_isize a = nativeint_u_of_int (tag a)
let[@inline] lean_strict_and a b = untag (tag a land tag b)
let[@inline] lean_strict_or a b = untag (tag a lor tag b)

(* Hashing *)

let lean_uint64_mix_hash h k = u64 (mix_hash (b64 h) (b64 k))

let lean_uint32_mix_hash h k = u32 (mix_hash32 (tag h) (tag k))

let lean_string_hash s = murmur_hash s ~pos:0 ~len:(String.length s) #11L

(* Strings *)

let[@inline] byte_at s i = Char.code (String.unsafe_get s i)

let[@inline] is_first_byte c =
  c land 0x80 = 0
  || c land 0xe0 = 0xc0
  || c land 0xf0 = 0xe0
  || c land 0xf8 = 0xf0

let[@inline] char_width c =
  if c land 0x80 = 0 then 1
  else if c land 0xe0 = 0xc0 then 2
  else if c land 0xf0 = 0xe0 then 3
  else if c land 0xf8 = 0xf0 then 4
  else 1

let default_char = Char.code 'A'

(** The size of the UTF-8 encoding of the character [c]. *)
let[@inline] utf8_size c =
  if c < 0x80 then 1 else if c < 0x800 then 2 else if c < 0x10000 then 3 else 4

(** The character whose encoding starts with the byte [c] at [i], or [-1] if the
    encoding is invalid. *)
let decode_slow s i c =
  let size = String.length s in
  let cont k = byte_at s (i + k) land 0x3f in
  if c land 0xe0 = 0xc0 then
    if i + 1 >= size then -1
    else
      let r = ((c land 0x1f) lsl 6) lor cont 1 in
      if r >= 0x80 then r else -1
  else if c land 0xf0 = 0xe0 then
    if i + 2 >= size then -1
    else
      let r = ((c land 0x0f) lsl 12) lor (cont 1 lsl 6) lor cont 2 in
      if r >= 0x800 && (r < 0xd800 || r > 0xdfff) then r else -1
  else if c land 0xf8 = 0xf0 then
    if i + 3 >= size then -1
    else
      let r =
        ((c land 0x07) lsl 18)
        lor (cont 1 lsl 12)
        lor (cont 2 lsl 6)
        lor cont 3
      in
      if r >= 0x10000 && r <= 0x10ffff then r else -1
  else -1

let[@inline] decode s i =
  let c = byte_at s i in
  if c < 0x80 then c else decode_slow s i c

let[@inline] get s i =
  if i < 0 || i >= String.length s then default_char
  else
    let c = decode s i in
    if c < 0 then default_char else c

let add_char buf c = Buffer.add_utf_8_uchar buf (Uchar.unsafe_of_int c)

(** [a + b] for non-negative [a] and [b], saturating at [max_int]. *)
let[@inline] sat_add a b =
  let r = a + b in
  if r < 0 then max_int else r

let[@inline] next s i =
  if i >= String.length s then sat_add i 1 else i + char_width (byte_at s i)

let prev s i =
  if i = 0 then 0
  else if i > String.length s then i - 1
  else
    (* A string that is not valid UTF-8 may have no first byte before [i]. *)
    let rec back i =
      if i = 0 || is_first_byte (byte_at s i) then i else back (i - 1)
    in
    back (i - 1)

let extract s b e =
  let size = String.length s in
  if b >= e || b >= size || not (is_first_byte (byte_at s b)) then ""
  else
    let e = if e > size then size else e in
    let e = if e < size && not (is_first_byte (byte_at s e)) then size else e in
    String.sub s b (e - b)

(** Eight bytes of a string as a word, in the byte order of the machine. The
    position is not checked. *)
external unsafe_get_int64 : string -> int -> int64 = "%caml_string_get64u"

(** The number of the eight bytes of [word] that continue a character, that is,
    whose two highest bits are 1 and 0. *)
let[@inline] continuation_bytes word =
  let ones = 0x0101_0101_0101_0101L in
  let marks =
    Int64.logand
      (Int64.shift_right_logical word 7)
      (Int64.lognot (Int64.shift_right_logical word 6))
  in
  (* The byte of [marks] for each byte of [word] is now 0 or 1 in its lowest
     bit. The multiplication adds these eight bits in the highest byte. *)
  Int64.to_int
    (Int64.shift_right_logical (Int64.mul (Int64.logand marks ones) ones) 56)

(* Lean keeps the number of characters in the string. Here it is counted at
   each call, eight bytes at a time: it is the number of bytes that do not
   continue a character. *)
let lean_string_length s =
  let size = String.length s in
  let rec count i n =
    if i + 8 <= size
    then count (i + 8) (n - continuation_bytes (unsafe_get_int64 s i))
    else if i < size
    then count (i + 1) (if byte_at s i land 0xc0 = 0x80 then n - 1 else n)
    else n
  in
  nat_of_int (count 0 size)

let[@inline] lean_string_utf8_byte_size s = nat_of_int (String.length s)

let[@inline] lean_string_append (a : string) (b : string) = a ^ b

(* When the character is a single byte, the result is written directly rather
   than copied out of a buffer. *)
let lean_string_push s c =
  let c = tag c and size = String.length s in
  if c < 0x80
  then begin
    let r = Bytes.create (size + 1) in
    Bytes.unsafe_blit_string s 0 r 0 size;
    Bytes.unsafe_set r size (Char.unsafe_chr c);
    Bytes.unsafe_to_string r
  end
  else
    let buf = Buffer.create (size + 4) in
    Buffer.add_string buf s;
    add_char buf c;
    Buffer.contents buf

let lean_string_mk (cs : int list) =
  let buf = Buffer.create 16 in
  List.iter (add_char buf) cs;
  Buffer.contents buf

let lean_string_utf8_get s i = untag (get s (index i))

let lean_string_utf8_get_fast s i = untag (get s (index i))

let lean_string_utf8_get_opt s i : int option =
  let i = index i in
  if i >= String.length s then None
  else
    let c = decode s i in
    if c < 0 then None else Some c

let lean_string_utf8_get_bang s i =
  match lean_string_utf8_get_opt s i with
  | Some c -> untag c
  | None ->
    untag
      (lean_panic_fn default_char
         "Error: invalid `String.Pos` at `String.get!`")

let[@inline] lean_string_utf8_next s i =
  if is_small i && small_nat_to_int i < String.length s then
    nat_of_int (next s (small_nat_to_int i))
  else lean_nat_add i (nat_of_int 1)

let[@inline] lean_string_utf8_next_fast s i = lean_string_utf8_next s i

let lean_string_utf8_prev s i =
  if is_small i then nat_of_int (prev s (small_nat_to_int i))
  else lean_nat_sub i (nat_of_int 1)

let[@inline] lean_string_utf8_at_end s i =
  of_bool (index i >= String.length s)

let lean_string_utf8_extract s b e = extract s (index b) (index e)

let lean_string_utf8_extract_fast s b e =
  let size = String.length s in
  let b = min (index b) size and e = min (index e) size in
  if b >= e then "" else String.sub s b (e - b)

let lean_string_utf8_set s i c =
  let i = index i and c = tag c in
  let size = String.length s in
  if i >= size then s
  else
    let old = byte_at s i in
    if old < 0x80 && c < 0x80 then begin
      let r = Bytes.of_string s in
      Bytes.unsafe_set r i (Char.unsafe_chr c);
      Bytes.unsafe_to_string r
    end
    else if not (is_first_byte old) then s
    else
      let w = min (char_width old) (size - i) in
      let buf = Buffer.create (size + 4) in
      Buffer.add_substring buf s 0 i;
      add_char buf c;
      Buffer.add_substring buf s (i + w) (size - i - w);
      Buffer.contents buf

let lean_string_is_valid_pos s i =
  let i = index i and size = String.length s in
  of_bool (i = size || (i < size && is_first_byte (byte_at s i)))

let[@inline] string_byte s i =
  if i >= 0 && i < String.length s then byte_at s i else 0

let[@inline] lean_string_get_byte_fast s i = untag (string_byte s (index i))

let[@inline] lean_string_uget_byte_fast s i =
  untag (string_byte s (usize_to_int i))

let[@inline] lean_string_dec_eq a b = of_bool (String.equal a b)

let[@inline] lean_string_dec_lt a b = of_bool (String.compare a b < 0)

(** An [Ordering]. *)
let[@inline] ordering c = untag (if c < 0 then 0 else if c = 0 then 1 else 2)

let lean_string_compare a b = ordering (String.compare a b)

let rec memcmp_from a b apos bpos len i =
  if i >= len then 0
  else
    let c = Int.compare (byte_at a (apos + i)) (byte_at b (bpos + i)) in
    if c <> 0 then c else memcmp_from a b apos bpos len (i + 1)

let memcmp a b apos bpos len =
  if len > String.length a - apos || len > String.length b - bpos then 1
  else memcmp_from a b apos bpos len 0

let[@inline] nat_memcmp a b apos bpos len =
  memcmp a b (index apos) (index bpos) (index len)

let lean_string_memcmp a b apos bpos len =
  of_bool (nat_memcmp a b apos bpos len = 0)

let lean_string_memcmp_lt a b apos bpos len =
  of_bool (nat_memcmp a b apos bpos len < 0)

let lean_string_memcmp_compare a b apos bpos len =
  ordering (nat_memcmp a b apos bpos len)

let lean_string_of_usize n = Printf.sprintf "%nu" (bsz n)

let[@inline] lean_string_mark_linear (s : string) = s

let[@inline] lean_string_propagate_mark (_ : string) (s : string) = s

(* A [String.Slice] or a [Substring.Raw]: a string and two positions. *)

type slice = Lean_value.t

type substring = Lean_value.t

let[@inline] slice_field sl i = Obj.obj (Obj.field (Lean_value.to_obj sl) i)

let[@inline] slice_string sl : string = slice_field sl 0

let[@inline] slice_start sl : nat = slice_field sl 1

let[@inline] slice_stop sl : nat = slice_field sl 2

(* [String.Slice.toNat?]: digits, with single underscores between them. *)
let lean_string_slice_to_nat (sl : slice) : nat option =
  let s = slice_string sl in
  (* Lean reads up to the end of the string when the slice ends beyond it. *)
  let start = index (slice_start sl) in
  let stop = min (index (slice_stop sl)) (String.length s) in
  let is_digit c = c >= '0' && c <= '9' in
  let rec valid i prev_digit =
    if i >= stop
    then prev_digit
    else if is_digit s.[i]
    then valid (i + 1) true
    else s.[i] = '_' && prev_digit && valid (i + 1) false
  in
  if start < stop && valid start false
  then Some (Lean_nat.nat_of_digits s start stop)
  else None

let substring (s : string) (start : int) (stop : int) : substring =
  to_value (s, nat_of_int start, nat_of_int stop)

let lean_slice_hash sl =
  let pos = small_nat_to_int (slice_start sl) in
  let len = small_nat_to_int (slice_stop sl) - pos in
  murmur_hash (slice_string sl) ~pos ~len #11L

(* Functions implemented in Lean by [String.Internal] *)

(** The end of the longest run of characters from [i] that satisfy [p]. *)
let rec take_while (s : string) stop p i =
  if i < stop && p (get s i) then take_while s stop p (next s i) else i

let lean_string_any s (p : int -> bool) =
  let size = String.length s in
  of_bool (take_while s size (fun c -> not (p c)) 0 < size)

let lean_string_contains s c =
  let c = tag c in
  lean_string_any s (fun c' -> c = c')

let lean_string_foldl (f : 'a -> int -> 'a) (init : 'a) s =
  let size = String.length s in
  let rec go acc i =
    if i >= size then acc else go (f acc (get s i)) (next s i)
  in
  go init 0

let lean_string_isempty s = of_bool (String.length s = 0)

let lean_string_front s = untag (get s 0)

let lean_string_isprefixof p s = of_bool (String.starts_with ~prefix:p s)

let lean_string_posof s c =
  let c = tag c in
  nat_of_int (take_while s (String.length s) (fun c' -> c <> c') 0)

let lean_string_nextwhile s p i =
  if is_small i then
    nat_of_int (take_while s (String.length s) p (small_nat_to_int i))
  else i

let lean_string_offsetofpos s pos =
  let pos = index pos and size = String.length s in
  let rec go i n =
    if i >= pos || i >= size then n else go (next s i) (n + 1)
  in
  nat_of_int (go 0 0)

let rec skip_chars s i n =
  if n = 0 || i >= String.length s then i
  else skip_chars s (next s i) (n - 1)

let rec skip_chars_back s i n =
  if n = 0 || i = 0 then i else skip_chars_back s (prev s i) (n - 1)

let lean_string_drop s n =
  let i = skip_chars s 0 (index n) in
  String.sub s i (String.length s - i)

let lean_string_dropright s n =
  String.sub s 0 (skip_chars_back s (String.length s) (index n))

let lean_string_pushn s c n =
  let c = tag c and size = String.length s in
  let width = utf8_size c in
  let n = count n ~limit:((Sys.max_string_length - size) / width) in
  let buf = Buffer.create (size + (n * width)) in
  Buffer.add_string buf s;
  for _ = 1 to n do
    add_char buf c
  done;
  Buffer.contents buf

let lean_string_intercalate sep (l : string list) = String.concat sep l

let[@inline] is_space c = c = 0x20 || c = 0x09 || c = 0x0a || c = 0x0d

let lean_string_trim s =
  let size = String.length s in
  let rec first i =
    if i < size && is_space (byte_at s i) then first (i + 1) else i
  in
  let rec last i =
    if i > 0 && is_space (byte_at s (i - 1)) then last (i - 1) else i
  in
  let b = first 0 in
  let e = last size in
  if b >= e then "" else String.sub s b (e - b)

let lean_string_capitalize s =
  let c = get s 0 in
  if c >= 0x61 && c <= 0x7a then
    lean_string_utf8_set s (nat_of_int 0) (untag (c - 32))
  else s

let lean_string_pos_min a b = if to_bool (lean_nat_dec_le a b) then a else b

let lean_string_pos_sub a b = lean_nat_sub a b

(* Functions implemented in Lean by [Substring.Raw.Internal], with positions
   relative to the start of the substring. The positions of a raw substring are
   arbitrary [Nat]s. They may be in the middle of a character, beyond the end of
   the string or in the wrong order, and these functions handle them as the Lean
   definitions do. *)

let[@inline] nat_lt a b = to_bool (lean_nat_dec_lt a b)

let[@inline] nat_le a b = to_bool (lean_nat_dec_le a b)

let[@inline] in_string s (i : nat) =
  is_small i && small_nat_to_int i < String.length s

let[@inline] raw_substring (s : string) (start : nat) (stop : nat) : substring =
  to_value (s, start, stop)

let lean_substring_tostring ss =
  extract (slice_string ss) (index (slice_start ss)) (index (slice_stop ss))

let lean_substring_isempty ss =
  of_bool (nat_le (slice_stop ss) (slice_start ss))

let lean_substring_get ss i =
  untag (get (slice_string ss) (sat_add (index (slice_start ss)) (index i)))

let lean_substring_front ss = lean_substring_get ss (nat_of_int 0)

let lean_substring_prev ss i =
  if is_zero i
  then i
  else
    let start = slice_start ss in
    lean_nat_sub
      (lean_string_utf8_prev (slice_string ss) (lean_nat_add start i))
      start

(** The position [n] characters after [i], stopping only at [stop] itself.
    Beyond the end of the string, each position [j] is followed by [j + 1]. *)
let rec substring_nextn s stop i n =
  if is_zero n || to_bool (lean_nat_dec_eq i stop)
  then i
  else if in_string s i
  then
    substring_nextn s stop
      (nat_of_int (next s (small_nat_to_int i)))
      (lean_nat_sub n (nat_of_int 1))
  else if nat_le i stop && nat_le (lean_nat_sub stop i) n
  then stop
  else lean_nat_add i n

let lean_substring_drop ss n =
  let s = slice_string ss and stop = slice_stop ss in
  raw_substring s (substring_nextn s stop (slice_start ss) n) stop

let lean_substring_extract ss b e =
  if nat_le e b
  then substring "" 0 0
  else
    let start = slice_start ss and stop = slice_stop ss in
    raw_substring (slice_string ss)
      (lean_string_pos_min stop (lean_nat_add b start))
      (lean_string_pos_min stop (lean_nat_add e start))

(** The end of the longest run of characters from [i] that satisfy [p], up to
    [stop]. Every position beyond the end of the string is treated as holding
    the default character. *)
let rec substring_take_while s stop p i =
  if not (nat_lt i stop)
  then i
  else if in_string s i
  then
    let i' = small_nat_to_int i in
    if p (get s i')
    then substring_take_while s stop p (nat_of_int (next s i'))
    else i
  else if p default_char
  then stop
  else i

let lean_substring_takewhile ss p =
  let s = slice_string ss and start = slice_start ss in
  raw_substring s start (substring_take_while s (slice_stop ss) p start)

let[@inline] valid_pos s i = to_bool (lean_string_is_valid_pos s i)

(* Lean converts the substring to a slice, which panics unless its positions are
   valid and in order, and then continues with the empty slice. The message is
   that of [Option.get!] in the corresponding Lean version, including its
   position in Lean's sources. *)
let lean_substring_all ss p =
  let s = slice_string ss in
  let start = slice_start ss and stop = slice_stop ss in
  if valid_pos s start && valid_pos s stop && nat_le start stop
  then
    let stop = small_nat_to_int stop in
    of_bool (take_while s stop p (small_nat_to_int start) >= stop)
  else
    of_bool
      (lean_panic_fn true
         "PANIC at Option.get! Init.Data.Option.BasicAux:22:14: value is none")

(** [Substring.Raw.repair]: an invalid position becomes the end. *)
let[@inline] repaired s (i : nat) =
  if valid_pos s i then small_nat_to_int i else String.length s

(** [String.Pos.Raw.substrEq], for ranges that lie within the strings: whether
    the characters of [s1] from [off1] to [stop1] are the same as those of [s2]
    from [off2]. *)
let rec substr_eq s1 s2 off1 off2 stop1 =
  off1 >= stop1
  ||
  let c1 = get s1 off1 and c2 = get s2 off2 in
  c1 = c2 && substr_eq s1 s2 (off1 + utf8_size c1) (off2 + utf8_size c2) stop1

let lean_substring_beq ss1 ss2 =
  let s1 = slice_string ss1 and s2 = slice_string ss2 in
  let start1 = repaired s1 (slice_start ss1) in
  let start2 = repaired s2 (slice_start ss2) in
  let size1 = max 0 (repaired s1 (slice_stop ss1) - start1) in
  let size2 = max 0 (repaired s2 (slice_stop ss2) - start2) in
  of_bool (size1 = size2 && substr_eq s1 s2 start1 start2 (start1 + size1))

(* Arrays *)

let[@inline] lean_array_get_size (a : 'a lean_array) =
  nat_of_int (Lean_array.size a)

let[@inline] lean_array_size (a : 'a lean_array) =
  nativeint_u_of_int (Lean_array.size a)

(* The unchecked accesses also compare the index with the size: see
   [out_of_bounds]. *)

let[@inline] array_get (a : 'a lean_array) i : 'a =
  if i < Lean_array.size a
  then of_value (Lean_array.get a i)
  else out_of_bounds i ~size:(Lean_array.size a)

let[@inline] lean_array_fget (a : 'a lean_array) i : 'a = array_get a (index i)

let[@inline] lean_array_fget_borrowed (a : 'a lean_array) i : 'a =
  lean_array_fget a i

let[@inline] lean_array_uget (a : 'a lean_array) i : 'a =
  array_get a (usize_to_int i)

let[@inline] lean_array_uget_borrowed (a : 'a lean_array) i : 'a =
  lean_array_uget a i

let[@inline] lean_array_get (default : 'a) (a : 'a lean_array) i : 'a =
  let i = index i in
  if i < Lean_array.size a
  then of_value (Lean_array.get a i)
  else index_panic default

let[@inline] lean_array_get_borrowed default a i = lean_array_get default a i

let[@inline] array_update (a : 'a lean_array) i (v : 'a) : 'a lean_array =
  if i < Lean_array.size a
  then Lean_array.set a i (to_value v)
  else out_of_bounds i ~size:(Lean_array.size a)

let[@inline] lean_array_fset (a : 'a lean_array) i (v : 'a) : 'a lean_array =
  array_update a (index i) v

let[@inline] lean_array_uset (a : 'a lean_array) i (v : 'a) : 'a lean_array =
  array_update a (usize_to_int i) v

let[@inline] lean_array_set (a : 'a lean_array) i (v : 'a) : 'a lean_array =
  let i = index i in
  if i < Lean_array.size a
  then Lean_array.set a i (to_value v)
  else index_panic a

let lean_array_push (a : 'a lean_array) (v : 'a) : 'a lean_array =
  Lean_array.push a (to_value v)

let lean_array_pop (a : 'a lean_array) : 'a lean_array =
  if Lean_array.size a = 0 then a else Lean_array.pop a

let lean_array_swap (a : 'a lean_array) i j : 'a lean_array =
  let i = index i and j = index j and n = Lean_array.size a in
  if i < n && j < n
  then Lean_array.swap a i j
  else a

(* [Array.swap], which takes proofs that the indices are in bounds, so Lean does
   not check them. *)
let lean_array_fswap (a : 'a lean_array) i j : 'a lean_array =
  let i = index i and j = index j and n = Lean_array.size a in
  if i >= n
  then out_of_bounds i ~size:n
  else if j >= n
  then out_of_bounds j ~size:n
  else Lean_array.swap a i j

let lean_mk_empty_array_with_capacity (n : nat) : 'a lean_array =
  Lean_array.create
    ~capacity:(count_words n ~limit:Sys.max_array_length ~below_bits:63)

(* Lean reads the size from any [Nat] below [2^64]. *)
let lean_mk_array n (v : 'a) : 'a lean_array =
  Lean_array.make
    (count_words n ~limit:Sys.max_array_length ~below_bits:64)
    (to_value v)

let lean_array_mk (l : 'a list) : 'a lean_array =
  Lean_array.of_list (Obj.magic l : Lean_value.t list)

let lean_array_to_list (a : 'a lean_array) : 'a list =
  (Obj.magic (Lean_array.to_list a : Lean_value.t list) : 'a list)

let[@inline] lean_array_mark_linear (a : 'a lean_array) = a

let[@inline] lean_array_propagate_mark (_ : 'a lean_array) (a : 'b lean_array)
    =
  a

(* Byte arrays *)

module Byte_array = Lean_sarray.Byte_array

type byte_array = Byte_array.t

let[@inline] byte v = Char.unsafe_chr (tag v)

let[@inline] byte_size (b : byte_array) = Lean_sarray.size b

let lean_mk_empty_byte_array (n : nat) : byte_array =
  Byte_array.create ~capacity:(count n ~limit:Sys.max_string_length)

let lean_byte_array_mk (a : int lean_array) =
  Byte_array.init (Lean_array.size a) (fun i ->
      Char.unsafe_chr (of_value (Lean_array.get a i)))

let lean_byte_array_data b : int lean_array =
  let buffer = Byte_array.to_buffer b in
  Lean_array.init (byte_size b) (fun i ->
      to_value (Char.code (Bytes.unsafe_get buffer i)))

let[@inline] lean_byte_array_size b = nat_of_int (byte_size b)

let[@inline] bytes_get b i =
  if i < byte_size b
  then Char.code (Byte_array.get b i)
  else out_of_bounds i ~size:(byte_size b)

let[@inline] lean_byte_array_uget b i = untag (bytes_get b (usize_to_int i))

let[@inline] lean_byte_array_fget b i = untag (bytes_get b (index i))

let byte_array_get b i =
  let i = index i in
  if i < byte_size b then Char.code (Byte_array.get b i) else index_panic 0

let[@inline] lean_byte_array_get b i = untag (byte_array_get b i)

let[@inline] lean_byte_array_get_as_nat b i = nat_of_int (byte_array_get b i)

let[@inline] bytes_update b i v =
  if i < byte_size b
  then Byte_array.set b i (byte v)
  else out_of_bounds i ~size:(byte_size b)

let lean_byte_array_uset b i v = bytes_update b (usize_to_int i) v

let lean_byte_array_fset b i v = bytes_update b (index i) v

let lean_byte_array_set b i v =
  let i = index i in
  if i < byte_size b then Byte_array.set b i (byte v) else index_panic b

let lean_byte_array_push b v = Byte_array.push b (byte v)

let lean_byte_array_replicate n v =
  Byte_array.make (count n ~limit:Sys.max_string_length) (byte v)

let lean_byte_array_shrink b n =
  let n = index n in
  if n >= byte_size b then b else Byte_array.truncate b n

let lean_byte_array_copy_slice src src_off dest dest_off len (_ : int#) =
  let ssz = byte_size src and dsz = byte_size dest in
  let src_off = index src_off in
  if src_off > ssz
  then dest
  else
    let len = min (index len) (ssz - src_off) in
    let pos = min (index dest_off) dsz in
    Byte_array.write dest ~pos (Byte_array.sub src ~pos:src_off ~len)

(* The string is made from a new buffer, which nothing else writes. *)
let[@inline] bytes_as_string b =
  Bytes.unsafe_to_string (Byte_array.to_buffer b)

let lean_byte_array_hash b =
  murmur_hash (bytes_as_string b) ~pos:0 ~len:(byte_size b) #11L

let byte_array_compare a b =
  let c =
    Byte_array.compare_leaves a b (fun a b ~len ->
        memcmp (Bytes.unsafe_to_string a) (Bytes.unsafe_to_string b) 0 0 len)
  in
  if c <> 0 then c else Int.compare (byte_size a) (byte_size b)

let lean_byte_array_compare a b = ordering (byte_array_compare a b)

let lean_byte_array_dec_lt a b = of_bool (byte_array_compare a b < 0)

let lean_sarray_dec_eq a b =
  of_bool (byte_size a = byte_size b && byte_array_compare a b = 0)

let[@inline] bytes_in_bounds b pos ~len = pos <= byte_size b - len

(** The valid positions for [len] bytes in [b] are those below
    [byte_size b - len + 1]. *)
let[@inline never] bytes_out_of_bounds b pos ~len =
  out_of_bounds pos ~size:(max 0 (byte_size b - len + 1))

let lean_byte_array_uget_uint16_le b i =
  let pos = usize_to_int i in
  if not (bytes_in_bounds b pos ~len:2) then bytes_out_of_bounds b pos ~len:2;
  untag (Bytes.get_uint16_le (Byte_array.sub b ~pos ~len:2) 0)

let lean_byte_array_uget_uint32_le b i =
  let pos = usize_to_int i in
  if not (bytes_in_bounds b pos ~len:4) then bytes_out_of_bounds b pos ~len:4;
  u32 (Int32.to_int (Bytes.get_int32_le (Byte_array.sub b ~pos ~len:4) 0))

let lean_byte_array_uget_uint64_le b i =
  let pos = usize_to_int i in
  if not (bytes_in_bounds b pos ~len:8) then bytes_out_of_bounds b pos ~len:8;
  u64 (Bytes.get_int64_le (Byte_array.sub b ~pos ~len:8) 0)

(** [b] with the [len] bytes from [i] replaced by those that [write] stores in a
    buffer. *)
let[@inline] bytes_overwrite b i ~len write =
  let pos = usize_to_int i in
  if not (bytes_in_bounds b pos ~len)
  then bytes_out_of_bounds b pos ~len
  else
    let buffer = Bytes.create len in
    write buffer;
    Byte_array.write b ~pos buffer

let lean_byte_array_uset_uint16_le b i v =
  let v = tag v in
  bytes_overwrite b i ~len:2 (fun buffer -> Bytes.set_uint16_le buffer 0 v)

let lean_byte_array_uset_uint32_le b i v =
  let v = Int32.of_int (tag v) in
  bytes_overwrite b i ~len:4 (fun buffer -> Bytes.set_int32_le buffer 0 v)

let lean_byte_array_uset_uint64_le b i v =
  let v = b64 v in
  bytes_overwrite b i ~len:8 (fun buffer -> Bytes.set_int64_le buffer 0 v)

let lean_string_to_utf8 s = Byte_array.of_buffer (Bytes.of_string s)

let lean_string_from_utf8_unchecked b = bytes_as_string b

let lean_string_validate_utf8 b =
  of_bool (Bytes.is_valid_utf_8 (Byte_array.to_buffer b))

(* Float arrays *)

module Float_array = Lean_sarray.Float_array

type float_array = Float_array.t

let[@inline] floats_size (a : float_array) = Lean_sarray.size a

let lean_mk_empty_float_array (n : nat) : float_array =
  Float_array.create
    ~capacity:(count_words n ~limit:Sys.max_floatarray_length ~below_bits:63)

let lean_float_array_mk (a : float lean_array) =
  Float_array.init (Lean_array.size a) (fun i -> of_value (Lean_array.get a i))

let lean_float_array_data a : float lean_array =
  let buffer = Float_array.to_buffer a in
  Lean_array.init (floats_size a) (fun i ->
      to_value (Float.Array.unsafe_get buffer i))

let[@inline] lean_float_array_size a = nat_of_int (floats_size a)

let[@inline] floats_get a i =
  if i < floats_size a
  then Float_array.get a i
  else out_of_bounds i ~size:(floats_size a)

let[@inline] lean_float_array_uget a i = uf (floats_get a (usize_to_int i))

let[@inline] lean_float_array_fget a i = uf (floats_get a (index i))

let float_array_get a i =
  let i = index i in
  if i < floats_size a then Float_array.get a i else index_panic 0.

let[@inline] lean_float_array_get a i = uf (float_array_get a i)

let[@inline] floats_update a i x =
  if i < floats_size a
  then Float_array.set a i x
  else out_of_bounds i ~size:(floats_size a)

let lean_float_array_uset a i x = floats_update a (usize_to_int i) (f x)

let lean_float_array_fset a i x = floats_update a (index i) (f x)

let lean_float_array_set a i x =
  let i = index i in
  if i < floats_size a then Float_array.set a i (f x) else index_panic a

let lean_float_array_push a x = Float_array.push a (f x)

(** The size of a [ByteArray] or of a [FloatArray]. *)
let lean_sarray_size (a : (_, _) Lean_sarray.t) =
  nativeint_u_of_int (Lean_sarray.size a)

let[@inline] lean_sarray_mark_linear (a : (_, _) Lean_sarray.t) = a

let[@inline] lean_sarray_propagate_mark (_ : (_, _) Lean_sarray.t)
    (a : (_, _) Lean_sarray.t) =
  a

(* References *)

let[@inline] lean_st_mk_ref (a : Lean_value.t) = Lean_ref.make a

let[@inline] lean_st_ref_get (r : Lean_ref.t) = Lean_ref.get r

let[@inline] lean_st_ref_put (r : Lean_ref.t) (a : Lean_value.t) =
  Lean_ref.put r a

let[@inline] lean_st_ref_take (r : Lean_ref.t) = Lean_ref.take r

let[@inline] lean_st_ref_ptr_eq (a : Lean_ref.t) (b : Lean_ref.t) =
  of_bool (a == b)

let[@inline] lean_st_ref_swap (r : Lean_ref.t) (a : Lean_value.t) =
  Lean_ref.swap r a

(* Thunks *)

let lean_mk_thunk (f : unit -> 'a) = Lean_thunk.make f

let lean_thunk_pure (x : 'a) = Lean_thunk.pure x

let[@inline] lean_thunk_get_own (t : 'a Lean_thunk.t) = Lean_thunk.force t

(* Names *)

let lean_name_eq a b = of_bool (Lean_expr.name_eq a b)

(* Levels and expressions: see [lean_expr.ml]. *)

let lean_level_mk_data = Lean_expr.lean_level_mk_data

let lean_level_eq = Lean_expr.lean_level_eq

let lean_expr_data = Lean_expr.lean_expr_data

let lean_expr_mk_data = Lean_expr.lean_expr_mk_data

let lean_expr_mk_app_data = Lean_expr.lean_expr_mk_app_data

let lean_expr_has_loose_bvar = Lean_expr.lean_expr_has_loose_bvar

let lean_expr_lift_loose_bvars = Lean_expr.lean_expr_lift_loose_bvars

let lean_expr_lower_loose_bvars = Lean_expr.lean_expr_lower_loose_bvars

let lean_expr_instantiate1 = Lean_expr.lean_expr_instantiate1

let lean_expr_instantiate = Lean_expr.lean_expr_instantiate

let lean_expr_instantiate_rev = Lean_expr.lean_expr_instantiate_rev

let lean_expr_instantiate_range = Lean_expr.lean_expr_instantiate_range

let lean_expr_instantiate_rev_range = Lean_expr.lean_expr_instantiate_rev_range

let lean_expr_abstract = Lean_expr.lean_expr_abstract

let lean_expr_abstract_range = Lean_expr.lean_expr_abstract_range

let lean_replace_expr = Lean_expr.lean_replace_expr

let lean_find_expr = Lean_expr.lean_find_expr

let lean_find_ext_expr = Lean_expr.lean_find_ext_expr

let lean_expr_instantiate_level_params =
  Lean_expr.lean_expr_instantiate_level_params

let lean_expr_eqv = Lean_expr.lean_expr_eqv

let lean_expr_equal = Lean_expr.lean_expr_equal

let lean_expr_eqv_budgeted = Lean_expr.lean_expr_eqv_budgeted

let lean_expr_equal_budgeted = Lean_expr.lean_expr_equal_budgeted

let lean_expr_quick_lt = Lean_expr.lean_expr_quick_lt

let lean_expr_lt = Lean_expr.lean_expr_lt

let lean_expr_dbg_to_string e =
  Lean_expr.dbg_to_string e ~panic:(fun msg -> lean_panic_fn () msg)

(* The primitives of Lean's [Std] library *)

(* Locks and condition variables: see [lean_sync.ml]. *)

let lean_io_basemutex_new () = Lean_sync.create ()

let lean_io_basemutex_lock lock = Lean_sync.lock lock Lean_sync.Exclusive

let lean_io_basemutex_try_lock lock =
  of_bool (Lean_sync.try_lock lock Lean_sync.Exclusive)

let lean_io_basemutex_unlock lock = Lean_sync.unlock lock

let lean_io_condvar_new () = Lean_sync.condition ()

let lean_io_condvar_wait condition lock = Lean_sync.wait condition lock

let lean_io_condvar_notify_one condition = Lean_sync.notify_one condition

let lean_io_condvar_notify_all condition = Lean_sync.notify_all condition

let lean_io_baserecmutex_new () = Lean_sync.create ()

let lean_io_baserecmutex_lock lock = Lean_sync.lock lock Lean_sync.Recursive

let lean_io_baserecmutex_try_lock lock =
  of_bool (Lean_sync.try_lock lock Lean_sync.Recursive)

let lean_io_baserecmutex_unlock lock = Lean_sync.unlock lock

let lean_io_basesharedmutex_new () = Lean_sync.create ()

let lean_io_basesharedmutex_write lock =
  Lean_sync.lock lock Lean_sync.Exclusive

let lean_io_basesharedmutex_try_write lock =
  of_bool (Lean_sync.try_lock lock Lean_sync.Exclusive)

let lean_io_basesharedmutex_unlock_write lock = Lean_sync.unlock lock

let lean_io_basesharedmutex_read lock = Lean_sync.lock lock Lean_sync.Shared

let lean_io_basesharedmutex_try_read lock =
  of_bool (Lean_sync.try_lock lock Lean_sync.Shared)

let lean_io_basesharedmutex_unlock_read lock = Lean_sync.unlock lock

(* The wall clock, which [Unix] only provides to the microsecond (see
   [lean_platform.c]). *)
external realtime_nanos : unit -> (int64[@unboxed])
  = "lean_realtime_nanos_bytecode" "lean_realtime_nanos"

(* A [Std.Time.Timestamp] is a pair of [Int]s: the seconds since the start of
   1970, and the nanoseconds since the start of that second. *)
let lean_get_current_time () : (lean_int * lean_int) io =
  let nanos = Int64.to_int (realtime_nanos ()) in
  Ok (int_of_int (nanos / 1_000_000_000), int_of_int (nanos mod 1_000_000_000))

(* Lean's runtime reads the time zones of Windows only when it is built for
   Windows. Otherwise, as here, these two functions return the errors below. *)

let lean_windows_get_next_transition (_ : string) (_ : int64_u) (_ : int#) :
    Lean_value.t option io =
  Error
    (Invalid_argument
       (None, "failed to get timezone, its windows only.", untag 22))

let lean_get_windows_local_timezone_id_at (_ : int64_u) : string io =
  Error
    (Invalid_argument (None, "timezone retrieval is Windows-only", untag 22))

(* A [ByteSlice]: a byte array and two positions. *)
type byte_slice =
  { bytes : byte_array;
    start : nat;
    stop : nat
  }

(** The positions in [bytes] of the first byte of a slice and of the byte after
    its last byte. As in [ByteSlice.toByteArray], a position past the end of
    [bytes] is taken to be the end, and a slice that stops before it starts is
    empty. *)
let byte_slice_bounds { bytes; start; stop } =
  let size = byte_size bytes in
  let start = min (index start) size in
  start, max start (min (index stop) size)

let lean_byteslice_beq (a : byte_slice) (b : byte_slice) =
  let a_start, a_stop = byte_slice_bounds a in
  let b_start, b_stop = byte_slice_bounds b in
  let len = a_stop - a_start in
  of_bool
    (a == b
    || len = b_stop - b_start
       && Bytes.equal
            (Byte_array.sub a.bytes ~pos:a_start ~len)
            (Byte_array.sub b.bytes ~pos:b_start ~len))

(* Network addresses. A [Std.Net.IPv4Addr] is an array of four [UInt8]s, and a
   [Std.Net.IPv6Addr] is an array of eight [UInt16]s. [Unix] represents either
   address as the string of its bytes in network order, which is the order of
   the octets, and has the most significant byte of each segment first. *)

external bytes_of_inet_addr : Unix.inet_addr -> string = "%identity"

external inet_addr_of_bytes : string -> Unix.inet_addr = "%identity"

(** The bytes of the address that [s] denotes, if there are [length] of them.
    [Unix] accepts an address of either version and rejects a string that
    contains a NUL, as Lean does. *)
let parse_address s ~length =
  match bytes_of_inet_addr (Unix.inet_addr_of_string s) with
  | bytes when String.length bytes = length -> Some bytes
  | _ | (exception Failure _) -> None

let print_address ~length byte =
  Unix.string_of_inet_addr
    (inet_addr_of_bytes (String.init length (fun i -> Char.chr (byte i))))

let lean_uv_pton_v4 s : int lean_array option =
  Option.map
    (fun bytes -> Lean_array.init 4 (fun i -> to_value (byte_at bytes i)))
    (parse_address s ~length:4)

let lean_uv_ntop_v4 (octets : int lean_array) =
  print_address ~length:4 (fun i -> array_get octets i land 0xff)

(* Lean rejects a zone suffix such as [%eth0], which the C library might
   accept. *)
let lean_uv_pton_v6 s : int lean_array option =
  if String.contains s '%'
  then None
  else
    Option.map
      (fun bytes ->
        Lean_array.init 8 (fun i ->
            to_value
              ((byte_at bytes (2 * i) lsl 8) lor byte_at bytes ((2 * i) + 1))))
      (parse_address s ~length:16)

let lean_uv_ntop_v6 (segments : int lean_array) =
  print_address ~length:16 (fun i ->
      (array_get segments (i / 2) lsr (8 * (1 - (i mod 2)))) land 0xff)

(* Debugging *)

let lean_dbg_trace (s : string) (f : unit -> 'a) =
  panic_eprintln ~direct:false s;
  f ()

let lean_dbg_trace_if_shared (_ : string) (a : 'a) = a

(* As in Lean, the trace is written like the message of a panic: to the standard
   error of the process if [LEAN_ABORT_ON_PANIC] is set, and otherwise to Lean's
   standard error. *)
let lean_dbg_stack_trace (f : unit -> 'a) =
  print_backtrace ~direct:(abort_on_panic ());
  f ()

(* The runtime and the platform *)

let lean_runtime_mark_persistent (a : 'a) = a

let lean_runtime_mark_multi_threaded (a : 'a) = a

let lean_runtime_forget (_ : 'a) = ()

let lean_runtime_hold (_ : 'a) = ()

let lean_runtime_release_free_memory () = Gc.compact ()

let lean_internal_is_stage0 () = of_bool false

let lean_internal_has_llvm_backend () = of_bool false

(* The processors that are online, as in Lean, including those that the process
   is not allowed to run on (see [lean_platform.c]). *)
external online_processors : unit -> int = "lean_online_processors"
[@@noalloc]

let lean_internal_get_hardware_concurrency () = untag (online_processors ())

let lean_system_platform_windows () = of_bool Sys.win32

let lean_system_platform_emscripten () = of_bool false

let lean_system_platform_nbits () : nat = nat_of_int 64

(* As in Lean, these functions describe the platform that the runtime was built
   for, not the machine that it runs on. *)
let lean_system_platform_osx () =
  of_bool (String.equal Lean_target.system "macosx")

let lean_system_platform_linux () =
  of_bool (String.starts_with ~prefix:"linux" Lean_target.system)

let lean_runtime_deep_copy (a : 'a) : 'a io =
  match Lean_copy.copy (to_value a) with
  | Ok copy -> Ok (of_value copy)
  | Error message -> Error (User_error message)

(* The C mathematical functions *)

(* Rounding down and up is a single instruction where the processor supports it.
   Otherwise the compiler calls the C functions. *)

external round_down : float# -> float#
  = "caml_simd_float64_round_neg_inf_bytecode" "caml_simd_float64_round_neg_inf"
  [@@noalloc] [@@builtin]

external round_up : float# -> float#
  = "caml_simd_float64_round_pos_inf_bytecode" "caml_simd_float64_round_pos_inf"
  [@@noalloc] [@@builtin]

let[@inline] acos x = uf (Float.acos (f x))
let[@inline] acosh x = uf (Float.acosh (f x))
let[@inline] asin x = uf (Float.asin (f x))
let[@inline] asinh x = uf (Float.asinh (f x))
let[@inline] atan x = uf (Float.atan (f x))
let[@inline] atanh x = uf (Float.atanh (f x))
let[@inline] cbrt x = uf (Float.cbrt (f x))
let[@inline] ceil x = round_up x
let[@inline] cos x = uf (Float.cos (f x))
let[@inline] cosh x = uf (Float.cosh (f x))
let[@inline] exp x = uf (Float.exp (f x))
let[@inline] exp2 x = uf (Float.exp2 (f x))
let[@inline] floor x = round_down x
let[@inline] log x = uf (Float.log (f x))
let[@inline] log10 x = uf (Float.log10 (f x))
let[@inline] log1p x = uf (Float.log1p (f x))
let[@inline] log2 x = uf (Float.log2 (f x))
let[@inline] round x = uf (Float.round (f x))
let[@inline] sin x = uf (Float.sin (f x))
let[@inline] sinh x = uf (Float.sinh (f x))
let[@inline] sqrt x = uf (Float.sqrt (f x))
let[@inline] tan x = uf (Float.tan (f x))
let[@inline] tanh x = uf (Float.tanh (f x))
let[@inline] fabs x = uf (Float.abs (f x))
let[@inline] atan2 y x = uf (Float.atan2 (f y) (f x))
let[@inline] pow x y = uf (Float.pow (f x) (f y))
let[@inline] fma x y z = uf (Float.fma (f x) (f y) (f z))

external c_acosf : float32_u -> float32_u
  = "caml_acos_float32_bytecode" "acosf"
  [@@noalloc]

external c_acoshf : float32_u -> float32_u
  = "caml_acosh_float32_bytecode" "acoshf"
  [@@noalloc]

external c_asinf : float32_u -> float32_u
  = "caml_asin_float32_bytecode" "asinf"
  [@@noalloc]

external c_asinhf : float32_u -> float32_u
  = "caml_asinh_float32_bytecode" "asinhf"
  [@@noalloc]

external c_atanf : float32_u -> float32_u
  = "caml_atan_float32_bytecode" "atanf"
  [@@noalloc]

external c_atanhf : float32_u -> float32_u
  = "caml_atanh_float32_bytecode" "atanhf"
  [@@noalloc]

external c_cbrtf : float32_u -> float32_u
  = "caml_cbrt_float32_bytecode" "cbrtf"
  [@@noalloc]

external c_ceilf : float32_u -> float32_u
  = "caml_simd_float32_round_pos_inf_bytecode" "caml_simd_float32_round_pos_inf"
  [@@noalloc] [@@builtin]

external c_cosf : float32_u -> float32_u
  = "caml_cos_float32_bytecode" "cosf"
  [@@noalloc]

external c_coshf : float32_u -> float32_u
  = "caml_cosh_float32_bytecode" "coshf"
  [@@noalloc]

external c_expf : float32_u -> float32_u
  = "caml_exp_float32_bytecode" "expf"
  [@@noalloc]

external c_exp2f : float32_u -> float32_u
  = "caml_exp2_float32_bytecode" "exp2f"
  [@@noalloc]

external c_floorf : float32_u -> float32_u
  = "caml_simd_float32_round_neg_inf_bytecode" "caml_simd_float32_round_neg_inf"
  [@@noalloc] [@@builtin]

external c_logf : float32_u -> float32_u
  = "caml_log_float32_bytecode" "logf"
  [@@noalloc]

external c_log10f : float32_u -> float32_u
  = "caml_log10_float32_bytecode" "log10f"
  [@@noalloc]

external c_log1pf : float32_u -> float32_u
  = "caml_log1p_float32_bytecode" "log1pf"
  [@@noalloc]

external c_log2f : float32_u -> float32_u
  = "caml_log2_float32_bytecode" "log2f"
  [@@noalloc]

external c_roundf : float32_u -> float32_u
  = "caml_round_float32_bytecode" "roundf"
  [@@noalloc]

external c_sinf : float32_u -> float32_u
  = "caml_sin_float32_bytecode" "sinf"
  [@@noalloc]

external c_sinhf : float32_u -> float32_u
  = "caml_sinh_float32_bytecode" "sinhf"
  [@@noalloc]

external c_sqrtf : float32_u -> float32_u
  = "caml_sqrt_float32_bytecode" "sqrtf"
  [@@noalloc]

external c_tanf : float32_u -> float32_u
  = "caml_tan_float32_bytecode" "tanf"
  [@@noalloc]

external c_tanhf : float32_u -> float32_u
  = "caml_tanh_float32_bytecode" "tanhf"
  [@@noalloc]

external c_atan2f : float32_u -> float32_u -> float32_u
  = "caml_atan2_float32_bytecode" "atan2f"
  [@@noalloc]

external c_powf : float32_u -> float32_u -> float32_u
  = "caml_power_float32_bytecode" "powf"
  [@@noalloc]

external c_fmaf : float32_u -> float32_u -> float32_u -> float32_u
  = "caml_fma_float32_bytecode" "fmaf"
  [@@noalloc]

let[@inline] acosf x = c_acosf x
let[@inline] acoshf x = c_acoshf x
let[@inline] asinf x = c_asinf x
let[@inline] asinhf x = c_asinhf x
let[@inline] atanf x = c_atanf x
let[@inline] atanhf x = c_atanhf x
let[@inline] cbrtf x = c_cbrtf x
let[@inline] ceilf x = c_ceilf x
let[@inline] cosf x = c_cosf x
let[@inline] coshf x = c_coshf x
let[@inline] expf x = c_expf x
let[@inline] exp2f x = c_exp2f x
let[@inline] floorf x = c_floorf x
let[@inline] logf x = c_logf x
let[@inline] log10f x = c_log10f x
let[@inline] log1pf x = c_log1pf x
let[@inline] log2f x = c_log2f x
let[@inline] roundf x = c_roundf x
let[@inline] sinf x = c_sinf x
let[@inline] sinhf x = c_sinhf x
let[@inline] sqrtf x = c_sqrtf x
let[@inline] tanf x = c_tanf x
let[@inline] tanhf x = c_tanhf x
let[@inline] fabsf x = unbox_float32 (f32_abs (g x))
let[@inline] atan2f y x = c_atan2f y x
let[@inline] powf x y = c_powf x y
let[@inline] fmaf x y z = c_fmaf x y z

(* Input and output functions that need arrays: see [lean_io.ml]. *)

let lean_io_read_dir path : (string * string) lean_array io =
  Result.map lean_array_mk (read_dir_entries path)

(* Lean's [IO.Process.SpawnArgs]. *)
type spawn_args =
  { stdio : stdio_config;
    cmd : string;
    args : string lean_array;
    cwd : string option;
    env : (string * string option) lean_array;
    inherit_env : int#;
    setsid : int#
  }

let lean_io_process_spawn (a : spawn_args) =
  spawn a.stdio ~cmd:a.cmd ~args:(lean_array_to_list a.args) ~cwd:a.cwd
    ~env:(lean_array_to_list a.env) ~inherit_env:(tag a.inherit_env <> 0)
    ~setsid:(tag a.setsid <> 0)

let lean_sharecommon_quick (a : 'a) : 'a =
  of_value (Lean_share_common.share_common (to_value a))

let lean_state_sharecommon factory state (a : 'a) :
    'a * Lean_share_common.state =
  let shared, state =
    Lean_share_common.share_common_in_state factory state (to_value a)
  in
  of_value shared, state

let lean_sharecommon_eq a b = of_bool (Lean_share_common.equal a b)

let lean_sharecommon_hash a = int64_u_of_int (Lean_share_common.hash a)

let[@inline] lean_void_mk (_ : 'a) = ()

(* The replacement that the compiler uses, under [-lean-stub-missing-externs],
   for a function that is missing from this runtime. *)

let[@inline never] oxcaml_missing_extern message : Lean_value.t =
  if Sys.opaque_identity true then failwith message else to_value 0

let oxcaml_missing_extern_closure message (_ : Lean_value.t) : Lean_value.t =
  oxcaml_missing_extern message

(* Object identity *)

let[@inline] lean_is_scalar (x : 'a) = of_bool (Obj.is_int (Obj.repr x))

(* Lean's tag, including that of an immediate, is a 32-bit [unsigned]. *)
let lean_obj_tag_nat (x : Lean_value.t) : nat =
  let x = Lean_value.to_obj x in
  if Obj.is_int x
  then nat_of_int ((Obj.obj x : int) land 0xffff_ffff)
  else nat_of_int (Obj.tag x)

(* Lean answers from the reference count of an object. There is no reference
   count here, so any object may be referred to from elsewhere. As in Lean, a
   scalar is exclusive. *)
let[@inline] lean_is_exclusive_obj (x : 'a) = lean_is_scalar x

(* Lean code stores addresses, for example as keys of hash tables, and expects
   the address of an object never to change: see [Lean_identity]. A scalar has
   the odd address [2n + 1], where [n] is its OxCaml immediate. Lean computes
   the address in the same way from the number that it boxes. That number is not
   [n] in two cases. For a negative [Int], Lean boxes the low 32 bits. For a
   constructor without fields of a type that also has constructors with fields,
   Lean boxes the index among all the constructors of the type, and [n] is the
   index among those without fields. The address of an object is eight times
   its number, as if it were aligned in memory.

   Two values therefore have the same address exactly when they are physically
   equal. The translator relies on this property. It compiles a comparison of
   two addresses that have no other use to physical equality, without a call to
   this function (see [Lcnf_to_flambda]). *)
let lean_ptr_addr (x : 'a) =
  let x = Sys.opaque_identity (Obj.repr x) in
  if Obj.is_int x
  then
    usz
      (Nativeint.add
         (Nativeint.shift_left (Nativeint.of_int (Obj.obj x : int)) 1)
         1n)
  else nativeint_u_of_int (8 * Lean_identity.id x)

(* Numerals in syntax: decimal digits, with underscores anywhere. *)

let lean_decode_decimal_lit s : nat option =
  let valid = String.for_all (fun c -> (c >= '0' && c <= '9') || c = '_') s in
  let digits = String.concat "" (String.split_on_char '_' s) in
  if not valid
  then None
  else if String.equal digits ""
  then Some (nat_of_int 0)
  else nat_of_decimal digits

(* The version of Lean whose libraries this runtime corresponds to, and the
   target of that version for this machine: see [Lean_version]. *)

let lean_version_get_major () = nat_of_int Lean_version.major

let lean_version_get_minor () = nat_of_int Lean_version.minor

let lean_version_get_patch () = nat_of_int Lean_version.patch

let lean_version_get_is_release () = of_bool Lean_version.is_release

let lean_version_get_special_desc () = Lean_version.special_desc

(* No reference manual is configured. *)
let lean_manual_get_root () = ""

let lean_get_githash () = Lean_version.githash

let lean_system_platform_target () = Lean_version.target
