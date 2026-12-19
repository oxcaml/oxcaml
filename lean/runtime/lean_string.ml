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

(* Strings, slices and substrings. A [String] is an OxCaml string containing
   UTF-8. There is no reference counting, so every update of a string makes a
   copy. *)

open Lean_prim
open Lean_nat
open Lean_hash
open Lean_panic

let lean_string_hash s = murmur_hash s ~pos:0 ~len:(String.length s) #11L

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

let lean_string_compare a b = ordering (String.compare a b)

let[@inline] nat_memcmp a b apos bpos len =
  memcmp a b (index apos) (index bpos) (index len)

let lean_string_memcmp a b apos bpos len =
  of_bool (nat_memcmp a b apos bpos len = 0)

let lean_string_memcmp_lt a b apos bpos len =
  of_bool (nat_memcmp a b apos bpos len < 0)

let lean_string_memcmp_compare a b apos bpos len =
  ordering (nat_memcmp a b apos bpos len)

let lean_string_of_usize n = Printf.sprintf "%nu" (box_nativeint n)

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
