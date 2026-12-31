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

(*= OxCaml-Written-By: ai:fable-5.2, ai:opus-5.5
    OxCaml-Review-Status: ai:astra-6.3:high, ai:fable-5.2:xhigh *)

(* Strings, slices and substrings. A [String] is an OxCaml string containing
   UTF-8. There is no reference counting, so every update of a string makes a
   copy.

   A string that Lean code creates is valid UTF-8, and Lean's string functions
   rely on that. Those that are compiled from Lean do not check it: a search
   backwards for the start of a character, for example, does not stop at the
   start of a string whose first byte continues a character. OxCaml code can
   pass any sequence of bytes as a [String], so the functions below read every
   sequence of bytes as a sequence of characters, and all in the same way. The
   UTF-8 encoding of a Unicode scalar value is one character. Any other byte is
   a character of its own, which is read as [default_char]. Lean code that reads
   a string through these functions therefore reads a valid string of the same
   length, with a character boundary wherever one of them reports one. A valid
   string is read as Lean reads it. The functions that compare, hash or copy the
   bytes of a string use the bytes as they are. *)

open Lean_prim
open Lean_nat
open Lean_hash
open Lean_panic

let lean_string_hash s = hash_string s ~pos:0 ~len:(String.length s)

(* Whether the two highest bits of the byte [c] are 1 and 0, as in every byte of
   an encoding after the first. *)
let[@inline] is_continuation c = c land 0xc0 = 0x80

(* The size of the encoding that the first byte [c] announces, or 1 if [c]
   cannot be a first byte. *)
let[@inline] char_width c =
  if c land 0x80 = 0
  then 1
  else if c land 0xe0 = 0xc0
  then 2
  else if c land 0xf0 = 0xe0
  then 3
  else if c land 0xf8 = 0xf0
  then 4
  else 1

let default_char = Char.code 'A'

(* The size of the UTF-8 encoding of the character [c]. *)
let[@inline] utf8_size c =
  if c < 0x80 then 1 else if c < 0x800 then 2 else if c < 0x10000 then 3 else 4

(* The character whose encoding starts with the byte [c] at [i], or [-1] if no
   encoding of a Unicode scalar value starts there. The encoding of a character
   is [char_width c] bytes: [c], then bytes that continue it. It is the shortest
   encoding of that character. *)
let decode_slow s i c =
  let size = String.length s in
  (* The byte [k] places after [i], with only its highest bit inverted. It is
     below 0x40 if and only if the byte continues a character, and its six
     lowest bits are then those of the byte. *)
  let cont k = byte_at s (i + k) lxor 0x80 in
  if c land 0xe0 = 0xc0
  then
    if i + 1 >= size
    then -1
    else
      let b1 = cont 1 in
      let r = ((c land 0x1f) lsl 6) lor b1 in
      if b1 < 0x40 && r >= 0x80 then r else -1
  else if c land 0xf0 = 0xe0
  then
    if i + 2 >= size
    then -1
    else
      let b1 = cont 1 and b2 = cont 2 in
      let r = ((c land 0x0f) lsl 12) lor (b1 lsl 6) lor b2 in
      if b1 lor b2 < 0x40 && r >= 0x800 && (r < 0xd800 || r > 0xdfff)
      then r
      else -1
  else if c land 0xf8 = 0xf0
  then
    if i + 3 >= size
    then -1
    else
      let b1 = cont 1 and b2 = cont 2 and b3 = cont 3 in
      let r = ((c land 0x07) lsl 18) lor (b1 lsl 12) lor (b2 lsl 6) lor b3 in
      if b1 lor b2 lor b3 < 0x40 && r >= 0x10000 && r <= 0x10ffff then r else -1
  else -1

let[@inline] decode s i =
  let c = byte_at s i in
  if c < 0x80 then c else decode_slow s i c

let[@inline] get s i =
  if i < 0 || i >= String.length s
  then default_char
  else
    let c = decode s i in
    if c < 0 then default_char else c

(* Lean guarantees that a [Char] is a Unicode scalar value. *)
let add_char buf c = Buffer.add_utf_8_uchar buf (Uchar.unsafe_of_int c)

(* [a + b] for non-negative [a] and [b], saturating at [max_int]. *)
let[@inline] sat_add a b =
  let r = a + b in
  if r < 0 then max_int else r

(* The position of the first byte of the encoding that contains the byte at [i],
   if that encoding starts [k] to 3 bytes before [i], and -1 otherwise. The
   bytes less than [k] before [i] continue a character. *)
let rec encoding_start s i k =
  if k > i
  then -1
  else
    let c = byte_at s (i - k) in
    if is_continuation c
    then if k < 3 then encoding_start s i (k + 1) else -1
    else if char_width c > k && decode_slow s (i - k) c >= 0
    then i - k
    else -1

(* Whether the byte at [i], which continues a character, belongs to the encoding
   of a character that starts before [i]. *)
let[@inline] continues s i = encoding_start s i 1 >= 0

(* Whether a character starts at [i], which is less than the size of [s]. This
   is the case unless the byte at [i] is inside the encoding of a character. *)
let[@inline] starts_char s i =
  (not (is_continuation (byte_at s i))) || not (continues s i)

(* The number of bytes of the character that starts at [i] with the byte [c],
   which is not an ASCII character. *)
let[@inline] wide_width s i c =
  if decode_slow s i c < 0 then 1 else char_width c

(* The number of bytes of the character that starts at [i], which is less than
   the size of [s]. *)
let[@inline] width s i =
  let c = byte_at s i in
  if c < 0x80 then 1 else wide_width s i c

let[@inline] next s i =
  if i >= String.length s then sat_add i 1 else i + width s i

(* The start of the character before [i], where the byte before [i] continues a
   character. That byte is a character of its own unless it is inside the
   encoding of a character, which then starts at most three bytes earlier. *)
let prev_wide s i =
  let start = encoding_start s (i - 1) 1 in
  if start >= 0 then start else i - 1

let prev s i =
  if i = 0
  then 0
  else if i > String.length s
  then i - 1
  else if is_continuation (byte_at s (i - 1))
  then prev_wide s i
  else i - 1

let extract s b e =
  let size = String.length s in
  if b >= e || b >= size || not (starts_char s b)
  then ""
  else
    let e = if e > size then size else e in
    let e = if e < size && not (starts_char s e) then size else e in
    String.sub s b (e - b)

(* Eight bytes of a string as a word, in the byte order of the machine. The
   position is not checked. *)
external unsafe_get_int64 : string -> int -> int64 = "%caml_string_get64u"

(* The number of the eight bytes of [word] that continue a character, that is,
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

(* Lean keeps the number of characters in the string. Here it is counted at each
   call, eight bytes at a time: it is the number of bytes that do not continue a
   character. *)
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

let lean_string_utf8_get_fast = lean_string_utf8_get

let lean_string_utf8_get_opt s i : int option =
  let i = index i in
  if i >= String.length s || not (starts_char s i) then None else Some (get s i)

let lean_string_utf8_get_bang s i =
  match lean_string_utf8_get_opt s i with
  | Some c -> untag c
  | None ->
    untag
      (lean_panic_fn default_char "Error: invalid `String.Pos` at `String.get!`")

let[@inline] lean_string_utf8_next s i =
  if is_small i && small_nat_to_int i < String.length s
  then nat_of_int (next s (small_nat_to_int i))
  else lean_nat_add i (nat_of_int 1)

let lean_string_utf8_next_fast = lean_string_utf8_next

let lean_string_utf8_prev s i =
  if is_small i
  then nat_of_int (prev s (small_nat_to_int i))
  else lean_nat_sub i (nat_of_int 1)

let[@inline] lean_string_utf8_at_end s i = of_bool (index i >= String.length s)

let lean_string_utf8_extract s b e = extract s (index b) (index e)

let lean_string_utf8_extract_fast s b e =
  let size = String.length s in
  let b = min (index b) size and e = min (index e) size in
  if b >= e then "" else String.sub s b (e - b)

let lean_string_utf8_set s i c =
  let i = index i and c = tag c in
  let size = String.length s in
  if i >= size
  then s
  else
    let old = byte_at s i in
    if old < 0x80 && c < 0x80
    then begin
      let r = Bytes.of_string s in
      Bytes.unsafe_set r i (Char.unsafe_chr c);
      Bytes.unsafe_to_string r
    end
    else if not (starts_char s i)
    then s
    else
      let w = width s i in
      let buf = Buffer.create (size + 4) in
      Buffer.add_substring buf s 0 i;
      add_char buf c;
      Buffer.add_substring buf s (i + w) (size - i - w);
      Buffer.contents buf

let lean_string_is_valid_pos s i =
  let i = index i and size = String.length s in
  of_bool (i = size || (i < size && starts_char s i))

(* The byte [c] at [i] as Lean code reads it, where [c] is not an ASCII
   character. Lean code finds the start of a character by testing bytes, and
   relies on every character having a first byte. A byte that is a character of
   its own is therefore read as [default_char], as the character is. *)
let[@inline never] shown_byte s i c =
  if is_continuation c
  then if continues s i then c else default_char
  else if decode_slow s i c >= 0
  then c
  else default_char

let[@inline] string_byte s i =
  if i >= 0 && i < String.length s
  then
    let c = byte_at s i in
    if c < 0x80 then c else shown_byte s i c
  else 0

let[@inline] lean_string_get_byte_fast s i = untag (string_byte s (index i))

let[@inline] lean_string_uget_byte_fast s i =
  untag (string_byte s (usize_to_int i))

let[@inline] lean_string_dec_eq a b = of_bool (String.equal a b)

let[@inline] lean_string_dec_lt a b = of_bool (String.compare a b < 0)

let lean_string_compare a b = ordering (String.compare a b)

(* Whether [i], which is at most the size of [s], is the end of [s] or the start
   of a character. *)
let[@inline] is_boundary s i = i >= String.length s || starts_char s i

(* Whether the [len] bytes of [a] from [apos] and those of [b] from [bpos],
   which are the same bytes, are also the same characters. Lean code that finds
   two ranges equal, and knows that one of them starts and ends at a character
   boundary, takes the other to do so too. That holds for valid strings. In
   other strings the bytes outside a range determine how the bytes at its ends
   are read. Two ranges that both start inside a character are compared as
   bytes, as in Lean, and so are two empty ranges. *)
let same_characters a b apos bpos len =
  len = 0
  ||
  let starts = is_boundary a apos in
  Bool.equal starts (is_boundary b bpos)
  && ((not starts)
     || Bool.equal (is_boundary a (apos + len)) (is_boundary b (bpos + len)))

let nat_memcmp a b apos bpos len =
  let apos = index apos and bpos = index bpos and len = index len in
  let c = memcmp a b apos bpos len in
  if c = 0 && not (same_characters a b apos bpos len) then 1 else c

let lean_string_memcmp a b apos bpos len =
  of_bool (nat_memcmp a b apos bpos len = 0)

let lean_string_memcmp_lt a b apos bpos len =
  of_bool (nat_memcmp a b apos bpos len < 0)

let lean_string_memcmp_compare a b apos bpos len =
  ordering (nat_memcmp a b apos bpos len)

let lean_string_of_usize n = Printf.sprintf "%nu" (box_nativeint n)

let[@inline] lean_string_mark_linear (s : string) = s

let[@inline] lean_string_propagate_mark (_ : string) (s : string) = s

(* A [String.Slice] or a [Substring.Raw]: a string and two positions. The record
   has the layout of both Lean structures. *)
type slice =
  { str : string;
    start : nat;
    stop : nat
  }

type substring = slice

(* [String.Slice.toNat?]: digits, with single underscores between them. *)
let lean_string_slice_to_nat (sl : slice) : nat option =
  let s = sl.str in
  (* Lean reads up to the end of the string when the slice ends beyond it. *)
  let start = index sl.start in
  let stop = min (index sl.stop) (String.length s) in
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

let lean_slice_hash sl =
  let pos = small_nat_to_int sl.start in
  let len = small_nat_to_int sl.stop - pos in
  hash_string sl.str ~pos ~len

(* Functions implemented in Lean by [String.Internal] *)

(* The end of the longest run of characters from [i] that satisfy [p]. *)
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

let lean_string_isprefixof p s =
  of_bool
    (String.starts_with ~prefix:p s && same_characters p s 0 0 (String.length p))

let lean_string_posof s c =
  let c = tag c in
  nat_of_int (take_while s (String.length s) (fun c' -> c <> c') 0)

let lean_string_nextwhile s p i =
  if is_small i
  then nat_of_int (take_while s (String.length s) p (small_nat_to_int i))
  else i

let lean_string_offsetofpos s pos =
  let pos = index pos and size = String.length s in
  let rec go i n = if i >= pos || i >= size then n else go (next s i) (n + 1) in
  nat_of_int (go 0 0)

let rec skip_chars s i n =
  if n = 0 || i >= String.length s then i else skip_chars s (next s i) (n - 1)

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
  if c >= 0x61 && c <= 0x7a
  then lean_string_utf8_set s (nat_of_int 0) (untag (c - 32))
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

let lean_substring_tostring ss = extract ss.str (index ss.start) (index ss.stop)

let lean_substring_isempty ss = of_bool (nat_le ss.stop ss.start)

let lean_substring_get ss i =
  untag (get ss.str (sat_add (index ss.start) (index i)))

let lean_substring_front ss = lean_substring_get ss (nat_of_int 0)

let lean_substring_prev ss i =
  if is_zero i
  then i
  else
    let start = ss.start in
    lean_nat_sub (lean_string_utf8_prev ss.str (lean_nat_add start i)) start

(* The position [n] characters after [i], stopping only at [stop] itself. Beyond
   the end of the string, each position [j] is followed by [j + 1]. *)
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
  { ss with start = substring_nextn ss.str ss.stop ss.start n }

let lean_substring_extract ss b e =
  if nat_le e b
  then { str = ""; start = nat_of_int 0; stop = nat_of_int 0 }
  else
    let start = ss.start and stop = ss.stop in
    { str = ss.str;
      start = lean_string_pos_min stop (lean_nat_add b start);
      stop = lean_string_pos_min stop (lean_nat_add e start)
    }

(* The end of the longest run of characters from [i] that satisfy [p], up to
   [stop]. Every position beyond the end of the string is treated as holding the
   default character. *)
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
  { ss with stop = substring_take_while ss.str ss.stop p ss.start }

let[@inline] valid_pos s i = to_bool (lean_string_is_valid_pos s i)

(* Lean converts the substring to a slice, which panics unless its positions are
   valid and in order, and then continues with the empty slice. The message is
   that of [Option.get!] in the corresponding Lean version, including its
   position in Lean's sources. *)
let lean_substring_all ss p =
  let s = ss.str in
  let start = ss.start and stop = ss.stop in
  if valid_pos s start && valid_pos s stop && nat_le start stop
  then
    let stop = small_nat_to_int stop in
    of_bool (take_while s stop p (small_nat_to_int start) >= stop)
  else
    of_bool
      (lean_panic_fn true
         "PANIC at Option.get! Init.Data.Option.BasicAux:22:14: value is none")

(* [Substring.Raw.repair]: an invalid position becomes the end. *)
let[@inline] repaired s (i : nat) =
  if valid_pos s i then small_nat_to_int i else String.length s

(* [String.Pos.Raw.substrEq], for ranges that lie within the strings: whether
   the characters of [s1] from [off1] to [stop1] are the same as those of [s2]
   from [off2]. *)
let rec substr_eq s1 s2 off1 off2 stop1 =
  off1 >= stop1
  ||
  let c1 = get s1 off1 and c2 = get s2 off2 in
  c1 = c2 && substr_eq s1 s2 (off1 + utf8_size c1) (off2 + utf8_size c2) stop1

let lean_substring_beq ss1 ss2 =
  let s1 = ss1.str and s2 = ss2.str in
  let start1 = repaired s1 ss1.start in
  let start2 = repaired s2 ss2.start in
  let size1 = max 0 (repaired s1 ss1.stop - start1) in
  let size2 = max 0 (repaired s2 ss2.stop - start2) in
  of_bool (size1 = size2 && substr_eq s1 s2 start1 start2 (start1 + size1))
