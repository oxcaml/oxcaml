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

(*= OxCaml-Written-By: ai:fable-5.2, ai:opus-5.5, ai:opus-5.6
    OxCaml-Review-Status: ai:astra-6.3:high, ai:fable-5.2:xhigh *)

(** Strings, slices and substrings. This module is included in [Lean_runtime],
    which describes how its functions are called.

    A string that Lean code creates is valid UTF-8. A string that OxCaml code
    passes to Lean code can be any sequence of bytes. The functions that read
    characters, step over them, test a position or read a byte all read such a
    sequence in the same way: the UTF-8 encoding of a Unicode scalar value is
    that character, and every other byte is a character of its own, which is
    read as ['A']. The functions that compare, hash or copy the bytes of a
    string use the bytes as they are. *)

(** A Lean [Bool]: see [Lean_prim.lean_bool]. *)
type lean_bool := Lean_prim.lean_bool

(** A Lean [Nat]: see [Lean_nat.nat]. *)
type nat := Lean_nat.nat

(** A Lean [String.Slice]. *)
type slice

(** A Lean [Substring.Raw]. *)
type substring

(** The natural number denoted by a slice of decimal digits with single
    underscores between them, or [None] if the slice has any other form:
    [String.Slice.toNat?]. A slice that ends beyond the end of its string is
    read up to the end of the string. *)
val lean_string_slice_to_nat : slice -> nat option

(** The hash of the bytes of a string: [String.hash]. *)
val lean_string_hash : string -> int64_u

(** The number of characters of a string: [String.length]. The characters are
    counted at each call, whereas Lean keeps their number in the string. *)
val lean_string_length : string -> nat

(** The number of bytes of a string: [String.utf8ByteSize]. *)
val lean_string_utf8_byte_size : string -> nat

(** The concatenation of two strings: [String.append]. *)
val lean_string_append : string -> string -> string

(** A string with a character added at the end: [String.push]. *)
val lean_string_push : string -> int# -> string

(** The string consisting of a list of characters: [String.ofList]. *)
val lean_string_mk : int list -> string

(** The character at a byte position of a string, or ['A'] if no valid character
    starts there: [String.Pos.Raw.get]. *)
val lean_string_utf8_get : string -> nat -> int#

(** As [lean_string_utf8_get], for a position that Lean knows to be valid:
    [String.Pos.Raw.get']. The position is still checked. *)
val lean_string_utf8_get_fast : string -> nat -> int#

(** The character at a byte position of a string, or [None] if no character
    starts there: [String.Pos.Raw.get?]. *)
val lean_string_utf8_get_opt : string -> nat -> int option

(** The character at a byte position of a string: [String.Pos.Raw.get!]. If no
    character starts there, this panics and returns ['A']. *)
val lean_string_utf8_get_bang : string -> nat -> int#

(** The byte position after the character at a position of a string, or the
    position plus one if it is at or beyond the end: [String.Pos.Raw.next]. *)
val lean_string_utf8_next : string -> nat -> nat

(** As [lean_string_utf8_next], for a position that Lean knows to be valid and
    not the end: [String.Pos.Raw.next']. *)
val lean_string_utf8_next_fast : string -> nat -> nat

(** The byte position of the character before a position of a string:
    [String.Pos.Raw.prev]. The result is zero for position zero, and the
    position minus one for a position beyond the end of the string. *)
val lean_string_utf8_prev : string -> nat -> nat

(** Whether a byte position is at or beyond the end of a string:
    [String.Pos.Raw.atEnd]. *)
val lean_string_utf8_at_end : string -> nat -> lean_bool

(** The part of a string from one byte position to another:
    [String.Pos.Raw.extract]. The result is empty unless the first position
    starts a character and is before the second. If the second position does not
    start a character, the result extends to the end of the string. *)
val lean_string_utf8_extract : string -> nat -> nat -> string

(** The bytes of a string from one position to another, both clamped to the size
    of the string: [String.extract]. *)
val lean_string_utf8_extract_fast : string -> nat -> nat -> string

(** A string with the character at a byte position replaced, or the string
    itself if no character starts there: [String.Pos.Raw.set]. *)
val lean_string_utf8_set : string -> nat -> int# -> string

(** Whether a byte position starts a character of a string or is its end:
    [String.Pos.Raw.isValid]. *)
val lean_string_is_valid_pos : string -> nat -> lean_bool

(** The byte at a position of a string, or zero if the position is out of
    bounds: [String.getUTF8Byte]. A byte that is not part of the encoding of a
    character is read as ['A'], as the character is. Lean code finds the start
    of a character by testing the bytes that it reads. *)
val lean_string_get_byte_fast : string -> nat -> int#

(** As [lean_string_get_byte_fast], for a [USize] position:
    [String.Internal.ugetUTF8Byte]. *)
val lean_string_uget_byte_fast : string -> nativeint_u -> int#

(** Whether two strings are equal: [String.decEq]. *)
val lean_string_dec_eq : string -> string -> lean_bool

(** Whether one string comes before another, comparing their bytes
    lexicographically: [String.decidableLT]. *)
val lean_string_dec_lt : string -> string -> lean_bool

(** The [Ordering] of two strings, by their bytes, with [lt], [eq] and [gt] as
    0, 1 and 2: [String.compare]. *)
val lean_string_compare : string -> string -> int#

(** Whether two strings have the same bytes over a range, given an offset into
    each and a length: [String.Slice.Pattern.Internal.memcmpStr]. A range that
    extends beyond the end of either string compares as different. So do two
    ranges that are not empty, of which one starts and ends at a character
    boundary and the other does not, which only strings that are not valid UTF-8
    can have with the same bytes. *)
val lean_string_memcmp : string -> string -> nat -> nat -> nat -> lean_bool

(** Whether the range of bytes of the first string comes before that of the
    second, with arguments as for [lean_string_memcmp]:
    [String.Slice.Pattern.Internal.memcmpStrLt]. *)
val lean_string_memcmp_lt : string -> string -> nat -> nat -> nat -> lean_bool

(** The [Ordering] of two ranges of bytes, with arguments as for
    [lean_string_memcmp]: [String.Slice.Pattern.Internal.memcmpStrCompare]. *)
val lean_string_memcmp_compare : string -> string -> nat -> nat -> nat -> int#

(** The decimal digits of a [USize]: [USize.repr]. *)
val lean_string_of_usize : nativeint_u -> string

(** The string itself, as linearity is not checked here: [String.markLinear]. *)
val lean_string_mark_linear : string -> string

(** The second string, since linearity is not checked here:
    [String.propagateMark]. *)
val lean_string_propagate_mark : string -> string -> string

(** The hash of the bytes of a slice: [String.Slice.hash]. *)
val lean_slice_hash : slice -> int64_u

(** Whether any character of a string satisfies a predicate:
    [String.Internal.any]. *)
val lean_string_any : string -> (int -> bool) -> lean_bool

(** Whether a string contains a character: [String.Internal.contains]. *)
val lean_string_contains : string -> int# -> lean_bool

(** The characters of a string folded from the left: [String.Internal.foldl]. *)
val lean_string_foldl : ('a -> int -> 'a) -> 'a -> string -> 'a

(** Whether a string is empty: [String.Internal.isEmpty]. *)
val lean_string_isempty : string -> lean_bool

(** The first character of a string, or ['A'] for the empty string:
    [String.Internal.front]. *)
val lean_string_front : string -> int#

(** Whether the first string is a prefix of the second:
    [String.Internal.isPrefixOf]. The prefix must end at a character boundary of
    the second string, as it does when both are valid UTF-8. *)
val lean_string_isprefixof : string -> string -> lean_bool

(** The byte position of the first occurrence of a character in a string, or the
    end of the string if there is none: [String.Internal.posOf]. *)
val lean_string_posof : string -> int# -> nat

(** The end of the longest run of characters that satisfy a predicate, starting
    at a byte position of a string: [String.Internal.nextWhile]. *)
val lean_string_nextwhile : string -> (int -> bool) -> nat -> nat

(** The number of characters of a string before a byte position:
    [String.Internal.offsetOfPos]. *)
val lean_string_offsetofpos : string -> nat -> nat

(** A string with the given number of characters removed from its start:
    [String.Internal.drop]. *)
val lean_string_drop : string -> nat -> string

(** A string with the given number of characters removed from its end:
    [String.Internal.dropRight]. *)
val lean_string_dropright : string -> nat -> string

(** A string with the given number of copies of a character appended:
    [String.Internal.pushn]. *)
val lean_string_pushn : string -> int# -> nat -> string

(** The strings of a list joined with a separator:
    [String.Internal.intercalate]. *)
val lean_string_intercalate : string -> string list -> string

(** A string without the spaces, tabs, line feeds and carriage returns at either
    end: [String.Internal.trim]. *)
val lean_string_trim : string -> string

(** A string with its first character made upper case if it is an ASCII letter:
    [String.Internal.capitalize]. *)
val lean_string_capitalize : string -> string

(** The lesser of two byte positions: [String.Pos.Raw.Internal.min]. *)
val lean_string_pos_min : nat -> nat -> nat

(** The difference of two byte positions, or zero if the second is greater:
    [String.Pos.Raw.Internal.sub]. *)
val lean_string_pos_sub : nat -> nat -> nat

(** The part of the underlying string delimited by a substring:
    [Substring.Raw.Internal.toString]. *)
val lean_substring_tostring : substring -> string

(** Whether the stop of a substring is not after its start:
    [Substring.Raw.Internal.isEmpty]. *)
val lean_substring_isempty : substring -> lean_bool

(** The character at a byte position of a substring, relative to its start:
    [Substring.Raw.Internal.get]. *)
val lean_substring_get : substring -> nat -> int#

(** The first character of a substring: [Substring.Raw.Internal.front]. *)
val lean_substring_front : substring -> int#

(** The byte position of the character before a position of a substring, both
    relative to its start: [Substring.Raw.Internal.prev]. *)
val lean_substring_prev : substring -> nat -> nat

(** A substring with the given number of characters removed from its start:
    [Substring.Raw.Internal.drop]. *)
val lean_substring_drop : substring -> nat -> substring

(** The part of a substring between two byte positions relative to its start,
    clamped to its stop: [Substring.Raw.Internal.extract]. *)
val lean_substring_extract : substring -> nat -> nat -> substring

(** The longest prefix of a substring whose characters satisfy a predicate:
    [Substring.Raw.Internal.takeWhile]. *)
val lean_substring_takewhile : substring -> (int -> bool) -> substring

(** Whether every character of a substring satisfies a predicate:
    [Substring.Raw.Internal.all]. As in Lean, if the positions of the substring
    are not valid and in order, this panics and returns [true]. *)
val lean_substring_all : substring -> (int -> bool) -> lean_bool

(** Whether two substrings have the same characters, after any invalid positions
    have been moved to the end of the string: [Substring.Raw.Internal.beq]. *)
val lean_substring_beq : substring -> substring -> lean_bool
