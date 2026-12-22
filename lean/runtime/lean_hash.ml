(*= OxCaml-Written-By: ai:fable-5.2, ai:opus-5.5
    OxCaml-Review-Status: ai:astra-6.3:high, ai:fable-5.2:xhigh *)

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

(* Hash functions of Lean's runtime. Hash tables in Lean code and the hashes
   stored in names, levels and expressions depend on them. *)

(* The multiplier of MurmurHash64A, which Lean's [hash] also uses. *)
let murmur_multiplier = 0xc6a4_a793_5bd1_e995L

let mix_hash h k =
  let m = murmur_multiplier in
  let k = Int64.mul k m in
  let k = Int64.logxor k (Int64.shift_right_logical k 47) in
  let k = Int64.logxor k m in
  Int64.mul (Int64.logxor h k) m

(* Lean's [mixHash32], on numbers below [2^32]. *)
let mix_hash32 h k =
  let k = k * 0xcc9e_2d51 land 0xffff_ffff in
  let k = k lxor (k lsr 15) in
  let k = k * 0x1b87_3593 land 0xffff_ffff in
  let h = h lxor k in
  let rotated = (h lsl 13) lor (h lsr 19) in
  let h = rotated land 0xffff_ffff in
  ((h * 5) + 0xe654_6b64) land 0xffff_ffff

(* MurmurHash64A, as in Lean's runtime. The seed and the hash are unboxed
   because this function is not inlined, and would otherwise allocate a box for
   the hash of every string. *)
let murmur_hash (s : string) ~pos ~len (seed : int64_u) : int64_u =
  if pos < 0 || len < 0 || pos > String.length s - len
  then
    invalid_arg
      (Printf.sprintf
         "Lean_hash.murmur_hash: pos=%d, len=%d, string length=%d; expected 0 \
          <= pos <= pos + len <= string length"
         pos len (String.length s));
  let seed = Lean_prim.box_int64 seed in
  let m = murmur_multiplier in
  let h = ref (Int64.logxor seed (Int64.mul (Int64.of_int len) m)) in
  let blocks = len / 8 in
  for i = 0 to blocks - 1 do
    let k = Int64.mul (String.get_int64_le s (pos + (i * 8))) m in
    let k = Int64.mul (Int64.logxor k (Int64.shift_right_logical k 47)) m in
    h := Int64.mul (Int64.logxor !h k) m
  done;
  let tail = pos + (blocks * 8) in
  let rest = len land 7 in
  if rest > 0
  then begin
    for i = rest - 1 downto 0 do
      let byte = Int64.of_int (Char.code (String.unsafe_get s (tail + i))) in
      h := Int64.logxor !h (Int64.shift_left byte (8 * i))
    done;
    h := Int64.mul !h m
  end;
  let h = !h in
  let h = Int64.mul (Int64.logxor h (Int64.shift_right_logical h 47)) m in
  Lean_prim.unbox_int64 (Int64.logxor h (Int64.shift_right_logical h 47))

(* The seed with which Lean hashes strings and byte arrays. *)
let string_seed = 11L

let[@inline] hash_string s ~pos ~len =
  murmur_hash s ~pos ~len (Lean_prim.unbox_int64 string_seed)
