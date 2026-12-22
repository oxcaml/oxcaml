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

(* The kinds and the layout of the blocks that a Lean value can reach.

   Lean records the kind of an object in its header. Here the kind of a block is
   determined from its tag and, for an object of the runtime or an array, from
   its mark (see [Lean_mark]). The tags of constructors are below
   [Obj.forcing_tag], the lowest of the tags that OxCaml reserves. *)

type kind =
  | Array
  | Byte_array
  | Float_array
  | Ref
  | Thunk
  | Task
  | Promise
  | Closure
  | Infix
  | Leaf
  | External
  | Constructor

let scannable_fields block =
  match Obj.Uniform_or_mixed.(repr (of_block block)) with
  | Uniform -> Obj.size block
  | Mixed { scannable_prefix_len } -> scannable_prefix_len

let start_of_environment closure =
  let info = Obj.raw_field closure 1 in
  Nativeint.to_int
    (Nativeint.shift_right_logical (Nativeint.shift_left info 9) 10)

let enclosing_closure infix =
  Obj.add_offset infix (Int32.of_int (-(Obj.size infix * (Sys.word_size / 8))))

(* Boxed numbers are custom blocks, as are channels and other objects that
   cannot be copied. The first word of a custom block identifies its kind. *)
let operations custom = Obj.raw_field custom 0

let narrow_numbers = [operations (Obj.repr 0l); operations (Obj.repr 0.s)]

let numbers =
  operations (Obj.repr 0L) :: operations (Obj.repr 0n) :: narrow_numbers

let is_among numbers custom =
  List.exists (Nativeint.equal (operations custom)) numbers

(* A 32-bit number does not set the rest of its word. *)
let number_bits number =
  let bits = Obj.raw_field number 1 in
  if is_among narrow_numbers number
  then Nativeint.logand bits 0xFFFF_FFFFn
  else bits

(* The mark of [block], whose tag is 0 and whose scannable prefix has
   [scannable] fields. The result is [Lean_mark.nothing] if the block has no
   mark. *)
let mark block ~scannable =
  if scannable = 0 || scannable > Lean_mark.max_fields
  then Lean_mark.nothing
  else Lean_mark.find (Obj.field block 0)

(* Whether a value is a task that has not finished. *)
let is_unfinished_task value =
  Obj.is_block value
  && Obj.tag value = 0
  &&
  match Lean_mark.kind (mark value ~scannable:(scannable_fields value)) with
  | Task -> not (Lean_task.finished (Obj.obj value : Obj.t Lean_task.t))
  | Array | Byte_array | Float_array | Ref | Thunk | Nothing -> false

let classify block : kind =
  let tag = Obj.tag block in
  if tag = 0
  then
    let scannable = scannable_fields block in
    match Lean_mark.kind (mark block ~scannable) with
    | Array -> Array
    | Byte_array -> Byte_array
    | Float_array -> Float_array
    | Ref -> Ref
    | Thunk -> Thunk
    | Task -> Task
    | Nothing ->
      if
        Obj.size block = 1
        && scannable = 1
        && is_unfinished_task (Obj.field block 0)
      then Promise
      else Constructor
  else if tag = Obj.closure_tag
  then Closure
  else if tag = Obj.infix_tag
  then Infix
  else if
    tag = Obj.string_tag || tag = Obj.double_tag || tag = Obj.double_array_tag
    || (tag = Obj.custom_tag && is_among numbers block)
  then Leaf
  else if
    tag >= Obj.no_scan_tag || tag = Obj.cont_tag || tag = Obj.lazy_tag
    || tag = Obj.forward_tag || tag = Obj.forcing_tag || tag = Obj.object_tag
  then External
  else Constructor
