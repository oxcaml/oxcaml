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

(*= OxCaml-Written-By: ai:fable-5.2, ai:opus-5.5
    OxCaml-Review-Status: ai:astra-6.3:high, ai:fable-5.2:xhigh *)

(* Marks for the objects of the runtime and for arrays.

   Lean records the kind of an object in its header. There is no such header
   here. Instead, every reference, thunk, task and array has a mark as its first
   field, which records the kind of the object. [Lean_block.classify]
   distinguishes these objects from all the other values built by Lean code by
   comparing the first field of a block with the marks. No other value contains
   a mark.

   A mark is never replaced. In particular it does not record whether several
   domains can reach the object, as the header of a Lean object does (see
   [Lean_task_cell.value]). *)

type kind =
  | Array
  | Byte_array
  | Float_array
  | Ref
  | Thunk
  | Task
  | Nothing

type t = { kind : kind }

let array = { kind = Array }

let byte_array = { kind = Byte_array }

let float_array = { kind = Float_array }

let reference = { kind = Ref }

let thunk = { kind = Thunk }

let task = { kind = Task }

let kind t = t.kind

let nothing = { kind = Nothing }

let marks = [array; byte_array; float_array; reference; thunk; task]

let find (x : Obj.t) =
  let rec go = function
    | [] -> nothing
    | mark :: marks -> if x == Obj.repr mark then mark else go marks
  in
  go marks

(* The largest object that has a mark is an array, which has five fields (see
   [Lean_vector]). *)
let max_fields = 8

let external_object (block : 'a) : 'a =
  Obj.obj (Obj.with_tag Obj.object_tag (Obj.repr block))
