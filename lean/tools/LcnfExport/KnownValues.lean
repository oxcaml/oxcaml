/-
                                OxCaml
                             Jane Street

                          Apache License 2.0

  Copyright (c) 2026 Jane Street Group LLC
  opensource-contacts@janestreet.com

  Parts of this file are derived from Lean 4, which is
  Copyright (c) Microsoft Corporation, Lean FRO, LLC, Amazon.com, Inc. or its
  affiliates, and other contributors, and is released under the Apache
  License, Version 2.0. Those parts have been modified.

  Licensed under the Apache License, Version 2.0 (the "License"); you may
  not use this file except in compliance with the License. You may obtain a
  copy of the License in the file LICENSE in this directory, or at

      http://www.apache.org/licenses/LICENSE-2.0

  Unless required by applicable law or agreed to in writing, software
  distributed under the License is distributed on an "AS IS" BASIS, WITHOUT
  WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied. See the
  License for the specific language governing permissions and limitations
  under the License.
-/

import LcnfExport.Sexp
import Lean

/-!
The values that are known at export time. A floating-point number that
Lean's library computes from literals is computed here, by that library, and
written out as a literal.
-/

open Lean Compiler LCNF

namespace LcnfExport

/-- A value that is known at export time: a literal, or the result of a
function of Lean's library applied to known values. -/
inductive Known where
  | nat (n : Nat)
  | int (i : Int)
  | bool (b : Bool)
  | uint32 (n : UInt32)
  | uint64 (n : UInt64)
  | float (x : Float)
  | float32 (x : Float32)

/-- The value of a mono value whose arguments are all known, for the
functions that construct floating-point numbers from literals. The value is
computed by calling the function itself, so the result is bit-for-bit
identical to that of the compiled call. `known` contains the variables in
scope whose values are known, and `consts` the constants whose values are
known (see `State.knownConsts`). -/
def knownValue (known : Std.HashMap FVarId Known) (consts : NameMap Known) :
    LetValue .pure → Option Known
  | .lit (.nat n) => some (.nat n)
  | .lit (.uint32 n) => some (.uint32 n)
  | .lit (.uint64 n) => some (.uint64 n)
  | .const f _ args _ => do
    let args ← args.mapM fun (a : Arg .pure) =>
      match a with
      | .fvar x => known[x]?
      | _ => none
    match f, args with
    | ``Bool.true, #[] => some (.bool true)
    | ``Bool.false, #[] => some (.bool false)
    | ``Int.ofNat, #[.nat n] => some (.int (Int.ofNat n))
    | ``Int.negSucc, #[.nat n] => some (.int (Int.negSucc n))
    | ``Int.neg, #[.int i] => some (.int (-i))
    | ``Float.ofScientific, #[.nat m, .bool s, .nat e] =>
      some (.float (Float.ofScientific m s e))
    | ``Float.ofNat, #[.nat n] => some (.float (Float.ofNat n))
    | ``Float.ofInt, #[.int i] => some (.float (Float.ofInt i))
    | ``Float.neg, #[.float x] => some (.float (Float.neg x))
    | ``Float.ofBits, #[.uint64 n] => some (.float (Float.ofBits n))
    | ``Float.toFloat32, #[.float x] => some (.float32 x.toFloat32)
    | ``Float32.ofScientific, #[.nat m, .bool s, .nat e] =>
      some (.float32 (Float32.ofScientific m s e))
    | ``Float32.ofNat, #[.nat n] => some (.float32 (Float32.ofNat n))
    | ``Float32.ofInt, #[.int i] => some (.float32 (Float32.ofInt i))
    | ``Float32.neg, #[.float32 x] => some (.float32 (Float32.neg x))
    | ``Float32.ofBits, #[.uint32 n] => some (.float32 (Float32.ofBits n))
    | ``Float32.toFloat, #[.float32 x] => some (.float x.toFloat)
    | f, #[] => consts.find? f
    | _, _ => none
  | _ => none

/-- A known floating-point number as a literal of the given type of the
lowered code. The literal specifies the bits of the number. There is no
literal for a NaN, whose bits Lean does not specify. -/
def Known.literal? (type : Expr) : Known → Option Sexp
  | .float x =>
    if type == ImpureType.float && !x.isNaN then
      some (.form "f64" #[.num x.toBits])
    else none
  | .float32 x =>
    if type == ImpureType.float32 && !x.isNaN then
      some (.form "f32" #[.num x.toBits])
    else none
  | _ => none

end LcnfExport
