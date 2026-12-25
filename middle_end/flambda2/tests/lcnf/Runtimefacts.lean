/-
                                   OxCaml
                                Jane Street

                                MIT License

  Copyright (c) 2026 Jane Street Group LLC
  opensource-contacts@janestreet.com

  Permission is hereby granted, free of charge, to any person obtaining a
  copy of this software and associated documentation files (the "Software"),
  to deal in the Software without restriction, including without limitation
  the rights to use, copy, modify, merge, publish, distribute, sublicense,
  and/or sell copies of the Software, and to permit persons to whom the
  Software is furnished to do so, subject to the following conditions:

  The above copyright notice and this permission notice shall be included
  in all copies or substantial portions of the Software.

  THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
  IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
  FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL
  THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
  LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING
  FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER
  DEALINGS IN THE SOFTWARE.
-/

import Lean.Runtime
import Lean.Compiler.FFI
import Lean.Cadical.Internal

/-! The facts about the runtime and its build that Lean's libraries compute
when their modules are initialised. A program that imports all of `Lean`
initialises these modules, and `Lean.Shell`, whose primitives are declared
again here because importing that module would compile the whole of Lean.

The limits of Lean's objects and the defaults of Lean's command line are
those of Lean. The other facts differ from Lean's (see "Facts about the
runtime" in lean/doc/LEAN-SEMANTIC-DIFFERENCES.md), so only a property of each
is printed. runtime_checks.ml checks their values. -/

@[extern "lean_internal_is_multi_thread"]
opaque isMultiThread (_ : Unit) : Bool

@[extern "lean_internal_is_debug"]
opaque isDebug (_ : Unit) : Bool

@[extern "lean_internal_has_address_sanitizer"]
opaque hasAddressSanitizer (_ : Unit) : Bool

@[extern "lean_internal_get_default_max_memory"]
opaque getDefaultMaxMemory (_ : Unit) : Nat

@[extern "lean_internal_get_default_max_heartbeat"]
opaque getDefaultMaxHeartbeat (_ : Unit) : Nat

@[extern "lean_internal_get_default_verbose"]
opaque getDefaultVerbose (_ : Unit) : Bool

@[extern "lean_internal_get_believer_trust_level"]
opaque getBelieverTrustLevel (_ : Unit) : UInt32

@[extern "lean_internal_get_build_type"]
opaque getBuildType (_ : Unit) : String

/-- As `Lean.defaultTrustLevel`, a constant computed from a primitive when
its module is initialised. -/
def defaultTrustLevel : UInt32 := getBelieverTrustLevel () + 1

def limits : List String :=
  [toString Lean.closureMaxArgs, toString Lean.maxCtorNumObjs,
   toString Lean.maxCtorScalarsSize, toString Lean.maxCtorTag,
   toString Lean.usizeSize]

def defaults : List String :=
  [toString (isMultiThread ()), toString (isDebug ()),
   toString (hasAddressSanitizer ()), toString (getDefaultMaxMemory ()),
   toString (getDefaultMaxHeartbeat ()), toString (getDefaultVerbose ()),
   toString defaultTrustLevel]

open Lean.Compiler.FFI in
def different : List String :=
  [toString (decide (2 ^ 61 ≤ Lean.maxSmallNat ∧ Lean.maxSmallNat < 2 ^ 64)),
   toString (decide (Lean.libUVVersion < 2 ^ 32)),
   toString (decide (Lean.openSSLVersion == Lean.openSSLLinkedVersion)),
   toString (getCFlags "root" |>.take 2),
   toString (decide ((getInternalCFlags "root").size
     + (getLinkerFlags "root").size
     + (getInternalLinkerFlags "root").size < 1000)),
   toString (decide (Lean.Cadical.Internal.signature.length < 1000)),
   toString (decide ((getBuildType ()).length < 1000))]

def results : List String := limits ++ defaults ++ different
