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

/-! Functions declared with `@[extern "name"]`, where `name` is not a function
of the runtime but the name under which a Lean function is exported with
`@[export name]`. A call to such a function calls the Lean function.

`lean --run` cannot call a function declared with `@[extern]` in the program
that it runs. Under `lean --run` the exported functions are therefore called
directly, and the output is the same provided that the functions declared
with `@[extern]` behave like the exported ones. -/

open Lean

@[export lcnf_test_describe]
def describe (count : Nat) (what : String) : String :=
  s!"{count} of {what}"

@[extern "lcnf_test_describe"]
opaque describeExtern (count : @& Nat) (what : @& String) : String

@[export lcnf_test_scale]
def scale (x : UInt32) (factor : Float) (negate : Bool) : Float :=
  let y := x.toFloat * factor
  if negate then -y else y

@[extern "lcnf_test_scale"]
opaque scaleExtern (x : UInt32) (factor : Float) (negate : Bool) : Float

/-! These are exported by Lean's library. -/

@[extern "lean_name_append_index_after"]
opaque appendIndexExtern (n : Name) (index : Nat) : Name

@[extern "lean_name_append_after"]
opaque appendSuffixExtern (n : Name) (suffix : String) : Name

@[extern "lean_io_error_to_string"]
opaque errorToStringExtern (e : IO.Error) : String

@[extern "lean_mk_io_user_error"]
opaque userErrorExtern (message : String) : IO.Error

def main : IO Unit := do
  let compiled := (← IO.appPath).fileStem != some "lean"
  let pick {α : Type} (extern direct : α) : α :=
    if compiled then extern else direct
  let describe' := pick describeExtern describe
  let scale' := pick scaleExtern scale
  let appendIndex := pick appendIndexExtern Name.appendIndexAfter
  let appendSuffix := pick appendSuffixExtern Name.appendAfter
  let errorToString := pick errorToStringExtern IO.Error.toString
  let userError := pick userErrorExtern IO.userError
  IO.println (describe' 3 "four")
  IO.println ((List.range 3).map (describe' · "x"))
  IO.println (scale' 7 1.5 false)
  IO.println ([true, false].map (scale' 3 0.25))
  IO.println (appendIndex `a.b 3)
  IO.println ((List.range 3).map (appendIndex `c))
  IO.println (appendSuffix `a.b "_x")
  IO.println (errorToString (userError "failed"))
  IO.println (errorToString (.noFileOrDirectory "f" 2 "missing"))
  IO.println (errorToString .unexpectedEof)
  -- Direct calls, which do not go through closures.
  if compiled then
    IO.println (describeExtern 5 "six")
    IO.println (scaleExtern 2 2.5 true)
    IO.println (appendIndexExtern `d 1)
  else
    IO.println (describe 5 "six")
    IO.println (scale 2 2.5 true)
    IO.println (Name.appendIndexAfter `d 1)
