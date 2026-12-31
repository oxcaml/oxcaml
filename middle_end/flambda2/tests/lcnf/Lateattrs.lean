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

/-! An attribute that is added after a declaration, with the command
`attribute`, has the effect that it has in Lean. `[implemented_by]`,
`[inline]` and `[noinline]` only concern the declarations compiled after
the command. `[export]` names the function for every `[extern]` declaration
of that name. -/

@[noinline] def slow (n : Nat) : Nat := n + 1

@[noinline] def fast (n : Nat) : Nat := n + 100

@[noinline] def before (n : Nat) : Nat := slow n

attribute [implemented_by fast] slow

@[noinline] def after (n : Nat) : Nat := slow n

@[noinline] def shout (n : UInt32) : UInt32 := n * 2

attribute [export late_shout] shout

@[extern "late_shout"] opaque shoutAgain (n : UInt32) : UInt32

@[noinline] def big (n : Nat) : Nat := n * 3

@[noinline] def useBig (n : Nat) : Nat := big n + 1

attribute [inline] big

@[noinline] def useBigLater (n : Nat) : Nat := big n + 1

def small (n : Nat) : Nat := n + 7

def useSmall (n : Nat) : Nat := small n

attribute [noinline] small

def useSmallLater (n : Nat) : Nat := small n

def main (args : List String) : IO Unit := do
  let n := args.length
  IO.println s!"{before n} {after n} {slow n}"
  IO.println (shoutAgain 21)
  IO.println s!"{useBig n} {useBigLater n} {useSmall n} {useSmallLater n}"
