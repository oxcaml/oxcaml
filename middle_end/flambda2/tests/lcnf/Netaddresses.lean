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

import Std.Net.Addr

/-! The parsing and printing of the addresses of `Std.Net`, which are
primitives of the runtime. The text of an address may be malformed, contain
a NUL character or have a zone suffix. -/

open Std.Net

/-- Returns its argument. Lean's compiler does not inline this function, so
it cannot compute at compile time a result that depends on a call of it. -/
@[noinline] def input {α : Type} (a : α) : α := a

def v4Texts : List String :=
  [ "192.168.0.1", "0.0.0.0", "255.255.255.255", "", "1.2.3", "1.2.3.4.5",
    "1.2.3.256", "1.2.3.4 ", "1.2.3.4\x005", "::1" ]

def v6Texts : List String :=
  [ "::", "::1", "2001:db8::ff00:42:8329", "1:2:3:4:5:6:7:8",
    "::ffff:1.2.3.4", "", "1.2.3.4", "1:2:3:4:5:6:7", "1:2:3:4:5:6:7:8:9",
    "12345::", "::1\x00", "fe80::1%eth0" ]

def v4Addresses : List IPv4Addr :=
  [ IPv4Addr.ofParts 192 168 0 1, IPv4Addr.ofParts 0 0 0 0 ]

def v6Addresses : List IPv6Addr :=
  [ IPv6Addr.ofParts 0 0 0 0 0 0 0 0, IPv6Addr.ofParts 0 0 0 0 0 0 0 1,
    IPv6Addr.ofParts 0x2001 0xdb8 0 0 0 0xff00 0x42 0x8329,
    IPv6Addr.ofParts 1 2 3 4 5 6 7 8,
    IPv6Addr.ofParts 0xfe80 0 0 0 0 0 0 0xffff,
    IPv6Addr.ofParts 0 0 0 0 0 0xffff 0x102 0x304 ]

def results : List String :=
  (input v4Texts).map (fun s => s!"{repr s}: {IPv4Addr.ofString s}")
    ++ (input v6Texts).map (fun s => s!"{repr s}: {IPv6Addr.ofString s}")
    ++ (input v4Addresses).map toString
    ++ (input v6Addresses).map toString
