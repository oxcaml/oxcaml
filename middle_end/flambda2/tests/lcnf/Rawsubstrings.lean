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

/-! Raw substrings whose positions are not character boundaries, lie beyond
the end of the string, are inverted or are too big for a machine word. -/

def showSub (ss : Substring.Raw) : String :=
  s!"{ss.str.quote}[{ss.startPos.byteIdx},{ss.stopPos.byteIdx}]"

def strings : List String := ["", "a", "éa", "aé", "日本x", "😀"]

def big : Nat := 2 ^ 64 + 3

def points (s : String) : List Nat :=
  List.range (s.utf8ByteSize + 3) ++ [big, big + 1, 2 ^ 62 - 1, 2 ^ 62, 2 ^ 63]

def subs : List Substring.Raw :=
  strings.flatMap fun s =>
    (points s).flatMap fun b =>
      (points s).map fun e => ⟨s, ⟨b⟩, ⟨e⟩⟩

def isA (c : Char) : Bool := c == 'A'

def notA (c : Char) : Bool := c != 'A'

open Substring.Raw.Internal
  (isEmpty front get prev drop extract takeWhile all beq) in
def one (ss : Substring.Raw) : String :=
  let rel : List Nat := [0, 1, 2, 3, 5, big]
  let valid :=
    ss.startPos.isValid ss.str && ss.stopPos.isValid ss.str
      && ss.startPos ≤ ss.stopPos
  s!"{showSub ss}: {(Substring.Raw.Internal.toString ss).quote} \
    {isEmpty ss} {front ss} \
    {rel.map fun i => get ss ⟨i⟩} \
    {rel.map fun i => (prev ss ⟨i⟩).byteIdx} \
    {[0, 1, 2, 7, 300].map fun n => showSub (drop ss n)} \
    {rel.flatMap fun b =>
      rel.map fun e => showSub (extract ss ⟨b⟩ ⟨e⟩)} \
    {showSub (takeWhile ss notA)} \
    {if ss.stopPos.byteIdx < 100 then showSub (takeWhile ss isA) else "-"} \
    {if valid then toString (all ss notA) else "-"} \
    {if valid then toString (all ss Char.isAlpha) else "-"}"

open Substring.Raw.Internal
  (isEmpty front get prev drop extract takeWhile all beq) in
def equalities : List String :=
  let small := subs.filter fun ss =>
    ss.startPos.byteIdx < 7 && ss.stopPos.byteIdx < 7
      || ss.startPos.byteIdx == big
  small.map fun a =>
    s!"{showSub a} == {(small.filter (beq a)).map showSub}"

def results : List String := subs.map one ++ equalities
