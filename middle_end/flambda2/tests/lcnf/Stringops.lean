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

/-! String operations: positions, iteration, slicing, substrings,
comparisons and conversions. -/

def ss : List String :=
  ["", "a", "héllo wörld", "日本語テキスト", "😀x😀",
   "  padded\t\n",
   "\x0b vt \x0c", "a,b,,c", "abc", "abd", "ab"]

def positions (s : String) : List String :=
  (List.range (s.utf8ByteSize + 2)).map fun i =>
    let p : String.Pos.Raw := ⟨i⟩
    s!"{i}:{p.get s}/{p.get? s}/{(p.next s).byteIdx}/{(p.prev s).byteIdx}/\
      {p.atEnd s}/{p.isValid s}/{(String.Pos.Raw.extract s p ⟨i + 3⟩)}/\
      {(String.Pos.Raw.extract s 0 p)}/{p.set s 'Z'}/{p.set s 'é'}"

def showS (s : String) : List String :=
  [s, toString s.length, toString s.utf8ByteSize, toString s.isEmpty,
   toString s.toList, String.ofList s.toList, s.trimAscii.toString,
   s.capitalize, s.decapitalize, s.toUpper, s.toLower, s.push '!',
   s.pushn '-' 3, toString (s.any Char.isUpper), toString (s.all (· ≠ ' ')),
   toString (s.contains 'l'), toString (String.Internal.contains s 'l'),
   toString (String.Internal.any s Char.isUpper), String.Internal.trim s,
   String.Internal.capitalize s, toString (String.Internal.front s),
   toString (String.Internal.isEmpty s),
   toString (String.Internal.isPrefixOf "ab" s),
   String.Internal.foldl (fun a c => a ++ toString c.toNat) "" s,
   toString (String.Internal.posOf s 'l').byteIdx,
   s.drop 2 |>.toString, String.Internal.dropRight s 2,
   String.Internal.drop s 2, s.dropEnd 2 |>.toString,
   s.take 3 |>.toString, s.takeEnd 3 |>.toString,
   toString (s.foldl (fun n c => n + c.toNat) 0), toString s.hash,
   toString (s.startsWith "ab"), toString ("ab".isPrefixOf s),
   toString s.front, toString s.back, toString (s.splitOn " "),
   toString (s.split (· == ',') |>.toList), s.replace "l" "L",
   toString (String.fromUTF8? s.toUTF8), toString s.toUTF8.size,
   toString (s.toRawSubstring.drop 1).toString,
   toString ((s.toRawSubstring.drop 1).takeWhile (· ≠ 'o')).toString,
   toString (s.toRawSubstring.all Char.isAlpha),
   toString s.toRawSubstring.isEmpty,
   toString (s.toRawSubstring.extract ⟨1⟩ ⟨4⟩).toString,
   toString (s.toRawSubstring == "abc".toRawSubstring),
   toString (s.toRawSubstring.front),
   toString (String.Pos.Raw.offsetOfPos s ⟨4⟩),
   toString (s.toNat?), toString (s.toInt?), s.quote,
   String.intercalate "|" [s, s]] ++ positions s

def cmps : List String :=
  (ss.flatMap fun a => ss.map (a, ·)).map fun (a, b) =>
    s!"{decide (a < b)} {a == b} {(compare a b).isLE} {(compare a b).isGE} \
      {a ++ b} {a.endsWith b} \
      {a.startsWith b}"

def nums : List String :=
  ["0", "123", "1_000_000", "_1", "1_", "1__2", "12a", "",
   "99999999999999999999999999", "4611686018427387904", "-5", "+7"].map
    fun s => s!"{s.toNat?} {s.toInt?} {s.isNat}"

def results : List String := ss.flatMap showS ++ cmps ++ nums
