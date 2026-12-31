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

/-! A structure with scalar fields and 254 object fields. This is the greatest
number of object fields that an OxCaml block can have before its scalar
fields. The block is too large for the minor heap. The structures are kept
while the program allocates, so the garbage collector scans their object
fields and must skip their scalar fields. -/

structure Widest where
  (f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18 f19 f20
   f21 f22 f23 f24 f25 f26 f27 f28 f29 f30 f31 f32 f33 f34 f35 f36 f37 f38 f39
   f40 f41 f42 f43 f44 f45 f46 f47 f48 f49 f50 f51 f52 f53 f54 f55 f56 f57 f58
   f59 f60 f61 f62 f63 f64 f65 f66 f67 f68 f69 f70 f71 f72 f73 f74 f75 f76 f77
   f78 f79 f80 f81 f82 f83 f84 f85 f86 f87 f88 f89 f90 f91 f92 f93 f94 f95 f96
   f97 f98 f99 f100 f101 f102 f103 f104 f105 f106 f107 f108 f109 f110 f111
   f112 f113 f114 f115 f116 f117 f118 f119 f120 f121 f122 f123 f124 f125 f126
   f127 f128 f129 f130 f131 f132 f133 f134 f135 f136 f137 f138 f139 f140 f141
   f142 f143 f144 f145 f146 f147 f148 f149 f150 f151 f152 f153 f154 f155 f156
   f157 f158 f159 f160 f161 f162 f163 f164 f165 f166 f167 f168 f169 f170 f171
   f172 f173 f174 f175 f176 f177 f178 f179 f180 f181 f182 f183 f184 f185 f186
   f187 f188 f189 f190 f191 f192 f193 f194 f195 f196 f197 f198 f199 f200 f201
   f202 f203 f204 f205 f206 f207 f208 f209 f210 f211 f212 f213 f214 f215 f216
   f217 f218 f219 f220 f221 f222 f223 f224 f225 f226 f227 f228 f229 f230 f231
   f232 f233 f234 f235 f236 f237 f238 f239 f240 f241 f242 f243 f244 f245 f246
   f247 f248 f249 f250 f251 f252 f253 : Nat)
  ratio : Float
  count : USize
  flag : Bool

@[noinline] def mkWidest (k : Nat) : Widest :=
  { f0 := k + 0, f1 := k + 1, f2 := k + 2, f3 := k + 3, f4 := k + 4, f5 := k +
    5, f6 := k + 6, f7 := k + 7, f8 := k + 8, f9 := k + 9, f10 := k + 10, f11
    := k + 11, f12 := k + 12, f13 := k + 13, f14 := k + 14, f15 := k + 15, f16
    := k + 16, f17 := k + 17, f18 := k + 18, f19 := k + 19, f20 := k + 20, f21
    := k + 21, f22 := k + 22, f23 := k + 23, f24 := k + 24, f25 := k + 25, f26
    := k + 26, f27 := k + 27, f28 := k + 28, f29 := k + 29, f30 := k + 30, f31
    := k + 31, f32 := k + 32, f33 := k + 33, f34 := k + 34, f35 := k + 35, f36
    := k + 36, f37 := k + 37, f38 := k + 38, f39 := k + 39, f40 := k + 40, f41
    := k + 41, f42 := k + 42, f43 := k + 43, f44 := k + 44, f45 := k + 45, f46
    := k + 46, f47 := k + 47, f48 := k + 48, f49 := k + 49, f50 := k + 50, f51
    := k + 51, f52 := k + 52, f53 := k + 53, f54 := k + 54, f55 := k + 55, f56
    := k + 56, f57 := k + 57, f58 := k + 58, f59 := k + 59, f60 := k + 60, f61
    := k + 61, f62 := k + 62, f63 := k + 63, f64 := k + 64, f65 := k + 65, f66
    := k + 66, f67 := k + 67, f68 := k + 68, f69 := k + 69, f70 := k + 70, f71
    := k + 71, f72 := k + 72, f73 := k + 73, f74 := k + 74, f75 := k + 75, f76
    := k + 76, f77 := k + 77, f78 := k + 78, f79 := k + 79, f80 := k + 80, f81
    := k + 81, f82 := k + 82, f83 := k + 83, f84 := k + 84, f85 := k + 85, f86
    := k + 86, f87 := k + 87, f88 := k + 88, f89 := k + 89, f90 := k + 90, f91
    := k + 91, f92 := k + 92, f93 := k + 93, f94 := k + 94, f95 := k + 95, f96
    := k + 96, f97 := k + 97, f98 := k + 98, f99 := k + 99, f100 := k + 100,
    f101 := k + 101, f102 := k + 102, f103 := k + 103, f104 := k + 104, f105
    := k + 105, f106 := k + 106, f107 := k + 107, f108 := k + 108, f109 := k +
    109, f110 := k + 110, f111 := k + 111, f112 := k + 112, f113 := k + 113,
    f114 := k + 114, f115 := k + 115, f116 := k + 116, f117 := k + 117, f118
    := k + 118, f119 := k + 119, f120 := k + 120, f121 := k + 121, f122 := k +
    122, f123 := k + 123, f124 := k + 124, f125 := k + 125, f126 := k + 126,
    f127 := k + 127, f128 := k + 128, f129 := k + 129, f130 := k + 130, f131
    := k + 131, f132 := k + 132, f133 := k + 133, f134 := k + 134, f135 := k +
    135, f136 := k + 136, f137 := k + 137, f138 := k + 138, f139 := k + 139,
    f140 := k + 140, f141 := k + 141, f142 := k + 142, f143 := k + 143, f144
    := k + 144, f145 := k + 145, f146 := k + 146, f147 := k + 147, f148 := k +
    148, f149 := k + 149, f150 := k + 150, f151 := k + 151, f152 := k + 152,
    f153 := k + 153, f154 := k + 154, f155 := k + 155, f156 := k + 156, f157
    := k + 157, f158 := k + 158, f159 := k + 159, f160 := k + 160, f161 := k +
    161, f162 := k + 162, f163 := k + 163, f164 := k + 164, f165 := k + 165,
    f166 := k + 166, f167 := k + 167, f168 := k + 168, f169 := k + 169, f170
    := k + 170, f171 := k + 171, f172 := k + 172, f173 := k + 173, f174 := k +
    174, f175 := k + 175, f176 := k + 176, f177 := k + 177, f178 := k + 178,
    f179 := k + 179, f180 := k + 180, f181 := k + 181, f182 := k + 182, f183
    := k + 183, f184 := k + 184, f185 := k + 185, f186 := k + 186, f187 := k +
    187, f188 := k + 188, f189 := k + 189, f190 := k + 190, f191 := k + 191,
    f192 := k + 192, f193 := k + 193, f194 := k + 194, f195 := k + 195, f196
    := k + 196, f197 := k + 197, f198 := k + 198, f199 := k + 199, f200 := k +
    200, f201 := k + 201, f202 := k + 202, f203 := k + 203, f204 := k + 204,
    f205 := k + 205, f206 := k + 206, f207 := k + 207, f208 := k + 208, f209
    := k + 209, f210 := k + 210, f211 := k + 211, f212 := k + 212, f213 := k +
    213, f214 := k + 214, f215 := k + 215, f216 := k + 216, f217 := k + 217,
    f218 := k + 218, f219 := k + 219, f220 := k + 220, f221 := k + 221, f222
    := k + 222, f223 := k + 223, f224 := k + 224, f225 := k + 225, f226 := k +
    226, f227 := k + 227, f228 := k + 228, f229 := k + 229, f230 := k + 230,
    f231 := k + 231, f232 := k + 232, f233 := k + 233, f234 := k + 234, f235
    := k + 235, f236 := k + 236, f237 := k + 237, f238 := k + 238, f239 := k +
    239, f240 := k + 240, f241 := k + 241, f242 := k + 242, f243 := k + 243,
    f244 := k + 244, f245 := k + 245, f246 := k + 246, f247 := k + 247, f248
    := k + 248, f249 := k + 249, f250 := k + 250, f251 := k + 251, f252 := k +
    252, f253 := k + 253, ratio := k.toFloat / 4, count := k.toUSize * 3, flag
    := k % 2 == 0 }

@[noinline] def Widest.bump (w : Widest) : Widest :=
  { w with f0 := w.f0 + 1000, f253 := w.f253 + 2000, ratio := w.ratio + 0.5,
           count := w.count + 1, flag := !w.flag }

def main (args : List String) : IO Unit := do
  let mut kept : Array Widest := #[]
  for i in [0:1000] do
    kept := kept.push (mkWidest (i + args.length))
  let mut length := 0
  for i in [0:3000000] do
    length := length + [i, i + 1, i + 2].length
  let mut objects := 0
  let mut ratios := 0.0
  let mut counts : USize := 0
  let mut flags := 0
  for w in kept do
    let w := if w.f0 % 3 == 0 then w.bump else w
    objects := objects + w.f0 + w.f1 + w.f127 + w.f252 + w.f253
    ratios := ratios + w.ratio
    counts := counts + w.count
    if w.flag then flags := flags + 1
  IO.println s!"{length} {objects} {ratios} {counts} {flags}"
