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

/-! Forms of code that the translation to Flambda distinguishes and that the
other tests do not cover:

- scalars of every width as parameters, results, fields and parameters of
  join points
- a structure with more fields than fit into one object
- functions of the runtime used as values
- the indices of constructors with and without fields
- values that Lean erases
- state that is local to a function -/

structure Narrow where
  tag : UInt16
  ratio : Float32
  count : USize
  wide : UInt64
  small : UInt8
  code : UInt32
  weight : Float
  name : String

@[noinline] def bump16 (x by' : UInt16) : UInt16 := x * 3 + by'

@[noinline] def scale32 (x k : Float32) : Float32 := x * k + 0.5

/-- The value chosen by the test goes through a join point. -/
@[noinline] def pick16 (b : Bool) (x y : UInt16) : UInt16 :=
  let z := if b then bump16 x y else bump16 y x
  z * z + 1

@[noinline] def pick32 (b : Bool) (x y : Float32) : Float32 :=
  let z := if b then scale32 x y else scale32 y 2
  z * z - 1

@[noinline] def pickSize (b : Bool) (x y : USize) : USize :=
  let z := if b then x * 3 + y else y - x
  z ^^^ (z >>> 3)

@[noinline] def pick64 (b : Bool) (x y : UInt64) : UInt64 :=
  let z := if b then x * 0x9E3779B97F4A7C15 else y + x
  z ^^^ (z >>> 31)

@[noinline] def pickFloat (b : Bool) (x y : Float) : Float :=
  let z := if b then x / y else y - x
  z * z

@[noinline] def mkNarrow (n : Nat) : Narrow :=
  { tag := n.toUInt16, ratio := n.toFloat32 / 7, count := n.toUSize * 3,
    wide := n.toUInt64 * 0x100000001, small := n.toUInt8,
    code := n.toUInt32 * 65537, weight := n.toFloat / 3, name := s!"n{n}" }

/-- Fields that arrive boxed, in a list, and are stored unboxed. -/
@[noinline] def ofLists (tags : List UInt16) (wides : List UInt64)
    (ratios : List Float32) : Narrow :=
  { tag := tags.headD 1, ratio := ratios.headD 0.25, count := 5,
    wide := wides.getLastD 2, small := 255, code := 7, weight := 0.5,
    name := "lists" }

@[noinline] def Narrow.step (p : Narrow) : Narrow :=
  { p with tag := bump16 p.tag 1, ratio := scale32 p.ratio 2,
           count := p.count + 1, wide := p.wide <<< 1 }

def Narrow.show (p : Narrow) : String :=
  s!"{p.tag} {p.ratio} {p.count} {p.wide} {p.small} {p.code} {p.weight} \
    {p.name}"

/-- More fields than a single Lean object can hold. -/
structure Wide where
  (f0 f1 f2 f3 f4 f5 f6 f7 f8 f9 f10 f11 f12 f13 f14 f15 f16 f17 f18
   f19 f20 f21 f22 f23 f24 f25 f26 f27 f28 f29 f30 f31 f32 f33 f34
   f35 f36 f37 f38 f39 f40 f41 f42 f43 f44 f45 f46 f47 f48 f49 f50
   f51 f52 f53 f54 f55 f56 f57 f58 f59 f60 f61 f62 f63 f64 f65 f66
   f67 f68 f69 f70 f71 f72 f73 f74 f75 f76 f77 f78 f79 f80 f81 f82
   f83 f84 f85 f86 f87 f88 f89 f90 f91 f92 f93 f94 f95 f96 f97 f98
   f99 f100 f101 f102 f103 f104 f105 f106 f107 f108 f109 f110 f111
   f112 f113 f114 f115 f116 f117 f118 f119 f120 f121 f122 f123 f124
   f125 f126 f127 f128 f129 f130 f131 f132 f133 f134 f135 f136 f137
   f138 f139 f140 f141 f142 f143 f144 f145 f146 f147 f148 f149 f150
   f151 f152 f153 f154 f155 f156 f157 f158 f159 f160 f161 f162 f163
   f164 f165 f166 f167 f168 f169 f170 f171 f172 f173 f174 f175 f176
   f177 f178 f179 f180 f181 f182 f183 f184 f185 f186 f187 f188 f189
   f190 f191 f192 f193 f194 f195 f196 f197 f198 f199 f200 f201 f202
   f203 f204 f205 f206 f207 f208 f209 f210 f211 f212 f213 f214 f215
   f216 f217 f218 f219 f220 f221 f222 f223 f224 f225 f226 f227 f228
   f229 f230 f231 f232 f233 f234 f235 f236 f237 f238 f239 f240 f241
   f242 f243 f244 f245 f246 f247 f248 f249 f250 f251 f252 f253 f254
   f255 f256 f257 f258 f259 : Nat)

@[noinline] def mkWide (n : Nat) : Wide :=
  { f0 := n + 0, f1 := n + 1, f2 := n + 2, f3 := n + 3, f4 := n + 4, f5 := n +
    5, f6 := n + 6, f7 := n + 7, f8 := n + 8, f9 := n + 9, f10 := n + 10,
    f11 := n + 11, f12 := n + 12, f13 := n + 13, f14 := n + 14, f15 := n +
    15, f16 := n + 16, f17 := n + 17, f18 := n + 18, f19 := n + 19, f20 := n
    + 20, f21 := n + 21, f22 := n + 22, f23 := n + 23, f24 := n + 24, f25 :=
    n + 25, f26 := n + 26, f27 := n + 27, f28 := n + 28, f29 := n + 29, f30
    := n + 30, f31 := n + 31, f32 := n + 32, f33 := n + 33, f34 := n + 34,
    f35 := n + 35, f36 := n + 36, f37 := n + 37, f38 := n + 38, f39 := n +
    39, f40 := n + 40, f41 := n + 41, f42 := n + 42, f43 := n + 43, f44 := n
    + 44, f45 := n + 45, f46 := n + 46, f47 := n + 47, f48 := n + 48, f49 :=
    n + 49, f50 := n + 50, f51 := n + 51, f52 := n + 52, f53 := n + 53, f54
    := n + 54, f55 := n + 55, f56 := n + 56, f57 := n + 57, f58 := n + 58,
    f59 := n + 59, f60 := n + 60, f61 := n + 61, f62 := n + 62, f63 := n +
    63, f64 := n + 64, f65 := n + 65, f66 := n + 66, f67 := n + 67, f68 := n
    + 68, f69 := n + 69, f70 := n + 70, f71 := n + 71, f72 := n + 72, f73 :=
    n + 73, f74 := n + 74, f75 := n + 75, f76 := n + 76, f77 := n + 77, f78
    := n + 78, f79 := n + 79, f80 := n + 80, f81 := n + 81, f82 := n + 82,
    f83 := n + 83, f84 := n + 84, f85 := n + 85, f86 := n + 86, f87 := n +
    87, f88 := n + 88, f89 := n + 89, f90 := n + 90, f91 := n + 91, f92 := n
    + 92, f93 := n + 93, f94 := n + 94, f95 := n + 95, f96 := n + 96, f97 :=
    n + 97, f98 := n + 98, f99 := n + 99, f100 := n + 100, f101 := n + 101,
    f102 := n + 102, f103 := n + 103, f104 := n + 104, f105 := n + 105, f106
    := n + 106, f107 := n + 107, f108 := n + 108, f109 := n + 109, f110 := n
    + 110, f111 := n + 111, f112 := n + 112, f113 := n + 113, f114 := n +
    114, f115 := n + 115, f116 := n + 116, f117 := n + 117, f118 := n + 118,
    f119 := n + 119, f120 := n + 120, f121 := n + 121, f122 := n + 122, f123
    := n + 123, f124 := n + 124, f125 := n + 125, f126 := n + 126, f127 := n
    + 127, f128 := n + 128, f129 := n + 129, f130 := n + 130, f131 := n +
    131, f132 := n + 132, f133 := n + 133, f134 := n + 134, f135 := n + 135,
    f136 := n + 136, f137 := n + 137, f138 := n + 138, f139 := n + 139, f140
    := n + 140, f141 := n + 141, f142 := n + 142, f143 := n + 143, f144 := n
    + 144, f145 := n + 145, f146 := n + 146, f147 := n + 147, f148 := n +
    148, f149 := n + 149, f150 := n + 150, f151 := n + 151, f152 := n + 152,
    f153 := n + 153, f154 := n + 154, f155 := n + 155, f156 := n + 156, f157
    := n + 157, f158 := n + 158, f159 := n + 159, f160 := n + 160, f161 := n
    + 161, f162 := n + 162, f163 := n + 163, f164 := n + 164, f165 := n +
    165, f166 := n + 166, f167 := n + 167, f168 := n + 168, f169 := n + 169,
    f170 := n + 170, f171 := n + 171, f172 := n + 172, f173 := n + 173, f174
    := n + 174, f175 := n + 175, f176 := n + 176, f177 := n + 177, f178 := n
    + 178, f179 := n + 179, f180 := n + 180, f181 := n + 181, f182 := n +
    182, f183 := n + 183, f184 := n + 184, f185 := n + 185, f186 := n + 186,
    f187 := n + 187, f188 := n + 188, f189 := n + 189, f190 := n + 190, f191
    := n + 191, f192 := n + 192, f193 := n + 193, f194 := n + 194, f195 := n
    + 195, f196 := n + 196, f197 := n + 197, f198 := n + 198, f199 := n +
    199, f200 := n + 200, f201 := n + 201, f202 := n + 202, f203 := n + 203,
    f204 := n + 204, f205 := n + 205, f206 := n + 206, f207 := n + 207, f208
    := n + 208, f209 := n + 209, f210 := n + 210, f211 := n + 211, f212 := n
    + 212, f213 := n + 213, f214 := n + 214, f215 := n + 215, f216 := n +
    216, f217 := n + 217, f218 := n + 218, f219 := n + 219, f220 := n + 220,
    f221 := n + 221, f222 := n + 222, f223 := n + 223, f224 := n + 224, f225
    := n + 225, f226 := n + 226, f227 := n + 227, f228 := n + 228, f229 := n
    + 229, f230 := n + 230, f231 := n + 231, f232 := n + 232, f233 := n +
    233, f234 := n + 234, f235 := n + 235, f236 := n + 236, f237 := n + 237,
    f238 := n + 238, f239 := n + 239, f240 := n + 240, f241 := n + 241, f242
    := n + 242, f243 := n + 243, f244 := n + 244, f245 := n + 245, f246 := n
    + 246, f247 := n + 247, f248 := n + 248, f249 := n + 249, f250 := n +
    250, f251 := n + 251, f252 := n + 252, f253 := n + 253, f254 := n + 254,
    f255 := n + 255, f256 := n + 256, f257 := n + 257, f258 := n + 258, f259
    := n + 259 }

@[noinline] def Wide.sum (w : Wide) : Nat :=
  w.f0 + w.f1 + w.f127 + w.f253 + w.f254 + w.f255 + w.f256 + w.f259

@[noinline] def Wide.bump (w : Wide) : Wide :=
  { w with f0 := w.f0 + 1000, f255 := w.f255 + 2000, f259 := w.f259 + 3000 }

/-- Functions that arrive as values and are not specialised. -/
@[noinline, nospecialize] def apply2 {α β γ} (f : α → β → γ) (a : α)
    (b : β) : γ :=
  f a b

@[noinline, nospecialize] def apply1 {α β} (f : α → β) (a : α) : β :=
  f a

def runtimeFunctions : List String :=
  [toString (apply2 Nat.add 3 4), toString (apply2 Nat.mul (2 ^ 70) 3),
   toString (apply1 (Nat.add 5) 6), toString (apply1 (Nat.sub 5) 6),
   apply2 String.append "run" "time", apply1 (String.append "par") "tial",
   toString (apply2 UInt64.add 0xFFFFFFFFFFFFFFFF 2),
   toString (apply1 (UInt64.mul 3) 5), toString (apply2 UInt8.sub 1 2),
   toString (apply2 UInt16.xor 0xFF00 0x0FF0),
   toString (apply2 Float.div 1 3), toString (apply1 Float.sqrt 2),
   toString (apply2 Float32.mul 1.5 1.5),
   toString (apply2 USize.land 12 10),
   toString (apply2 Nat.beq 3 3),
   toString (apply2 (fun (a : Array Nat) i => a.push i) #[1] 2),
   toString (apply2 ByteArray.push ByteArray.empty 9).toList,
   toString (apply2 String.push "a" 'b'),
   toString (apply1 String.length "é"),
   toString (apply2 Nat.ble 3 4), toString (apply1 Int.neg 5),
   toString (apply2 Int.emod (-7) 3)]

/-- A constructor whose only field is a proof has no fields at run time, so at
run time this type is an enumeration. -/
inductive Verdict where
  | yes
  | no
  | because (h : 1 = 1)
  | unknown

@[noinline] def Verdict.describe : Verdict → String
  | .yes => "yes"
  | .no => "no"
  | .because .. => "because"
  | .unknown => "unknown"

@[noinline] def verdict (n : Nat) : Verdict :=
  match n % 4 with
  | 0 => .yes
  | 1 => .no
  | 2 => .because rfl
  | _ => .unknown

inductive Colour where
  | red | green | blue
  deriving Repr, DecidableEq

inductive Mixed where
  | none
  | one (n : Nat)
  | some
  | two (a b : Nat)

@[noinline] def indices (c : Colour) (v : Verdict) (m : Mixed) : List Nat :=
  [c.ctorIdx, v.ctorIdx, m.ctorIdx]

/-! The constructor index of a value whose mono type has been reduced to lcAny
by a polymorphic projection or call. The type of the constructor must be
recovered. -/

/-- A field of a pair, read in the specialised copy of [List.filter] that Lean
creates for the function reading the field. -/
@[noinline] def countBlue (xs : List (Nat × Colour)) : Nat :=
  (xs.filter fun x => decide (x.2 = .blue)).length

@[noinline] def pairIndices (xs : List (Nat × (Mixed × Colour))) : List Nat :=
  xs.map fun x => x.2.1.ctorIdx * 10 + x.2.2.ctorIdx

structure Tagged (α β : Type) where
  label : String
  value : α
  other : β

@[noinline] def taggedIndices (xs : Array (Tagged Mixed Colour)) : List Nat :=
  xs.toList.map fun t => t.value.ctorIdx * 10 + t.other.ctorIdx

/-- In the generated code, a structure with one field is represented as a
value of the type of that field. Here the first field of [Outer] is a
[Mixed], not a [Wrapped]. -/
structure Wrapped (α : Type) where
  inner : α

structure Outer (α : Type) where
  primary : Wrapped α
  count : Nat

@[noinline] def wrappedIndex (o : Outer Mixed) : Nat :=
  o.primary.inner.ctorIdx

@[noinline] def lastOr {α : Type} (xs : List α) (fallback : α) : α :=
  xs.getLastD fallback

/-- The results of a function from Lean's library and of one from this
module. -/
@[noinline] def resultIndices (xs : List Mixed) (ys : Array Colour) :
    List Nat :=
  [(xs.getD 1 .none).ctorIdx, (lastOr xs .some).ctorIdx,
   (ys.getD 0 .green).ctorIdx, if ys.getD 1 .red = .blue then 1 else 0]

@[noinline] def applyTo {α β : Type} (f : α → β) (x : α) : β := f x

/-- The result of a higher-order function whose type parameters are given by
the type of its function argument. -/
@[noinline] def appliedIndex (f : Nat → Mixed) : Nat := (applyTo f 3).ctorIdx

@[noinline, nospecialize] def applyFn {α β : Type} (f : α → β) (x : α) : β :=
  f x

@[noinline, nospecialize] def funcOf {β : Type} (f : Nat → β) : Nat → β := f

@[noinline, nospecialize] def via {α : Type} (x : α) : α := x

/-- The same for a function that is itself recovered: projected from a pair,
returned by a polymorphic function, or taken from a list. -/
@[noinline] def appliedIndices (p : (Nat → Mixed) × Nat) (f : Nat → Mixed)
    (fs : List (Nat → Mixed)) : List Nat :=
  [(applyFn p.1 p.2).ctorIdx, (applyFn (funcOf f) 3).ctorIdx,
   (applyFn (via f) 3).ctorIdx, (p.1 p.2).ctorIdx,
   (applyFn (fs.headD fun _ => .none) 3).ctorIdx]

structure Env (α β : Type) where
  stage : List (α → β)
  default : α → β
  tag : Nat

@[noinline, nospecialize] def stageOf {α β : Type} (e : Env α β) : α → β :=
  e.stage.headD e.default

/-- The same for a function stored in a field of a polymorphic structure, to
which Lean gives the type [lcAny → lcAny]. -/
@[noinline] def fieldIndices (e : Env Nat Mixed) : List Nat :=
  [(applyFn (stageOf e) 7).ctorIdx, (applyFn (via e.default) 8).ctorIdx,
   (applyFn (e.stage.headD e.default) 2).ctorIdx, (e.default 4).ctorIdx]

/-- Values that are types or propositions, which Lean erases. -/
def IsSmall : Nat → Prop := fun n => n < 10

def Predicate : Type := Nat → Bool

/-- An instance that is erased entirely at run time. -/
instance colourToProp : Coe Colour Prop where
  coe c := c = Colour.red

instance : CoeSort Verdict Type where
  coe v := if v.ctorIdx = 0 then Nat else String

structure Labelled where
  property : Nat → Prop
  carrier : Type
  label : String
  test : Predicate

@[noinline] def labelled (s : String) : Labelled :=
  { property := IsSmall, carrier := Predicate, label := s,
    test := fun n => n % 2 == 0 }

@[noinline, nospecialize] def describe {α : Type} (_witness : α → Prop)
    (xs : List α) (f : α → String) : String :=
  ", ".intercalate (xs.map f)

/-- State that does not escape the function. -/
@[noinline] def sumWithState (xs : List Nat) : Nat :=
  runST fun σ => do
    let total : ST.Ref σ Nat ← ST.mkRef 0
    for x in xs do total.modify (· + x)
    total.get

@[noinline] def firstNegative (xs : List Int) : Except String Nat :=
  runEST fun σ => do
    let seen : ST.Ref σ Nat ← ST.mkRef 0
    for x in xs do
      if x < 0 then throw s!"negative after {← seen.get}"
      seen.modify (· + 1)
    seen.get

def results : List String :=
  let p := mkNarrow 1000
  let w := mkWide 5
  let l := labelled "even"
  [toString (pick16 true 7 9), toString (pick16 false 65535 9),
   toString (pick32 true 1.5 2.5), toString (pick32 false 1.5 2.5),
   toString (pickSize true 10 20), toString (pickSize false 10 20),
   toString (pick64 true 3 4), toString (pick64 false 3 4),
   toString (pickFloat true 1 3), toString (pickFloat false 1 3),
   p.show, p.step.show, p.step.step.show, (mkNarrow 70000).show,
   (ofLists [] [] []).show, (ofLists [65535, 1] [1, 2 ^ 63] [1e30]).show,
   (ofLists [3] [9] [-0.0]).step.show,
   toString w.sum, toString w.bump.sum, toString w.bump.f128,
   toString (mkWide 0).f259, toString (w.bump.f255, w.bump.f256, w.f255)] ++
  runtimeFunctions ++
  (List.range 6).map (fun n => (verdict n).describe) ++
  [toString (indices .red .yes .none),
   toString (indices .blue .unknown (.two 1 2)),
   toString (indices .green (.because rfl) (.one 4)),
   toString (indices .green .no .some),
   toString (countBlue [(1, .red), (2, .blue), (3, .green), (4, .blue)]),
   toString (pairIndices [(1, (.two 1 2, .blue)), (2, (.some, .red))]),
   toString (taggedIndices #[⟨"a", .one 1, .green⟩, ⟨"b", .none, .blue⟩]),
   toString (resultIndices [.none, .two 1 2, .one 3] #[.red, .blue]),
   toString (resultIndices [] #[]),
   toString (wrappedIndex ⟨⟨.two 1 2⟩, 0⟩),
   toString (appliedIndex fun _ => .some),
   toString (appliedIndex fun n => .two n n),
   toString (appliedIndices (fun _ => .some, 0) (fun n => .one n)
     [fun n => .two n n]),
   toString (fieldIndices ⟨[.one], fun _ => .some, 1⟩),
   toString (fieldIndices ⟨[], fun n => .two n n, 2⟩),
   l.label, toString (l.test 4), toString (l.test 5),
   describe IsSmall [1, 20] toString, describe l.property [] toString,
   toString (sumWithState [1, 2, 3, 2 ^ 64]), toString (sumWithState []),
   toString (repr (firstNegative [1, 2, -3, 4])),
   toString (repr (firstNegative [1, 2]))]
